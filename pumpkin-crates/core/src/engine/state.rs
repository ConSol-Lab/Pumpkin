use std::sync::Arc;

use pumpkin_checking::BoxedChecker;
use pumpkin_checking::InferenceChecker;
#[cfg(feature = "check-propagations")]
use pumpkin_checking::VariableState;

use crate::checkers::CheckerStore;
use crate::containers::KeyGenerator;
use crate::create_statistics_struct;
use crate::engine::Assignments;
use crate::engine::ConstraintProgrammingTrailEntry;
use crate::engine::DebugHelper;
use crate::engine::PropagatorQueue;
use crate::engine::TrailedValues;
use crate::engine::VariableNames;
#[cfg(test)]
use crate::engine::cp::reason::StoredReason;
use crate::engine::notifications::NotificationEngine;
use crate::engine::reason::ReasonStore;
use crate::predicate;
use crate::predicates::Predicate;
use crate::predicates::PredicateType;
#[cfg(test)]
use crate::predicates::PropositionalConjunction;
use crate::proof::ConstraintTag;
use crate::proof::InferenceCode;
use crate::proof::InferenceLabel;
use crate::propagation::CurrentNogood;
use crate::propagation::Domains;
use crate::propagation::ExplanationContext;
use crate::propagation::NotificationContext;
use crate::propagation::PropagationContext;
use crate::propagation::Propagator;
use crate::propagation::PropagatorConstructor;
use crate::propagation::PropagatorConstructorContext;
use crate::propagation::PropagatorId;
use crate::propagation::PropagatorSpec;
use crate::propagation::PropagatorVarId;
use crate::propagation::store::PropagatorStore;
use crate::pumpkin_assert_advanced;
use crate::pumpkin_assert_eq_simple;
use crate::pumpkin_assert_extreme;
use crate::pumpkin_assert_moderate;
use crate::pumpkin_assert_simple;
use crate::results::SolutionReference;
use crate::state::Conflict;
use crate::state::EmptyDomainConflict;
use crate::state::PropagatorHandle;
use crate::statistics::StatisticLogger;
use crate::statistics::log_statistic;
use crate::variables::DomainGeneratorIterator;
use crate::variables::DomainId;
use crate::variables::IntegerVariable;
use crate::variables::Literal;

/// The [`State`] is the container of variables and propagators.
///
/// [`State`] implements [`Clone`], and cloning the [`State`] will create a fresh copy of the
/// [`State`]. If the [`State`] is large, this may be extremely expensive.
#[derive(Debug, Clone)]
pub struct State {
    /// The list of propagators; propagators live here and are queried when events (domain changes)
    /// happen.
    pub(crate) propagators: PropagatorStore,
    /// Tracks information related to the assignments of integer variables.
    pub(crate) assignments: Assignments,
    /// Keep track of trailed values (i.e. values which automatically backtrack).
    pub(crate) trailed_values: TrailedValues,
    /// The names of the variables in the solver.
    pub(crate) variable_names: VariableNames,
    /// Dictates the order in which propagators will be called to propagate.
    pub(crate) propagator_queue: PropagatorQueue,
    /// Handles storing information about propagation reasons, which are used later to construct
    /// explanations during conflict analysis.
    pub(crate) reason_store: ReasonStore,
    /// Component responsible for providing notifications for changes to the domains of variables
    /// and/or the polarity [Predicate]s
    pub(crate) notification_engine: NotificationEngine,
    /// The extension literals of the form `[x in [a, b]]` which can be created during search.

    /// The [`ConstraintTag`]s generated for this proof.
    pub(crate) constraint_tags: KeyGenerator<ConstraintTag>,
    /// Whether interval predicates are used (see
    /// `LearningOptions::interval_predicate_min_run_length`); only then are values which were
    /// removed together explained at once using interval predicates (see
    /// [`State::get_propagation_reason`]).
    pub(crate) explain_with_interval_predicates: bool,

    statistics: StateStatistics,

    /// Runtime checkers to run in the propagation loop.
    checkers: CheckerStore,
}

create_statistics_struct!(StateStatistics {
    num_propagators_called: usize,
    num_propagations: usize,
    num_conflicts: usize,
    /// The number of levels which were backjumped.
    ///
    /// For an individual backtrack due to a learned nogood, this is calculated according to the
    /// formula `CurrentDecisionLevel - 1 - BacktrackLevel` (i.e. how many levels (in total) has
    /// the solver backtracked and not backjumped)
    sum_of_backjumps: u64,
    /// The number of times a backjump (i.e. backtracking more than a single decision level due to
    /// a learned nogood) occurs.
    num_backjumps: u64,
});

impl Default for State {
    fn default() -> Self {
        let mut result = Self {
            assignments: Default::default(),
            trailed_values: TrailedValues::default(),
            variable_names: VariableNames::default(),
            propagator_queue: PropagatorQueue::default(),
            propagators: PropagatorStore::default(),
            reason_store: ReasonStore::default(),
            notification_engine: NotificationEngine::default(),
            statistics: StateStatistics::default(),
            constraint_tags: KeyGenerator::default(),
            explain_with_interval_predicates: false,
            checkers: CheckerStore::default(),
        };
        // As a convention, the assignments contain a dummy domain_id=0, which represents a 0-1
        // variable that is assigned to one. We use it to represent predicates that are
        // trivially true. We need to adjust other data structures to take this into account.
        let dummy_id = Predicate::trivially_true().get_domain();

        result.variable_names.add_integer(dummy_id, "Dummy".into());
        assert!(dummy_id.id() == 0);
        assert!(result.assignments.get_lower_bound(dummy_id) == 1);
        assert!(result.assignments.get_upper_bound(dummy_id) == 1);

        result
    }
}

impl State {
    pub(crate) fn log_statistics(&self, verbose: bool) {
        log_statistic("variables", self.assignments.num_domains());
        log_statistic("propagators", self.propagators.num_propagators());
        log_statistic("failures", self.statistics.num_conflicts);
        log_statistic("propagations", self.statistics.num_propagators_called);
        log_statistic("nogoods", self.statistics.num_conflicts);
        if verbose {
            log_statistic(
                "numAtomicConstraintsPropagated",
                self.statistics.num_propagations,
            );
            for (index, propagator) in self.propagators.iter_propagators().enumerate() {
                propagator.log_statistics(StatisticLogger::new([
                    propagator.name(),
                    "number",
                    index.to_string().as_str(),
                ]));
            }
        }
    }
}

/// Operations to create .
impl State {
    /// Create a new [`ConstraintTag`].
    pub fn new_constraint_tag(&mut self) -> ConstraintTag {
        self.constraint_tags.next_key()
    }

    /// Creates a new Boolean (0-1) variable.
    ///
    /// The name is used in solver traces to identify individual domains. They are required to be
    /// unique. If the state already contains a domain with the given name, then this function
    /// will panic.
    ///
    /// Creation of new [`Literal`]s is not influenced by the current checkpoint of the state.
    /// If a [`Literal`] is created at a non-zero checkpoint, then it will _not_ 'disappear'
    /// when backtracking past the checkpoint where the domain was created.
    pub fn new_literal(&mut self, name: Option<Arc<str>>) -> Literal {
        let domain_id = self.new_interval_variable(0, 1, name);
        Literal::new(domain_id)
    }

    /// Creates a new interval variable with the given lower and upper bound.
    ///
    /// The name is used in solver traces to identify individual domains. They are required to be
    /// unique. If the state already contains a domain with the given name, then this function
    /// will panic.
    ///
    /// Variables can be unnamed. In that case, `None` can be provided as the name. However,
    /// when the solver queries the name (e.g. when logging a proof), and no name exists for a
    /// domain, the solver will crash.
    ///
    /// Creation of new domains is not influenced by the current checkpoint of the state. If
    /// a domain is created at a non-zero checkpoint, then it will _not_ 'disappear' when
    /// backtracking past the checkpoint where the domain was created.)
    pub fn new_interval_variable(
        &mut self,
        lower_bound: i32,
        upper_bound: i32,
        name: Option<Arc<str>>,
    ) -> DomainId {
        let domain_id = self.assignments.grow(lower_bound, upper_bound);

        if let Some(name) = name {
            self.variable_names.add_integer(domain_id, name);
        }

        self.notification_engine.grow();

        domain_id
    }

    /// Creates a new interval variable which can be created at any checkpoint (e.g., during
    /// search).
    ///
    /// In contrast to [`State::new_interval_variable`], the domain is valid from the root: it is
    /// _not_ removed when backtracking past the checkpoint at which it was created. This makes it
    /// suitable for extension variables whose meaning is defined by propagators added later.
    ///
    /// For more information on the naming of domains, see [`State::new_interval_variable`].
    pub fn new_extension_variable(
        &mut self,
        lower_bound: i32,
        upper_bound: i32,
        name: Option<Arc<str>>,
    ) -> DomainId {
        let domain_id = self.assignments.grow_permanent(lower_bound, upper_bound);

        if let Some(name) = name {
            self.variable_names.add_integer(domain_id, name);
        }

        self.notification_engine.grow();

        domain_id
    }

    /// Creates a new Boolean (0-1) variable which can be created at any checkpoint.
    ///
    /// See [`State::new_extension_variable`].
    pub fn new_extension_literal(&mut self, name: Option<Arc<str>>) -> Literal {
        Literal::new(self.new_extension_variable(0, 1, name))
    }

    /// Creates a new sparse domain with the given values.
    ///
    /// Note that this is implemented as an interval domain with explicit holes in the domain. For
    /// very sparse domains, this can result in a high memory overhead.
    ///
    /// For more information on creation of domains, see [`State::new_interval_variable`].
    pub fn new_sparse_variable(&mut self, values: Vec<i32>, name: Option<String>) -> DomainId {
        let domain_id = self.assignments.create_new_integer_variable_sparse(values);

        if let Some(name) = name {
            self.variable_names.add_integer(domain_id, name.into());
        }

        self.notification_engine.grow();

        domain_id
    }
}

/// Operations to retrieve information about values
impl State {
    /// Returns the lower-bound of the given `variable`.
    pub fn lower_bound<Var: IntegerVariable>(&self, variable: Var) -> i32 {
        variable.lower_bound(&self.assignments)
    }

    /// Returns the upper-bound of the given `variable`.
    pub fn upper_bound<Var: IntegerVariable>(&self, variable: Var) -> i32 {
        variable.upper_bound(&self.assignments)
    }

    /// Returns whether the given `variable` contains the provided `value`.
    pub fn contains<Var: IntegerVariable>(&self, variable: Var, value: i32) -> bool {
        variable.contains(&self.assignments, value)
    }

    /// If the given `variable` is fixed, then [`Some`] containing the assigned value is
    /// returned. Otherwise, [`None`] is returned.
    pub fn fixed_value<Var: IntegerVariable>(&self, variable: Var) -> Option<i32> {
        (self.lower_bound(variable.clone()) == self.upper_bound(variable.clone()))
            .then(|| self.lower_bound(variable))
    }

    /// Returns `true` if the given predicate is assigned simply by the initial domain of the
    /// variable.
    pub fn is_implied_by_initial_domain(&self, predicate: Predicate) -> bool {
        self.assignments.is_initial_bound(predicate)
    }

    /// Returns the truth value of the provided [`Predicate`].
    ///
    /// If the [`Predicate`] is assigned in the current [`State`] then [`Some`] containing whether
    /// the [`Predicate`] is satisfied or falsified is returned. Otherwise, [`None`] is returned.
    pub fn truth_value(&self, predicate: Predicate) -> Option<bool> {
        self.assignments.evaluate_predicate(predicate)
    }

    /// If the provided [`Predicate`] is satisfied then it returns [`Some`] containing the
    /// checkpoint at which the [`Predicate`] became satisfied. Otherwise, [`None`] is returned.
    pub fn get_checkpoint_for_predicate(&self, predicate: Predicate) -> Option<usize> {
        self.assignments.get_checkpoint_for_predicate(&predicate)
    }

    /// Returns the truth value of the provided [`Literal`].
    ///
    /// If the [`Literal`] is assigned in the current [`State`] then [`Some`] containing whether
    /// the [`Literal`] is satisfied or falsified is returned. Otherwise, [`None`] is returned.
    pub fn get_literal_value(&self, literal: Literal) -> Option<bool> {
        self.truth_value(literal.get_true_predicate())
    }

    /// Returns the number of created checkpoints.
    pub fn get_checkpoint(&self) -> usize {
        self.assignments.get_checkpoint()
    }

    /// Returns an iterator over the [`DomainId`]s which are currently defined.
    pub fn get_domain_ids(&self) -> DomainGeneratorIterator {
        self.assignments.get_domains()
    }
}

/// Operations for retrieving information about trail
impl State {
    /// Returns the length of the trail.
    pub(crate) fn trail_len(&self) -> usize {
        self.assignments.num_trail_entries()
    }

    /// Returns the [`Predicate`] at the provided `trail_index`.
    pub(crate) fn trail_entry(&self, trail_index: usize) -> ConstraintProgrammingTrailEntry {
        self.assignments.get_trail_entry(trail_index)
    }

    /// Returns whether the provided [`Predicate`] is explicitly on the trail.
    ///
    /// For example, if we post the [`Predicate`] [x >= v], then the predicate [x >= v - 1] is
    /// not explicity on the trail.
    pub fn is_on_trail(&self, predicate: Predicate) -> bool {
        let trail_position = self.trail_position(predicate);

        trail_position.is_some_and(|trail_position| self.is_on_trail_at(predicate, trail_position))
    }

    /// Returns whether the provided [`Predicate`] is explicitly on the trail, given that
    /// `trail_position` is its trail position (see [`State::trail_position`]).
    ///
    /// This is the same as [`State::is_on_trail`], but it avoids looking up the trail position
    /// again if it is already known.
    pub fn is_on_trail_at(&self, predicate: Predicate, trail_position: usize) -> bool {
        self.assignments
            .trail_entry_covers(trail_position, predicate)
    }

    /// Returns whether the trail position of the provided [`Predicate`].
    pub fn trail_position(&self, predicate: Predicate) -> Option<usize> {
        self.assignments.get_trail_position(&predicate)
    }

    /// Returns the checkpoint and the trail position at which the provided [`Predicate`] became
    /// true, or [`None`] if it is not true.
    ///
    /// This is the same as calling [`State::get_checkpoint_for_predicate`] and
    /// [`State::trail_position`], but it only looks up the predicate once.
    pub fn checkpoint_and_trail_position(&self, predicate: Predicate) -> Option<(usize, usize)> {
        self.assignments
            .get_checkpoint_and_trail_position(&predicate)
    }
}

/// Operations for adding constraints.
impl State {
    /// Enqueues the propagator with [`PropagatorHandle`] `handle` for propagation.
    #[deprecated]
    pub(crate) fn enqueue_propagator<P: Propagator>(&mut self, handle: PropagatorHandle<P>) {
        let priority = self.propagators[handle.propagator_id()].priority();
        self.propagator_queue
            .enqueue_propagator(handle.propagator_id(), priority);
    }

    /// Add a new propagator to the [`State`]. The constructor for that propagator should
    /// subscribe to the appropriate domain events so that the propagator is called when
    /// necessary.
    ///
    /// While the propagator is added to the queue for propagation, this function does _not_
    /// trigger a round of propagation. An explicit call to [`State::propagate_to_fixed_point`] is
    /// necessary to run the new propagator for the first time.
    pub fn add_propagator<Constructor>(
        &mut self,
        constructor: Constructor,
    ) -> PropagatorHandle<Constructor::PropagatorImpl>
    where
        Constructor: PropagatorConstructor,
        Constructor::PropagatorImpl: 'static,
    {
        let original_handle: PropagatorHandle<Constructor::PropagatorImpl> =
            self.propagators.new_propagator().key();

        let constructor_context =
            PropagatorConstructorContext::new(original_handle.propagator_id(), self);

        let PropagatorSpec {
            registration,
            checkers,
            propagator,
        } = constructor.create(constructor_context);

        for (domain_id, events, local_id) in registration.iter() {
            let propagator_var = PropagatorVarId {
                propagator: original_handle.propagator_id(),
                variable: local_id,
            };

            self.notification_engine
                .register(domain_id, events, propagator_var);
        }

        if cfg!(feature = "check-propagations") {
            // Only register the checkers when this feature is enabled. This is an if statement
            // instead of a #[cfg(...)] to avoid the 'unused variable' warning that we would
            // otherwise get on `self.checkers`.
            for (inference_code, checker) in checkers.into_iter() {
                self.checkers.add_inference_checker(inference_code, checker);
            }
        }

        pumpkin_assert_simple!(
            propagator.priority() as u8 <= 5,
            "The propagator priority exceeds 5.
             Currently we only support values up to 5,
             but this can easily be changed if there is a good reason."
        );

        let slot = self.propagators.new_propagator();
        let handle = slot.populate(propagator);

        pumpkin_assert_eq_simple!(handle.propagator_id(), original_handle.propagator_id());

        #[allow(deprecated, reason = "Will be refactored")]
        self.enqueue_propagator(handle);

        handle
    }

    /// Add an inference checker to the state.
    ///
    /// The inference checker will be used to check propagations performed during
    /// [`Self::propagate_to_fixed_point`], if the `check-propagations` feature is enabled.
    ///
    /// Multiple inference checkers may be added for the same inference code. In that case, if
    /// any checker accepts the inference, the inference is accepted.
    pub fn add_inference_checker(
        &mut self,
        constraint_tag: ConstraintTag,
        inference_label: impl InferenceLabel,
        checker: impl InferenceChecker<Predicate> + 'static,
    ) -> InferenceCode {
        let inference_code = InferenceCode::new(constraint_tag, inference_label);
        if cfg!(feature = "check-propagations") {
            // The checkers are only used when this feature is enabled, so we avoid storing them
            // otherwise.
            self.checkers.add_inference_checker(
                inference_code.clone(),
                BoxedChecker::new(Box::new(checker)),
            );
        }
        inference_code
    }
}

/// Operations for retrieving propagators.
impl State {
    /// Get a reference to the propagator identified by the given handle.
    ///
    /// For an exclusive reference, use [`State::get_propagator_mut`].
    pub fn get_propagator<P: Propagator>(&self, handle: PropagatorHandle<P>) -> Option<&P> {
        self.propagators.get_propagator(handle)
    }

    /// Get an exclusive reference to the propagator identified by the given handle.
    pub fn get_propagator_mut<P: Propagator>(
        &mut self,
        handle: PropagatorHandle<P>,
    ) -> Option<&mut P> {
        self.propagators.get_propagator_mut(handle)
    }

    /// Convert the given propagator ID into a typed [`PropagatorHandle`].
    ///
    /// If the propagator ID does not correspond to a propagator of the expected type, then
    /// `None` is returned.
    pub fn as_propagator_handle<P: Propagator>(
        &mut self,
        propagator_id: PropagatorId,
    ) -> Option<PropagatorHandle<P>> {
        self.propagators.as_propagator_handle(propagator_id)
    }

    /// Get an exclusive reference to the propagator identified by the given handle and a context
    /// which can be used for propagation.
    pub(crate) fn get_propagator_mut_with_context<P: Propagator>(
        &mut self,
        handle: PropagatorHandle<P>,
    ) -> (Option<&mut P>, PropagationContext<'_>) {
        (
            self.propagators.get_propagator_mut(handle),
            PropagationContext::new(
                &mut self.trailed_values,
                &mut self.assignments,
                &mut self.reason_store,
                &mut self.notification_engine,
                handle.propagator_id(),
            ),
        )
    }
}

/// Operations for modifying the state.
impl State {
    /// Apply a [`Predicate`] to the [`State`].
    ///
    /// Returns `true` if a change to a domain occured, and `false` if the given [`Predicate`] was
    /// already true.
    ///
    /// If a domain becomes empty due to this operation, an [`EmptyDomainConflict`] error is
    /// returned.
    ///
    /// This method does _not_ perform any propagation. For that, an explicit call to
    /// [`State::propagate_to_fixed_point`] is required. This allows the
    /// posting of multiple predicates before the entire propagation engine is invoked.
    ///
    /// A call to [`State::restore_to`] that goes past the checkpoint at which a [`Predicate`]
    /// was posted will undo the effect of that [`Predicate`]. See the documentation of
    /// [`State::new_checkpoint`] and
    /// [`State::restore_to`] for more information.
    pub fn post(&mut self, predicate: Predicate) -> Result<bool, EmptyDomainConflict> {
        self.assignments
            .post_predicate(predicate, None, &mut self.notification_engine)
            .map_err(|_| EmptyDomainConflict {
                trigger_predicate: predicate,
                trigger_reason: None,
            })
    }

    #[cfg(test)]
    fn post_with_reason(
        &mut self,
        predicate: Predicate,
        reason: PropositionalConjunction,
        inference_code: InferenceCode,
        propagator_id: PropagatorId,
    ) -> Result<(), EmptyDomainConflict> {
        let slot = self.reason_store.new_slot();

        let modification_result = self.assignments.post_predicate(
            predicate,
            Some(slot.reason_ref()),
            &mut self.notification_engine,
        );

        match modification_result {
            Ok(false) => Ok(()),
            Ok(true) => {
                let _ = slot.populate(propagator_id, StoredReason::Eager(reason, inference_code));
                Ok(())
            }
            Err(_) => {
                let _ = slot.populate(propagator_id, StoredReason::Eager(reason, inference_code));
                let (trigger_predicate, trigger_reason) =
                    self.assignments.remove_last_trail_element();

                Err(EmptyDomainConflict {
                    trigger_predicate,
                    trigger_reason: Some(trigger_reason),
                })
            }
        }
    }

    /// Create a checkpoint of the current [`State`], that can be returned to with
    /// [`State::restore_to`].
    ///
    /// The current checkpoint can be retrieved using the method [`State::get_checkpoint`].
    ///
    /// If the state is not at fixed-point, then this method will panic.
    ///
    /// # Example
    /// ```
    /// use pumpkin_core::predicate;
    /// use pumpkin_core::state::State;
    ///
    /// let mut state = State::default();
    /// let variable = state.new_interval_variable(1, 10, Some("x1".into()));
    ///
    /// assert_eq!(state.get_checkpoint(), 0);
    ///
    /// state.new_checkpoint();
    ///
    /// assert_eq!(state.get_checkpoint(), 1);
    ///
    /// state
    ///     .post(predicate![variable <= 5])
    ///     .expect("The lower bound is 1 so no conflict");
    /// assert_eq!(state.upper_bound(variable), 5);
    ///
    /// state.restore_to(0);
    ///
    /// assert_eq!(state.get_checkpoint(), 0);
    /// assert_eq!(state.upper_bound(variable), 10);
    /// ```
    pub fn new_checkpoint(&mut self) {
        pumpkin_assert_simple!(
            self.propagator_queue.is_empty(),
            "Can only create a new checkpoint when all propagation has occurred"
        );
        self.assignments.new_checkpoint();
        self.notification_engine.new_checkpoint();
        self.trailed_values.new_checkpoint();
        self.reason_store.new_checkpoint();
    }

    /// Restore to the given checkpoint and return the [`DomainId`]s which were fixed before
    /// restoring, with their assigned values.
    ///
    /// If the provided checkpoint is equal to the current checkpoint, this is a no-op. If
    /// the provided checkpoint is larger than the current checkpoint, this method will
    /// panic.
    ///
    /// See [`State::new_checkpoint`] for an example.
    pub fn restore_to(&mut self, checkpoint: usize) -> Vec<(DomainId, i32)> {
        pumpkin_assert_simple!(checkpoint <= self.get_checkpoint());

        if checkpoint == self.get_checkpoint() {
            return vec![];
        }

        self.statistics.sum_of_backjumps +=
            (self.get_checkpoint().saturating_sub(1) - checkpoint) as u64;
        if self.get_checkpoint() - checkpoint > 1 {
            self.statistics.num_backjumps += 1;
        }

        let unfixed_after_backtracking = self
            .assignments
            .synchronise(checkpoint, &mut self.notification_engine);
        self.trailed_values.synchronise(checkpoint);
        self.reason_store.synchronise(checkpoint);

        self.propagator_queue.clear();
        // For now all propagators are called to synchronise, in the future this will be improved in
        // two ways:
        //      + allow incremental synchronisation
        //      + only call the subset of propagators that were notified since last backtrack
        for propagator in self.propagators.iter_propagators_mut() {
            let mut context = NotificationContext::new(&mut self.trailed_values, &self.assignments);

            propagator.synchronise(context.reborrow());
        }

        let _ = self.notification_engine.process_backtrack_events(
            &self.assignments,
            &mut self.trailed_values,
            &mut self.propagators,
        );
        self.notification_engine.clear_event_drain();

        self.notification_engine
            .update_last_notified_index(&self.assignments);
        // Should be done after the assignments and trailed values have been synchronised
        self.notification_engine.synchronise(
            checkpoint,
            &self.assignments,
            &mut self.trailed_values,
        );

        unfixed_after_backtracking
    }

    /// Performs a single call to [`Propagator::propagate`] for the propagator with the provided
    /// [`PropagatorId`].
    ///
    /// Other propagators could be enqueued as a result of the changes made by the propagated
    /// propagator but a call to [`State::propagate_to_fixed_point`] is
    /// required for further propagation to occur.
    ///
    /// It could be that the current [`State`] implies a conflict by propagation. In that case, an
    /// [`Err`] with [`Conflict`] is returned.
    ///
    /// Once the [`State`] is conflicting, then the only operation that is defined is
    /// [`State::restore_to`]. All other operations and queries on the state are undetermined.
    pub fn propagate<P>(&mut self, propagator_handle: PropagatorHandle<P>) -> Result<(), Conflict> {
        self.propagate_by_id(propagator_handle.propagator_id())
    }

    /// Performs the internal propagation based on the [`PropagatorId`].
    ///
    /// See [`State::Propagate`] for documentation.
    fn propagate_by_id(&mut self, propagator_id: PropagatorId) -> Result<(), Conflict> {
        self.statistics.num_propagators_called += 1;

        let num_trail_entries_before = self.assignments.num_trail_entries();

        let propagation_status = {
            let propagator = &mut self.propagators[propagator_id];
            let context = PropagationContext::new(
                &mut self.trailed_values,
                &mut self.assignments,
                &mut self.reason_store,
                &mut self.notification_engine,
                propagator_id,
            );
            propagator.propagate(context)
        };

        #[cfg(feature = "check-propagations")]
        self.check_propagations(num_trail_entries_before);

        match propagation_status {
            Ok(_) => {
                // Notify other propagators of the propagations and continue.
                self.notification_engine
                    .notify_propagators_about_domain_events(
                        &self.assignments,
                        &mut self.trailed_values,
                        &mut self.propagators,
                        &mut self.propagator_queue,
                    );
                pumpkin_assert_extreme!(
                    DebugHelper::debug_check_propagations(
                        num_trail_entries_before,
                        propagator_id,
                        &self.trailed_values,
                        &self.assignments,
                        &self.reason_store,
                        &mut self.propagators,
                        &self.notification_engine,
                    ),
                    "Checking the propagations performed by the propagator led to inconsistencies!"
                );
            }
            Err(conflict) => {
                #[cfg(feature = "check-propagations")]
                self.check_conflict(&conflict);

                self.statistics.num_conflicts += 1;
                if let Conflict::Propagator(inner) = &conflict {
                    pumpkin_assert_advanced!(DebugHelper::debug_reported_failure(
                        &self.trailed_values,
                        &self.assignments,
                        &inner.conjunction,
                        &self.propagators[propagator_id],
                        propagator_id,
                        &self.notification_engine,
                    ));
                }

                return Err(conflict);
            }
        }
        Ok(())
    }

    /// Check the inference that triggered the given conflict.
    ///
    /// Does nothing when the conflict is an empty domain.
    ///
    /// Panics when the inference checker rejects the conflict.
    #[cfg(feature = "check-propagations")]
    fn check_conflict(&self, conflict: &Conflict) {
        if let Conflict::Propagator(propagator_conflict) = conflict {
            self.run_checker(
                propagator_conflict.conjunction.clone(),
                None,
                &propagator_conflict.inference_code,
            );
        }
    }

    /// For every item on the trail starting at index `first_propagation_index`, run the
    /// inference checker for it.
    ///
    /// This method should be called after every propagator invocation, so all elements on the
    /// trail starting at `first_propagation_index` should be propagations. Otherwise this function
    /// will panic.
    ///
    /// If the checker rejects the inference, this method panics.
    #[cfg(feature = "check-propagations")]
    pub(crate) fn check_propagations(&mut self, first_propagation_index: usize) {
        let mut reason_buffer = vec![];

        for trail_index in first_propagation_index..self.assignments.num_trail_entries() {
            let entry = self.assignments.get_trail_entry(trail_index);

            let reason_ref = entry
                .reason
                .expect("propagations should only be checked after propagations");

            reason_buffer.clear();
            let inference_code = self.reason_store.get_or_compute(
                reason_ref,
                ExplanationContext::without_working_nogood(
                    &self.assignments,
                    trail_index,
                    &mut self.notification_engine,
                ),
                &mut self.propagators,
                &mut reason_buffer,
            );

            // A trail entry which removes a range of values propagates a disequality predicate
            // for every removed value.
            for propagated in entry.propagated_predicates() {
                self.run_checker(reason_buffer.clone(), Some(propagated), &inference_code);
            }
        }
    }

    /// Performs fixed-point propagation using the propagators defined in the [`State`].
    ///
    /// The posted [`Predicate`]s (using [`State::post`]) and added propagators (using
    /// [`State::add_propagator`]) cause propagators to be enqueued when the events that
    /// they have subscribed to are triggered. As propagation causes more changes to be made,
    /// more propagators are enqueued. This continues until applying all (enqueued)
    /// propagators leads to no more domain changes.
    ///
    /// It could be that the current [`State`] implies a conflict by propagation. In that case, an
    /// error with [`Conflict`] is returned.
    ///
    /// Once the [`State`] is conflicting, then the only operation that is defined is
    /// [`State::restore_to`]. All other operations and queries on the state are unspecified.
    pub fn propagate_to_fixed_point(&mut self) -> Result<(), Conflict> {
        // The initial domain events are due to the decision predicate.
        self.notification_engine
            .notify_propagators_about_domain_events(
                &self.assignments,
                &mut self.trailed_values,
                &mut self.propagators,
                &mut self.propagator_queue,
            );

        // Keep propagating until there are unprocessed propagators, or a conflict is detected.
        while let Some(propagator_id) = self.propagator_queue.pop() {
            self.propagate_by_id(propagator_id)?;
        }

        // Only check fixed point propagation if there was no reported conflict,
        // since otherwise the state may be inconsistent.
        pumpkin_assert_extreme!(DebugHelper::debug_fixed_point_propagation(
            &self.trailed_values,
            &self.assignments,
            &self.propagators,
            &self.notification_engine,
        ));

        Ok(())
    }
}

#[cfg(feature = "check-propagations")]
impl State {
    /// Run the checker for the given inference code on the given inference.
    fn run_checker(
        &self,
        premises: impl IntoIterator<Item = Predicate>,
        consequent: Option<Predicate>,
        inference_code: &InferenceCode,
    ) {
        // Checkers do not know the meaning of interval predicates, so every premise is rewritten
        // into the predicates over single values which are equivalent to it (other predicates are
        // kept as they are). Such a consequent does not correspond to a single predicate after
        // rewriting, so its negation is added to the premises instead and the inference is checked
        // as a conflict.
        let expand = |predicate: Predicate| self.assignments.expand_interval_predicate(predicate);
        let mut premises: Vec<_> = premises.into_iter().flat_map(expand).collect();
        let consequent = match consequent {
            Some(consequent) if consequent.is_interval_predicate() => {
                premises.extend(expand(!consequent));
                None
            }
            consequent => consequent,
        };

        // The premises are true on the trail and therefore consistent. After adding the negated
        // consequent they can be mutually exclusive (e.g., if a premise implies an interval
        // predicate which is the consequent), in which case the inference trivially holds.
        let Ok(variable_state) =
            VariableState::prepare_for_conflict_check(premises.iter().copied(), consequent)
        else {
            return;
        };

        let any_checker_accepts_inference = self
            .checkers
            .for_inference_code(inference_code)
            .any(|checker| checker.check(variable_state.clone(), &premises, consequent.as_ref()));

        assert!(
            any_checker_accepts_inference,
            "checker for inference code {:?} fails on inference {:?} -> {:?}",
            inference_code, premises, consequent,
        );
    }
}

impl State {
    /// This is a temporary accessor to help refactoring.
    pub(crate) fn get_solution_reference(&self) -> SolutionReference<'_> {
        SolutionReference::new(&self.assignments)
    }

    /// Returns a mapping of [`DomainId`] to variable name.
    pub(crate) fn variable_names(&self) -> &VariableNames {
        &self.variable_names
    }

    pub(crate) fn get_propagation_reason_trail_entry(
        &mut self,
        trail_position: usize,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
    ) -> InferenceCode {
        let entry = self.trail_entry(trail_position);
        let reason_ref = entry
            .reason
            .expect("Added by a propagator and must therefore have a reason");
        self.reason_store.get_or_compute(
            reason_ref,
            ExplanationContext::without_working_nogood(
                &self.assignments,
                trail_position,
                &mut self.notification_engine,
            ),
            &mut self.propagators,
            reason_buffer,
        )
    }
    /// Get the reason for a predicate being true and store it in `reason_buffer`.
    ///
    /// If the provided [`Predicate`] is propagated by a propagator, then the [`InferenceCode`]
    /// accompanies the propagation is returned.
    ///
    /// The provided `current_nogood` can be used by the propagator to provide a different reason;
    /// use [`CurrentNogood::empty`] otherwise.
    ///
    /// All the predicates appended to the `reason_buffer` will evaluate to `true`. The buffer
    /// is _not_ cleared before predicates are appended.
    ///
    /// If the provided predicate is not true, then this method will panic.
    pub fn get_propagation_reason(
        &mut self,
        predicate: Predicate,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
        current_nogood: CurrentNogood<'_>,
    ) -> Option<InferenceCode> {
        let trail_position = self
            .assignments
            .get_trail_position(&predicate)
            .unwrap_or_else(|| panic!("The predicate {predicate:?} must be true during conflict analysis. Bounds were {},{}", self.lower_bound(predicate.get_domain()), self.upper_bound(predicate.get_domain())));

        self.get_propagation_reason_at(predicate, trail_position, reason_buffer, current_nogood)
    }

    /// The same as [`State::get_propagation_reason`], given that `trail_position` is the trail
    /// position of the provided [`Predicate`] (see [`State::trail_position`]); this avoids looking
    /// up the trail position again if it is already known (e.g., during conflict analysis).
    pub fn get_propagation_reason_at(
        &mut self,
        predicate: Predicate,
        trail_position: usize,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
        current_nogood: CurrentNogood<'_>,
    ) -> Option<InferenceCode> {
        pumpkin_assert_moderate!(
            self.assignments.get_trail_position(&predicate) == Some(trail_position)
        );

        // TODO: this function could be put into the reason store

        // Note that this function can only be called with propagations, and never decision
        // predicates. Furthermore only predicate from the current checkpoint will be
        // considered. This is due to how the 1uip conflict analysis works: it scans the
        // predicates in reverse order of assignment, and stops as soon as there is only one
        // predicate from the current checkpoint in the learned nogood.

        // This means that the procedure would never ask for the reason of the decision predicate
        // from the current checkpoint, because that would mean that all other predicates from
        // the current checkpoint have been removed from the nogood, and the decision
        // predicate is the only one left, but in that case, the 1uip would terminate since
        // there would be only one predicate from the current checkpoint. For this
        // reason, it is safe to assume that in the following, that any input predicate is
        // indeed a propagated predicate.
        if self
            .assignments
            .is_initial_bound_at(predicate, trail_position)
        {
            return None;
        }

        let trail_entry = self.assignments.get_trail_entry(trail_position);

        // We distinguish between three cases:
        // 1) The predicate is explicitly present on the trail (possibly as one of the values, or an
        //    interval of the values, removed by a trail entry which removes a range of values).
        if self
            .assignments
            .trail_entry_covers(trail_position, predicate)
        {
            // A value which was removed because an interval predicate was posted is explained by
            // that interval predicate (which in turn is explained by the reason of the entry).
            if let Some(interval_predicate) =
                self.interval_predicate_explaining(predicate, trail_position)
            {
                reason_buffer.extend([interval_predicate]);
                return None;
            }

            let reason_ref = trail_entry.reason?;

            let explanation_context = ExplanationContext::new(
                &self.assignments,
                current_nogood,
                trail_position,
                &mut self.notification_engine,
            );

            let inference_code = self.reason_store.get_or_compute(
                reason_ref,
                explanation_context,
                &mut self.propagators,
                reason_buffer,
            );

            Some(inference_code)
        }
        // 2) The predicate is true due to a propagation, and not explicitly on the trail.
        // It is necessary to further analyse what was the reason for setting the predicate true.
        else {
            // An interval predicate is never explicitly on the trail; it is decomposed into
            // predicates over single values.
            if predicate.is_interval_predicate() {
                self.decompose_interval_predicate(predicate, trail_position, reason_buffer);
                return None;
            }

            // The reason for propagation depends on:
            // 1) The predicate on the trail at the moment the input predicate became true, and
            // 2) The input predicate.
            match (
                trail_entry.predicate.get_predicate_type(),
                predicate.get_predicate_type(),
            ) {
                (PredicateType::LowerBound, PredicateType::LowerBound) => {
                    let trail_lower_bound = trail_entry.predicate.get_right_hand_side();
                    let domain_id = predicate.get_domain();
                    let input_lower_bound = predicate.get_right_hand_side();
                    // Both the input predicate and the trail predicate are lower bound
                    // literals. Two cases to consider:
                    // 1) The trail predicate has a greater right-hand side, meaning
                    //  the reason for the input predicate is true is because a stronger
                    //  right-hand side predicate was posted. We can reuse the same
                    //  reason as for the trail bound.
                    //  todo: could consider lifting here, since the trail bound
                    //  might be too strong.
                    if trail_lower_bound > input_lower_bound {
                        reason_buffer.extend(std::iter::once(trail_entry.predicate));
                    }
                    // Otherwise, the input bound is strictly greater than the trailed
                    // bound. This means the reason is due to holes in the domain.
                    else {
                        // Note that the bounds cannot be equal.
                        // If the bound were equal, the predicate would be explicitly on the
                        // trail, so we would have detected this case earlier.
                        pumpkin_assert_simple!(trail_lower_bound < input_lower_bound);

                        // The reason for the propagation of the input predicate [x >= a] is
                        // because [x >= a-1] & [x != a]. Conflict analysis will then
                        // recursively decompose these further.

                        // Note that we do not need to worry about decreasing the lower
                        // bounds so much so that it reaches its root lower bound, for which
                        // there is no reason since it is given as input to the problem.
                        // We cannot reach the original lower bound since in the 1uip, we
                        // only look for reasons for predicates from the current decision
                        // level, and we never look for reasons at the root level.

                        // With interval predicates, rather than doing this one value at a time,
                        // the reason is directly given as the trail predicate together with the
                        // removed values in between, which is what this recursion would lead to.
                        if self.explain_with_interval_predicates {
                            reason_buffer.extend(std::iter::once(trail_entry.predicate));
                            self.extend_with_removed_pieces(
                                domain_id,
                                trail_lower_bound,
                                input_lower_bound - 1,
                                reason_buffer,
                            );
                        } else {
                            let one_less_bound_predicate =
                                predicate!(domain_id >= input_lower_bound - 1);
                            let not_equals_predicate =
                                predicate!(domain_id != input_lower_bound - 1);
                            reason_buffer.extend(std::iter::once(one_less_bound_predicate));
                            reason_buffer.extend(std::iter::once(not_equals_predicate));
                        }
                    }
                }
                (PredicateType::LowerBound, PredicateType::NotEqual) => {
                    let trail_lower_bound = trail_entry.predicate.get_right_hand_side();
                    let not_equal_constant = predicate.get_right_hand_side();
                    // The trail entry is a lower bound literal,
                    // and the input predicate is a not equals.
                    // Only one case to consider:
                    // The trail lower bound is greater than the not_equals_constant,
                    // so it safe to take the reason from the trail.
                    // todo: lifting could be used here
                    pumpkin_assert_simple!(trail_lower_bound > not_equal_constant);
                    reason_buffer.extend(std::iter::once(trail_entry.predicate));
                }
                (PredicateType::LowerBound, PredicateType::Equal) => {
                    let equality_constant = predicate.get_right_hand_side();
                    // The input predicate is an equality predicate, and the trail predicate
                    // is a lower bound predicate. This means that the time of posting the
                    // trail predicate is when the input predicate became true.

                    // Note that the input equality constant does _not_ necessarily equal
                    // the trail lower bound. This would be the
                    // case when the the trail lower bound is lower than the input equality
                    // constant, but due to holes in the domain, the lower bound got raised
                    // to just the value of the equality constant.
                    // For example, {1, 2, 3, 10}, then posting [x >= 5] will raise the
                    // lower bound to x >= 10.

                    let predicate_lb = predicate!(predicate.get_domain() >= equality_constant);
                    let predicate_ub = predicate!(predicate.get_domain() <= equality_constant);
                    reason_buffer.extend(std::iter::once(predicate_lb));
                    reason_buffer.extend(std::iter::once(predicate_ub));
                }
                (PredicateType::UpperBound, PredicateType::UpperBound) => {
                    let trail_upper_bound = trail_entry.predicate.get_right_hand_side();
                    let input_upper_bound = predicate.get_right_hand_side();
                    // Both the input and trail predicates are upper bound predicates.
                    // There are two scenarios to consider:
                    // 1) The input upper bound is greater than the trail upper bound, meaning that
                    //    the reason for the input predicate is the propagation of a stronger upper
                    //    bound. We can safely use the reason for of the trail predicate as the
                    //    reason for the input predicate.
                    // todo: lifting could be applied here.
                    if trail_upper_bound < input_upper_bound {
                        reason_buffer.extend(std::iter::once(trail_entry.predicate));
                    } else {
                        // I think it cannot be that the bounds are equal, since otherwise we
                        // would have found the predicate explicitly on the trail.
                        pumpkin_assert_simple!(trail_upper_bound > input_upper_bound);

                        // The input upper bound is greater than the trail predicate, meaning
                        // that holes in the domain also played a rule in lowering the upper
                        // bound.

                        // The reason of the input predicate [x <= a] is computed recursively as
                        // the reason for [x <= a + 1] & [x != a + 1].

                        // With interval predicates, rather than doing this one value at a time,
                        // the reason is directly given as the trail predicate together with the
                        // removed values in between, which is what this recursion would lead to.
                        if self.explain_with_interval_predicates {
                            reason_buffer.extend(std::iter::once(trail_entry.predicate));
                            self.extend_with_removed_pieces(
                                predicate.get_domain(),
                                input_upper_bound + 1,
                                trail_upper_bound,
                                reason_buffer,
                            );
                        } else {
                            let new_ub_predicate =
                                predicate!(predicate.get_domain() <= input_upper_bound + 1);
                            let not_equal_predicate =
                                predicate!(predicate.get_domain() != input_upper_bound + 1);
                            reason_buffer.extend(std::iter::once(new_ub_predicate));
                            reason_buffer.extend(std::iter::once(not_equal_predicate));
                        }
                    }
                }
                (PredicateType::UpperBound, PredicateType::NotEqual) => {
                    let trail_upper_bound = trail_entry.predicate.get_right_hand_side();
                    let not_equal_constant = predicate.get_right_hand_side();
                    // The input predicate is a not equal predicate, and the trail predicate is
                    // an upper bound predicate. This is only possible when the upper bound was
                    // pushed below the not equals value. Otherwise the hole would have been
                    // explicitly placed on the trail and we would have found it earlier.
                    pumpkin_assert_simple!(not_equal_constant > trail_upper_bound);

                    // The bound was set past the not equals, so we can safely returns the trail
                    // reason. todo: can do lifting here.
                    reason_buffer.extend(std::iter::once(trail_entry.predicate));
                }
                (PredicateType::UpperBound, PredicateType::Equal) => {
                    let equality_constant = predicate.get_right_hand_side();
                    // The input predicate is an equality predicate, and the trail predicate
                    // is an upper bound predicate. This means that the time of posting the
                    // trail predicate is when the input predicate became true.

                    // Note that the input equality constant does _not_ necessarily equal
                    // the trail upper bound. This would be the
                    // case when the the trail upper bound is greater than the input equality
                    // constant, but due to holes in the domain, the upper bound got lowered
                    // to just the value of the equality constant.
                    // For example, x = {1, 2, 3, 8, 15}, setting [x <= 12] would lower the
                    // upper bound to x <= 8.

                    // Note that it could be that one of the two predicates are decision
                    // predicates, so we need to use the substitute functions.

                    let predicate_lb = predicate!(predicate.get_domain() >= equality_constant);
                    let predicate_ub = predicate!(predicate.get_domain() <= equality_constant);
                    reason_buffer.extend(std::iter::once(predicate_lb));
                    reason_buffer.extend(std::iter::once(predicate_ub));
                }
                (PredicateType::NotEqual, PredicateType::LowerBound) => {
                    let not_equal_constant = trail_entry.predicate.get_right_hand_side();
                    let input_lower_bound = predicate.get_right_hand_side();
                    // The trail predicate is not equals, but the input predicate is a lower
                    // bound predicate. This means that creating the hole in the domain resulted
                    // in raising the lower bound.

                    // I think this holds. The not_equals_constant cannot be greater, since that
                    // would not impact the lower bound. It can also not be the same, since
                    // creating a hole cannot result in the lower bound being raised to the
                    // hole, there must be some other reason for that to happen, which we would
                    // find earlier.
                    pumpkin_assert_simple!(input_lower_bound > not_equal_constant);

                    // The reason for the input predicate [x >= a] is computed recursively as
                    // the reason for [x >= a - 1] & [x != a - 1]. With interval predicates,
                    // rather than doing this one value at a time, the reason is directly given
                    // as the lower bound before this trail entry together with the removed
                    // values in between, which is what this recursion would lead to.
                    let domain = predicate.get_domain();
                    if self.explain_with_interval_predicates {
                        let lower_bound_before = self
                            .assignments
                            .get_lower_bound_at_trail_position(domain, trail_position - 1);
                        pumpkin_assert_simple!(lower_bound_before <= not_equal_constant);

                        reason_buffer
                            .extend(std::iter::once(predicate!(domain >= lower_bound_before)));
                        self.extend_with_removed_pieces(
                            domain,
                            lower_bound_before,
                            input_lower_bound - 1,
                            reason_buffer,
                        );
                    } else {
                        let new_lb_predicate = predicate!(domain >= input_lower_bound - 1);
                        let new_not_equals_predicate = predicate!(domain != input_lower_bound - 1);
                        reason_buffer.extend(std::iter::once(new_lb_predicate));
                        reason_buffer.extend(std::iter::once(new_not_equals_predicate));
                    }
                }
                (PredicateType::NotEqual, PredicateType::UpperBound) => {
                    let not_equal_constant = trail_entry.predicate.get_right_hand_side();
                    let input_upper_bound = predicate.get_right_hand_side();
                    // The trail predicate is not equals, but the input predicate is an upper
                    // bound predicate. This means that creating the hole in the domain resulted
                    // in lower the upper bound.

                    // I think this holds. The not_equals_constant cannot be smaller, since that
                    // would not impact the upper bound. It can also not be the same, since
                    // creating a hole cannot result in the upper bound being lower to the
                    // hole, there must be some other reason for that to happen, which we would
                    // find earlier.
                    //
                    // If the trail entry removed a range of values `not_equal_constant..=end`,
                    // then the upper bound was lowered below `not_equal_constant`, so any
                    // upper-bound smaller than `end` became true at this trail entry.
                    let last_removed_value = trail_entry.range_end.unwrap_or(not_equal_constant);
                    pumpkin_assert_simple!(input_upper_bound < last_removed_value);

                    // The reason for the input predicate [x <= a] is computed recursively as
                    // the reason for [x <= a + 1] & [x != a + 1]. With interval predicates,
                    // rather than doing this one value at a time, the reason is directly given
                    // as the upper bound before this trail entry together with the removed
                    // values in between, which is what this recursion would lead to.
                    let domain = predicate.get_domain();
                    if self.explain_with_interval_predicates {
                        let upper_bound_before = self
                            .assignments
                            .get_upper_bound_at_trail_position(domain, trail_position - 1);
                        pumpkin_assert_simple!(upper_bound_before >= last_removed_value);

                        reason_buffer
                            .extend(std::iter::once(predicate!(domain <= upper_bound_before)));
                        self.extend_with_removed_pieces(
                            domain,
                            input_upper_bound + 1,
                            upper_bound_before,
                            reason_buffer,
                        );
                    } else {
                        let new_ub_predicate = predicate!(domain <= input_upper_bound + 1);
                        let new_not_equals_predicate = predicate!(domain != input_upper_bound + 1);
                        reason_buffer.extend(std::iter::once(new_ub_predicate));
                        reason_buffer.extend(std::iter::once(new_not_equals_predicate));
                    }
                }
                (PredicateType::NotEqual, PredicateType::Equal) => {
                    let equality_constant = predicate.get_right_hand_side();
                    // The trail predicate is not equals, but the input predicate is
                    // equals. The only time this could is when the not equals forces the
                    // lower/upper bounds to meet. So we simply look for the reasons for those
                    // bounds recursively.

                    // Note that it could be that one of the two predicates are decision
                    // predicates, so we need to use the substitute functions.

                    let predicate_lb = predicate!(predicate.get_domain() >= equality_constant);
                    let predicate_ub = predicate!(predicate.get_domain() <= equality_constant);

                    reason_buffer.extend(std::iter::once(predicate_lb));
                    reason_buffer.extend(std::iter::once(predicate_ub));
                }
                (
                    PredicateType::Equal,
                    PredicateType::LowerBound | PredicateType::UpperBound | PredicateType::NotEqual,
                ) => {
                    // The trail predicate is equality, but the input predicate is either a
                    // lower-bound, upper-bound, or not equals.
                    //
                    // TODO: could consider lifting here
                    reason_buffer.extend(std::iter::once(trail_entry.predicate))
                }
                _ => unreachable!(
                    "Unreachable combination of {} and {}",
                    trail_entry.predicate, predicate
                ),
            };
            None
        }
    }
}

impl State {
    /// If the provided disequality predicate is true because its value was removed when an
    /// interval predicate was posted, then returns that interval predicate, provided that it was
    /// true at `max_trail_position`.
    ///
    /// The interval predicate implies the disequality predicate, so it can replace the disequality
    /// predicate in a reason or a nogood; the trail position condition ensures that a reason does
    /// not contain predicates which became true after the predicate it explains.
    pub(crate) fn interval_predicate_explaining(
        &self,
        predicate: Predicate,
        max_trail_position: usize,
    ) -> Option<Predicate> {
        let interval_predicate = self.interval_predicate_removing(predicate)?;
        (self.assignments.get_trail_position(&interval_predicate)? <= max_trail_position)
            .then_some(interval_predicate)
    }

    /// If the provided disequality predicate is true because its value was removed when an
    /// interval predicate was posted, then returns that interval predicate.
    pub(crate) fn interval_predicate_removing(&self, predicate: Predicate) -> Option<Predicate> {
        if !predicate.is_not_equal_predicate() {
            return None;
        }

        let trail_position = self.assignments.get_trail_position(&predicate)?;
        let trail_entry = self.assignments.get_trail_entry(trail_position);
        if !trail_entry.covers(predicate) {
            return None;
        }

        Some(Predicate::new_interval(
            predicate.get_domain(),
            PredicateType::NotInInterval,
            trail_entry.interval_id?,
        ))
    }

    /// Adds predicates to `reason_buffer` which state that the values `from..=to` of `domain` are
    /// removed; all of these values should be in pieces of removed values (see
    /// `Assignments::removed_pieces_in_range`).
    ///
    /// A piece of several values is added as one interval predicate (which the trail entry which
    /// removed the piece explicitly set to true), and a single value as a disequality predicate.
    fn extend_with_removed_pieces(
        &mut self,
        domain: DomainId,
        from: i32,
        to: i32,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
    ) {
        let pieces: Vec<(i32, i32)> = self
            .assignments
            .removed_pieces_in_range(domain, from, to)
            .collect();
        pumpkin_assert_moderate!(
            pieces
                .iter()
                .map(|&(start, end)| (end - start + 1) as usize)
                .sum::<usize>()
                == (to - from + 1) as usize,
            "the values {from}..={to} of {domain} should all be removed"
        );

        for (start, end) in pieces {
            if start == end {
                reason_buffer.extend([predicate!(domain != start)]);
            } else {
                let piece_predicate = self
                    .assignments
                    .not_in_interval_predicate(domain, start, end);
                reason_buffer.extend([piece_predicate]);
            }
        }
    }

    /// Adds predicates to `reason_buffer` which imply the provided interval predicate, and which
    /// were true at the provided trail position (at which the interval predicate became true).
    ///
    /// The values of a `[x not in [a, b]]` within the bounds are split into the pieces which were
    /// each removed by a single trail entry (see [`State::extend_with_removed_pieces`]).
    fn decompose_interval_predicate(
        &mut self,
        predicate: Predicate,
        trail_position: usize,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
    ) {
        let domain = predicate.get_domain();
        let (lower_bound, upper_bound) = self.assignments.interval(predicate);

        match predicate.get_predicate_type() {
            PredicateType::InInterval => reason_buffer.extend([
                predicate!(domain >= lower_bound),
                predicate!(domain <= upper_bound),
            ]),
            PredicateType::NotInInterval => {
                // The bounds are taken from before the trail entry with which the interval
                // predicate became true, together with the bound which that entry explicitly set
                // (if any). A bound which was changed by the entry due to the values of the
                // interval being holes cannot be used, since it would be explained using these
                // values (and thus using the interval predicate), leading to a cycle.
                let position_before = trail_position.saturating_sub(1);
                let entry_predicate = self.assignments.get_trail_entry(trail_position).predicate;
                let entry_value = entry_predicate.get_right_hand_side();

                let mut domain_lower_bound = self
                    .assignments
                    .get_lower_bound_at_trail_position(domain, position_before);
                if entry_predicate.is_lower_bound_predicate()
                    || entry_predicate.is_equality_predicate()
                {
                    domain_lower_bound = domain_lower_bound.max(entry_value);
                }
                let mut domain_upper_bound = self
                    .assignments
                    .get_upper_bound_at_trail_position(domain, position_before);
                if entry_predicate.is_upper_bound_predicate()
                    || entry_predicate.is_equality_predicate()
                {
                    domain_upper_bound = domain_upper_bound.min(entry_value);
                }

                if domain_upper_bound < lower_bound {
                    reason_buffer.extend([predicate!(domain <= lower_bound - 1)]);
                } else if domain_lower_bound > upper_bound {
                    reason_buffer.extend([predicate!(domain >= upper_bound + 1)]);
                } else {
                    // The values of the interval outside of the bounds are excluded by the bounds,
                    // and the values within the bounds were removed before or by the trail entry.
                    if domain_lower_bound > lower_bound {
                        reason_buffer.extend([predicate!(domain >= domain_lower_bound)]);
                    }
                    if domain_upper_bound < upper_bound {
                        reason_buffer.extend([predicate!(domain <= domain_upper_bound)]);
                    }
                    self.extend_with_removed_pieces(
                        domain,
                        lower_bound.max(domain_lower_bound),
                        upper_bound.min(domain_upper_bound),
                        reason_buffer,
                    );
                }
            }
            _ => unreachable!("{predicate} is not an interval predicate"),
        }
    }

    pub fn get_domains(&mut self) -> Domains<'_> {
        Domains::new(&self.assignments, &mut self.trailed_values)
    }

    pub fn get_propagation_context(&mut self) -> PropagationContext<'_> {
        PropagationContext::new(
            &mut self.trailed_values,
            &mut self.assignments,
            &mut self.reason_store,
            &mut self.notification_engine,
            PropagatorId(0),
        )
    }
}

#[cfg(test)]
mod tests {
    use crate::conjunction;
    use crate::containers::StorageKey;
    use crate::declare_inference_label;
    use crate::engine::cp::reason::StoredReason;
    use crate::predicate;
    use crate::proof::InferenceCode;
    use crate::propagation::PropagationContext;
    use crate::state::CurrentNogood;
    use crate::state::PropagatorId;
    use crate::state::State;
    use crate::variables::TransformableVariable;

    declare_inference_label!(TestLabel);

    #[test]
    fn reason_correct_after_creation_variable() {
        let mut state = State::default();

        let y = state.new_interval_variable(0, 10, None);
        let x = state.new_interval_variable(0, 10, None);

        let tag = state.new_constraint_tag();
        let result = state.post_with_reason(
            predicate!(x >= 5),
            conjunction!([y >= 5]),
            InferenceCode::new(tag, TestLabel),
            PropagatorId::create_from_index(0),
        );

        assert_eq!(result, Ok(()));

        let mut buffer = vec![];
        let _ =
            state.get_propagation_reason(predicate!(x >= 5), &mut buffer, CurrentNogood::empty());

        assert_eq!(buffer, vec![predicate!(y >= 5)])
    }

    #[test]
    fn restore_to_current_checkpoint_is_no_op() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);

        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 5)).expect("no conflict");

        let unfixed = state.restore_to(state.get_checkpoint());

        assert!(unfixed.is_empty());
        assert_eq!(state.get_checkpoint(), 1);
        assert_eq!(state.lower_bound(x), 5);
        assert_eq!(state.statistics.sum_of_backjumps, 0);
        assert_eq!(state.statistics.num_backjumps, 0);
    }

    #[test]
    fn interval_predicates_are_decomposed_into_removed_pieces() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);
        let not_in = state.assignments.not_in_interval_predicate(x, 3, 6);

        let reason_of = |state: &mut State, predicate: crate::predicates::Predicate| {
            let mut buffer = vec![];
            let inference_code =
                state.get_propagation_reason(predicate, &mut buffer, CurrentNogood::empty());
            assert!(inference_code.is_none());
            buffer
        };

        // All values of the interval are holes.
        state.new_checkpoint();
        for value in 3..=6 {
            let _ = state.post(predicate!(x != value)).expect("no conflict");
        }
        assert_eq!(
            reason_of(&mut state, not_in),
            (3..=6)
                .map(|value| predicate!(x != value))
                .collect::<Vec<_>>()
        );

        // The upper-bound lies below the interval.
        let _ = state.restore_to(0);
        state.new_checkpoint();
        let _ = state.post(predicate!(x <= 1)).expect("no conflict");
        assert_eq!(reason_of(&mut state, not_in), vec![predicate!(x <= 2)]);

        // The lower-bound lies above the interval.
        let _ = state.restore_to(0);
        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 8)).expect("no conflict");
        assert_eq!(reason_of(&mut state, not_in), vec![predicate!(x >= 7)]);

        // The values of the interval are removed together with the lower-bound by one trail entry;
        // the interval predicate is then explicitly set by that trail entry (and explained by its
        // reason) rather than decomposed.
        let _ = state.restore_to(0);
        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 2)).expect("no conflict");
        let _ = state
            .assignments
            .remove_range_from_domain(x, 2, 6, None, &mut state.notification_engine)
            .expect("no conflict");
        assert!(state.is_on_trail(not_in));

        // The values of the interval are removed by several trail entries; the interval predicate
        // is decomposed into the pieces removed by each of them.
        let _ = state.restore_to(0);
        state.new_checkpoint();
        let _ = state
            .assignments
            .remove_range_from_domain(x, 2, 4, None, &mut state.notification_engine)
            .expect("no conflict");
        let _ = state.post(predicate!(x != 5)).expect("no conflict");
        let _ = state
            .assignments
            .remove_range_from_domain(x, 6, 8, None, &mut state.notification_engine)
            .expect("no conflict");
        let first_piece = state.assignments.not_in_interval_predicate(x, 3, 4);
        assert_eq!(
            reason_of(&mut state, not_in),
            vec![first_piece, predicate!(x != 5), predicate!(x != 6)]
        );
        assert!(state.is_on_trail(first_piece));

        // A lower-bound within the interval is set, and raised above the interval since the
        // remaining values of the interval are holes; only the lower-bound which was set is used.
        let _ = state.restore_to(0);
        state.new_checkpoint();
        for value in 4..=6 {
            let _ = state.post(predicate!(x != value)).expect("no conflict");
        }
        let _ = state.post(predicate!(x >= 4)).expect("no conflict");
        assert_eq!(
            reason_of(&mut state, not_in),
            vec![
                predicate!(x >= 4),
                predicate!(x != 4),
                predicate!(x != 5),
                predicate!(x != 6),
            ]
        );

        // The domain lies within the interval.
        let _ = state.restore_to(0);
        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 4)).expect("no conflict");
        let _ = state.post(predicate!(x <= 5)).expect("no conflict");
        assert_eq!(
            reason_of(&mut state, !not_in),
            vec![predicate!(x >= 3), predicate!(x <= 6)]
        );
    }

    #[test]
    fn values_removed_by_range_are_explained_by_its_reason() {
        let mut state = State::default();
        let y = state.new_interval_variable(0, 10, None);
        let x = state.new_interval_variable(0, 10, None);

        let tag = state.new_constraint_tag();
        let slot = state.reason_store.new_slot();
        let removed = state
            .assignments
            .remove_range_from_domain(
                x,
                0,
                3,
                Some(slot.reason_ref()),
                &mut state.notification_engine,
            )
            .expect("non-empty domain");
        assert!(removed);
        let _ = slot.populate(
            PropagatorId::create_from_index(0),
            StoredReason::Eager(conjunction!([y >= 5]), InferenceCode::new(tag, TestLabel)),
        );

        // A value inside the range is explicitly on the trail, with the reason of the range.
        assert!(state.is_on_trail(predicate!(x != 2)));
        let mut buffer = vec![];
        let inference_code =
            state.get_propagation_reason(predicate!(x != 2), &mut buffer, CurrentNogood::empty());
        assert!(inference_code.is_some());
        assert_eq!(buffer, vec![predicate!(y >= 5)]);

        // The lower-bound which was raised by the range is explained using the last removed
        // value.
        let mut buffer = vec![];
        let inference_code =
            state.get_propagation_reason(predicate!(x >= 4), &mut buffer, CurrentNogood::empty());
        assert!(inference_code.is_none());
        assert_eq!(buffer, vec![predicate!(x >= 3), predicate!(x != 3)]);

        // With interval predicates, it is explained using the lower-bound before the range was
        // removed, together with the removed values.
        state.explain_with_interval_predicates = true;
        let mut buffer = vec![];
        let inference_code =
            state.get_propagation_reason(predicate!(x >= 4), &mut buffer, CurrentNogood::empty());
        assert!(inference_code.is_none());
        let removed_values = state.assignments.not_in_interval_predicate(x, 0, 3);
        assert_eq!(buffer, vec![predicate!(x >= 0), removed_values]);
    }

    #[test]
    fn upper_bound_lowered_by_range_is_explained_by_removed_values() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);

        let tag = state.new_constraint_tag();
        let slot = state.reason_store.new_slot();
        let removed = state
            .assignments
            .remove_range_from_domain(
                x,
                7,
                10,
                Some(slot.reason_ref()),
                &mut state.notification_engine,
            )
            .expect("non-empty domain");
        assert!(removed);
        let _ = slot.populate(
            PropagatorId::create_from_index(0),
            StoredReason::Eager(conjunction!(), InferenceCode::new(tag, TestLabel)),
        );

        // The range [7, 10] lowered the upper-bound to 6; an upper-bound within the range is
        // explained using the next removed value.
        let mut buffer = vec![];
        let inference_code =
            state.get_propagation_reason(predicate!(x <= 8), &mut buffer, CurrentNogood::empty());
        assert!(inference_code.is_none());
        assert_eq!(buffer, vec![predicate!(x <= 9), predicate!(x != 9)]);

        // With interval predicates, it is explained using the upper-bound before the range was
        // removed, together with the removed values above it.
        state.explain_with_interval_predicates = true;
        let mut buffer = vec![];
        let inference_code =
            state.get_propagation_reason(predicate!(x <= 8), &mut buffer, CurrentNogood::empty());
        assert!(inference_code.is_none());
        let removed_values = state.assignments.not_in_interval_predicate(x, 9, 10);
        assert_eq!(buffer, vec![predicate!(x <= 10), removed_values]);
    }

    #[test]
    fn remove_range_of_view_removes_range_of_underlying_domain() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);
        let tag = state.new_constraint_tag();
        let inference_code = InferenceCode::new(tag, TestLabel);
        let num_trail_entries = state.assignments.num_trail_entries();

        let mut context = PropagationContext::new(
            &mut state.trailed_values,
            &mut state.assignments,
            &mut state.reason_store,
            &mut state.notification_engine,
            PropagatorId::create_from_index(0),
        );
        // The values -9..=-3 of -2 * x correspond to the values 2..=4 of x.
        context
            .remove_range(&x.scaled(-2), -9, -3, (conjunction!(), &inference_code))
            .expect("non-empty domain");
        // A constant is not a view over a domain; removing values other than the constant has no
        // effect.
        context
            .remove_range(&5, 6, 10, (conjunction!(), &inference_code))
            .expect("non-empty domain");

        assert_eq!(
            state.assignments.get_domain_iterator(x).collect::<Vec<_>>(),
            vec![0, 1, 5, 6, 7, 8, 9, 10]
        );
        // The range is removed using a single trail entry.
        assert_eq!(state.assignments.num_trail_entries(), num_trail_entries + 1);
    }

    #[test]
    fn extension_variable_survives_backtracking_past_creation() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);

        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 2)).expect("no conflict");
        state.new_checkpoint();

        let y = state.new_extension_variable(0, 10, None);
        assert!(state.is_implied_by_initial_domain(predicate!(y >= 0)));
        assert!(state.is_implied_by_initial_domain(predicate!(y <= 10)));

        let _ = state.post(predicate!(y >= 3)).expect("no conflict");
        state.new_checkpoint();
        let _ = state.post(predicate!(y <= 7)).expect("no conflict");

        assert!(!state.is_implied_by_initial_domain(predicate!(y >= 3)));
        assert_eq!(
            state.get_checkpoint_for_predicate(predicate!(y >= 3)),
            Some(2)
        );
        assert_eq!(
            state.get_checkpoint_for_predicate(predicate!(y <= 7)),
            Some(3)
        );

        let _ = state.restore_to(2);
        assert_eq!(state.lower_bound(y), 3);
        assert_eq!(state.upper_bound(y), 10);

        let _ = state.restore_to(0);
        assert_eq!(state.lower_bound(x), 0);
        assert_eq!(state.lower_bound(y), 0);
        assert_eq!(state.upper_bound(y), 10);
        assert_eq!(
            state.get_checkpoint_for_predicate(predicate!(y >= 0)),
            Some(0)
        );

        // The domain can still be used after backtracking past its creation.
        let _ = state.post(predicate!(y >= 4)).expect("no conflict");
        state.new_checkpoint();
        let _ = state.post(predicate!(y <= 4)).expect("no conflict");
        assert_eq!(state.fixed_value(y), Some(4));

        let _ = state.restore_to(0);
        assert_eq!(state.lower_bound(y), 4);
        assert_eq!(state.upper_bound(y), 10);
    }

    #[test]
    fn extension_literal_can_be_created_during_search() {
        let mut state = State::default();

        state.new_checkpoint();
        let literal = state.new_extension_literal(None);
        assert_eq!(state.get_literal_value(literal), None);

        let _ = state
            .post(literal.get_true_predicate())
            .expect("no conflict");
        assert_eq!(state.get_literal_value(literal), Some(true));

        let _ = state.restore_to(0);
        assert_eq!(state.get_literal_value(literal), None);
    }

    /// The nogood `[y == 1] /\ [x >= 3] /\ [x <= 8]` together with the interval predicate
    /// `[x not in [lower_bound, upper_bound]]`, where the nogood checker is registered for the
    /// returned inference code.
    #[cfg(feature = "check-propagations")]
    fn nogood_with_interval_predicate(
        lower_bound: i32,
        upper_bound: i32,
    ) -> (
        State,
        crate::variables::DomainId,
        crate::predicates::Predicate,
        InferenceCode,
    ) {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);
        let y = state.new_interval_variable(0, 10, None);
        let not_in = state
            .assignments
            .not_in_interval_predicate(x, lower_bound, upper_bound);

        let constraint_tag = state.new_constraint_tag();
        let inference_code = state.add_inference_checker(
            constraint_tag,
            TestLabel,
            crate::propagators::nogoods::NogoodChecker {
                nogood: vec![predicate![y == 1], predicate![x >= 3], predicate![x <= 8]].into(),
            },
        );

        (state, y, not_in, inference_code)
    }

    #[test]
    #[cfg(feature = "check-propagations")]
    fn checker_accepts_interval_predicate_as_consequent() {
        let (state, y, not_in, inference_code) = nogood_with_interval_predicate(3, 5);

        state.run_checker([predicate![y == 1]], Some(not_in), &inference_code);
    }

    #[test]
    #[cfg(feature = "check-propagations")]
    #[should_panic(expected = "fails on inference")]
    fn checker_rejects_interval_predicate_not_implied_by_nogood() {
        // The value 2 is not excluded by the nogood.
        let (state, y, not_in, inference_code) = nogood_with_interval_predicate(2, 5);

        state.run_checker([predicate![y == 1]], Some(not_in), &inference_code);
    }

    #[test]
    #[cfg(feature = "check-propagations")]
    fn checker_accepts_interval_predicate_as_premise() {
        let (state, y, not_in, inference_code) = nogood_with_interval_predicate(3, 5);

        state.run_checker([!not_in], Some(predicate![y != 1]), &inference_code);
    }
}
