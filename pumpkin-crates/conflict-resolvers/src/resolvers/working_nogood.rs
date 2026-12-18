use pumpkin_core::asserts::pumpkin_assert_eq_simple;
use pumpkin_core::asserts::pumpkin_assert_moderate;
use pumpkin_core::asserts::pumpkin_assert_simple;
use pumpkin_core::conflict_resolving::ConflictAnalysisContext;
use pumpkin_core::containers::HashMap;
use pumpkin_core::containers::KeyValueHeap;
use pumpkin_core::containers::StorageKey;
use pumpkin_core::create_statistics_struct;
use pumpkin_core::predicates::Predicate;
use pumpkin_core::predicates::PredicateIdGenerator;
use pumpkin_core::propagation::PredicateId;
use pumpkin_core::propagation::ReadDomains;
use pumpkin_core::state::CurrentNogood;
#[cfg(doc)]
use pumpkin_core::state::State;
use pumpkin_core::statistics::Statistic;
use pumpkin_core::statistics::StatisticLogger;
use pumpkin_core::statistics::moving_averages::MovingAverage;
use pumpkin_core::variables::DomainId;

use crate::minimisers::IterativeMinimiser;
use crate::minimisers::ProcessingResult;
use crate::resolvers::AnalysisMode;
use crate::resolvers::CpipStatistics;

#[derive(Debug, Clone)]
pub(crate) struct WorkingNogood {
    /// Heap containing the predicates which still need to be processed; sorted non-increasing
    /// based on trail-index where implied predicates are processed first.
    to_process_heap: KeyValueHeap<PredicateId, u32>,
    /// Predicates which have been processed and have been determined to be (potentially) part of
    /// the nogood.
    ///
    /// Note that this structure may contain duplicates which are removed at the end by semantic
    /// minimisation.
    processed_nogood_predicates: Vec<Predicate>,
    /// A helper for keeping track of how many [`Predicate`]s concerning a specific [`DomainId`]
    /// are present in the working nogood.
    ///
    /// This is used when determining when to stop resolving when using CPIP learning (see
    /// [`AnalysisMode::CPIP`]).
    unique_variable_helper: HashMap<DomainId, u32>,
    /// Whether to perform iterative minimisation.
    ///
    /// Iterative minimisation is semantic minimisation applied *while* resolving.
    iterative_minimisation: bool,
    /// The structure used for iterative minimisation.
    iterative_minimiser: IterativeMinimiser,
    iterative_minimisation_statistics: IterativeMinimisationStatistics,
    /// The predicate which replaced other predicates in the nogood and still needs to be added
    /// (see [`WorkingNogood::add_predicate_to_conflict_nogood`]).
    replacing_predicate: Option<Predicate>,
}

create_statistics_struct!(IterativeMinimisationStatistics {
    /// The number of removed predicates by iterative minimisation.
    num_removed: usize,
    /// The number of removed predicates from the current decision level.
    num_removed_current_decision_level: usize,
    /// The number of removed predicates from the previous decision level.
    num_removed_previous_decision_level: usize
});

impl WorkingNogood {
    pub(crate) fn new(iterative_minimisation: bool) -> Self {
        Self {
            to_process_heap: Default::default(),
            processed_nogood_predicates: Default::default(),
            unique_variable_helper: Default::default(),
            iterative_minimisation,
            iterative_minimiser: Default::default(),
            iterative_minimisation_statistics: Default::default(),
            replacing_predicate: None,
        }
    }

    pub(crate) fn iterative_minimisation(&self) -> bool {
        self.iterative_minimisation
    }
}

/// Internal methods for removing from/adding to the working nogood.
impl WorkingNogood {
    /// Adds an asserting predicate to the [`WorkingNogood`].
    ///
    /// **Note** - This can be called multiple times when using CPIP nogoods (see
    /// [`AnalysisMode`]).
    fn add_asserting_predicate(&mut self, predicate: Predicate) {
        // We push it directly into a vector since we do not need to resolve upon it
        self.processed_nogood_predicates.push(predicate);
    }

    /// Adds a predicate to the current working nogood which is from the current checkpoint.
    ///
    /// The `trail_position` is the trail position of the `predicate` (see
    /// [`State::trail_position`]).
    fn add_predicate_current_checkpoint(
        &mut self,
        predicate: Predicate,
        trail_position: usize,
        context: &mut ConflictAnalysisContext<'_>,
        predicate_id_generator: &mut PredicateIdGenerator,
        mode: AnalysisMode,
    ) {
        let predicate_id = predicate_id_generator.get_id(predicate);

        if self.is_redundant(
            predicate,
            context,
            predicate_id,
            predicate_id_generator,
            mode,
        ) {
            self.iterative_minimisation_statistics
                .num_removed_current_decision_level += 1;
            return;
        }

        // We first retrieve the value that the predicate will get in the heap
        let heap_value = get_heap_value(predicate, trail_position, context);

        // Next, we restore the key in the heap
        self.to_process_heap.restore_key(predicate_id);
        // And increment its value
        self.to_process_heap.increment(predicate_id, heap_value);

        // We also update the unique variable helper structure
        mode.predicate_added_to_nogood(predicate, &mut self.unique_variable_helper);

        if self.iterative_minimisation {
            self.iterative_minimiser.apply_predicate(predicate, context);
        }
    }

    /// Adds a predicate to the current working nogood which is from the current checkpoint.
    fn add_predicate_previous_checkpoint(
        &mut self,
        predicate: Predicate,
        context: &mut ConflictAnalysisContext<'_>,
        predicate_id_generator: &mut PredicateIdGenerator,
        mode: AnalysisMode,
    ) {
        if self.is_redundant(
            predicate,
            context,
            predicate_id_generator.get_id(predicate),
            predicate_id_generator,
            mode,
        ) {
            self.iterative_minimisation_statistics
                .num_removed_previous_decision_level += 1;
            return;
        }

        // We push it directly into a vector since we do not need to resolve upon it
        self.processed_nogood_predicates.push(predicate);

        // If we are performing iterative minimisation, then we also add it to the iterative
        // minimiser
        if self.iterative_minimisation {
            self.iterative_minimiser.apply_predicate(predicate, context);
        }
    }

    /// Removes a predicate from the current working nogood which is from the current decision
    /// level.
    fn remove_predicate_from_current_checkpoint(
        &mut self,
        predicate: Predicate,
        predicate_id: PredicateId,
        mode: AnalysisMode,
    ) {
        // We first check whether the element is actually present in the heap
        if self.to_process_heap.is_key_present(predicate_id) {
            // If it is, then we update the unique variable helper structure
            mode.predicate_removed_from_nogood(predicate, &mut self.unique_variable_helper);

            // And we update the iterative minimiser if it is used
            if self.iterative_minimisation {
                self.iterative_minimiser.remove_predicate(predicate);
            }
        }

        // Next, we set its value to 0
        if predicate_id.index() < self.to_process_heap.len() {
            self.to_process_heap.set_value(predicate_id, 0);
        }
        // Then we delete the key
        self.to_process_heap.delete_key(predicate_id);
    }

    /// Removes a predicate from the current working nogood which is from the previous decision
    /// level.
    fn remove_predicate_previous_checkpoint(&mut self, removed_predicate: Predicate) {
        // We first try to find the position of the predicate
        if let Some(position) = self
            .processed_nogood_predicates
            .iter()
            .position(|predicate| *predicate == removed_predicate)
        {
            // If we can find the position, then we remove it from the processed nogood predicates
            let _ = self.processed_nogood_predicates.swap_remove(position);

            // If we are performing iterative minimisation, then we also remove it from the
            // iterative minimiser
            if self.iterative_minimisation {
                self.iterative_minimiser.remove_predicate(removed_predicate);
            }
        }
    }
}

/// Methods for interacting with the working nogood.
impl WorkingNogood {
    /// Returns the number of elements in the [`WorkingNogood`] from the current checkpoint.
    pub(crate) fn num_current_checkpoint(&self) -> usize {
        self.to_process_heap.num_nonremoved_elements()
    }

    /// Returns the number of elements in the [`WorkingNogood`] from a previous checkpoint.
    pub(crate) fn num_previous_checkpoint(&self) -> usize {
        self.processed_nogood_predicates.len()
    }

    /// Returns the number of unique variables in the [`WorkingNogood`] from the current checkpoint.
    pub(crate) fn num_unique_variables_current_checkpoint(&self) -> usize {
        self.unique_variable_helper.len()
    }

    /// Returns the [`PredicateId`] with the maximum value in the heap of the [`WorkingNogood`],
    /// together with that value.
    pub(crate) fn peek_max_current_checkpoint(&self) -> Option<(PredicateId, u32)> {
        self.to_process_heap
            .peek_max()
            .map(|(&predicate_id, &value)| (predicate_id, value))
    }

    /// Returns the predicates over `domain` in the [`WorkingNogood`], both from the current
    /// checkpoint and from previous checkpoints.
    pub(crate) fn predicates_over<'a>(
        &'a self,
        domain: DomainId,
        predicate_id_generator: &'a PredicateIdGenerator,
    ) -> impl Iterator<Item = Predicate> + 'a {
        self.to_process_heap
            .keys()
            .map(|predicate_id| predicate_id_generator.get_predicate(predicate_id))
            .chain(self.processed_nogood_predicates.iter().copied())
            .filter(move |predicate| predicate.get_domain() == domain)
    }

    /// Returns the unique variables in the [`WorkingNogood`] from the current checkpoint.
    pub(crate) fn unique_variables_current_checkpoint(&self) -> impl Iterator<Item = DomainId> {
        self.unique_variable_helper.keys().copied()
    }

    /// Returns the [`PredicateId`]s in the [`WorkingNogood`] from the current_checkpoint.
    pub(crate) fn predicate_ids_current_checkpoint(&self) -> impl Iterator<Item = PredicateId> {
        self.to_process_heap.keys()
    }

    /// Returns the learned nogood from the [`WorkingNogood`], clearing its internal data
    /// structures.
    pub(crate) fn drain_learned_nogood(
        &mut self,
        predicate_id_generator: &PredicateIdGenerator,
        mode: AnalysisMode,
        statistics: &mut CpipStatistics,
        context: &mut ConflictAnalysisContext,
    ) -> impl Iterator<Item = Predicate> {
        let num_removed = self.remove_final_predicates(predicate_id_generator, mode, context);

        pumpkin_assert_eq_simple!(self.num_current_checkpoint(), 0);

        statistics
            .average_number_of_predicates_describing_domain_cpip
            .add_term(num_removed);
        if num_removed == 1 {
            statistics.num_regular_nogood_learned += 1;
        } else {
            statistics.num_cpip_nogood_learned += 1;
        }

        // Next, we clear the internal structures so that it can be used again.
        self.to_process_heap.clear();
        if self.iterative_minimisation {
            self.iterative_minimiser.clear();
        }
        self.unique_variable_helper.clear();

        self.processed_nogood_predicates.drain(..)
    }

    /// Removes and returns the number of left-over predicates from the current checkpoint in the
    /// [`WorkingNogood`] after [`AnalysisMode::should_continue_resolving`] returned false.
    pub(crate) fn remove_final_predicates(
        &mut self,
        predicate_id_generator: &PredicateIdGenerator,
        mode: AnalysisMode,
        context: &mut ConflictAnalysisContext,
    ) -> usize {
        let num_removed = self.num_current_checkpoint();

        pumpkin_assert_simple!(
            matches!(mode, AnalysisMode::AllDecision) || self.num_current_checkpoint() > 0,
            "If the heap is empty when extracting the final nogood then we should be performing all decision learning"
        );
        pumpkin_assert_simple!(
            !matches!(mode, AnalysisMode::OneUIP) || self.num_current_checkpoint() == 1,
            "1UIP analysis should stop when a single predicate is left to be processed"
        );
        pumpkin_assert_simple!(
            !matches!(mode, AnalysisMode::AllDecision) || self.num_current_checkpoint() == 0,
            "All-decision analysis should stop when no predicates are left to be processed"
        );

        // When learning CPIP nogoods, the predicates over the remaining variable are not
        // guaranteed to be minimal; iterative minimisation does not replace predicates when the
        // new predicate would be the next to be resolved upon (see `AnalysisMode::can_replace`),
        // and this is not revisited when the analysis stops. Hence, we replace the predicates over
        // the remaining variable with their minimal form.
        //
        // Note that the remaining predicates from the current checkpoint are not popped one by one;
        // they are all replaced, and the internal structures are cleared by the caller.
        if self.iterative_minimisation && mode.uses_cpip() {
            pumpkin_assert_eq_simple!(
                self.num_unique_variables_current_checkpoint(),
                1,
                "CPIP-based analysis stops with predicates over a single variable"
            );
            let (predicate_id, _) = self
                .peek_max_current_checkpoint()
                .expect("CPIP-based analysis stops with predicates from the current checkpoint");
            let domain = predicate_id_generator
                .get_predicate(predicate_id)
                .get_domain();
            self.to_process_heap.clear();
            self.unique_variable_helper.clear();
            self.processed_nogood_predicates
                .retain(|predicate| predicate.get_domain() != domain);

            let mut num_current_checkpoint = 0;
            for predicate in self.iterative_minimiser.minimal_predicates(domain, context) {
                if context.get_checkpoint_for_predicate(predicate) == Some(context.get_checkpoint())
                {
                    num_current_checkpoint += 1;
                }
                // Note that `add_asserting_predicate` cannot be used since the iterative minimiser
                // is borrowed.
                self.processed_nogood_predicates.push(predicate);
            }
            pumpkin_assert_simple!(
                num_current_checkpoint > 0,
                "Expected the minimal form of {domain} to contain a predicate from the current checkpoint"
            );

            return num_current_checkpoint;
        }

        // We need to add all of the remaining predicates to the nogood; due to the way in
        // which the extended UIP is calculated, this could be multiple elements.
        let mut previous_predicate: Option<Predicate> = None;
        while self.num_current_checkpoint() > 0 {
            let (predicate, _) = self.pop_max_predicate(predicate_id_generator, mode);

            pumpkin_assert_eq_simple!(
                previous_predicate.unwrap_or(predicate).get_domain(),
                predicate.get_domain()
            );
            previous_predicate = Some(predicate);

            self.add_asserting_predicate(predicate);
        }

        num_removed
    }

    /// Returns a [`CurrentNogood`] based on the [`WorkingNogood`].
    pub(crate) fn get_current_nogood<'a>(
        &'a self,
        predicate_id_generator: &'a PredicateIdGenerator,
    ) -> CurrentNogood<'a> {
        CurrentNogood::new(
            &self.to_process_heap,
            &self.processed_nogood_predicates,
            predicate_id_generator,
        )
    }

    pub(crate) fn log_statistics(&self, statistic_logger: StatisticLogger) {
        if self.iterative_minimisation {
            self.iterative_minimisation_statistics
                .log(statistic_logger.clone());
            self.iterative_minimiser
                .log_statistics(statistic_logger.clone());
        }
    }

    /// Returns the next [`Predicate`] to resolve upon based on the trail, together with its trail
    /// position.
    ///
    /// The trail position is derived from the value of the predicate in the heap (see
    /// [`get_heap_value`]), so that it does not need to be looked up again.
    pub(crate) fn pop_max_predicate(
        &mut self,
        predicate_id_generator: &PredicateIdGenerator,
        mode: AnalysisMode,
    ) -> (Predicate, usize) {
        let (_, &heap_value) = self
            .to_process_heap
            .peek_max()
            .expect("there should be a predicate to resolve upon");
        let next_predicate_id = self.to_process_heap.pop_max().unwrap();
        let predicate = predicate_id_generator.get_predicate(next_predicate_id);
        // The heap value is twice the trail position, plus one if the predicate is not
        // explicitly on the trail.
        let trail_position = (heap_value / 2) as usize;

        mode.predicate_removed_from_nogood(predicate, &mut self.unique_variable_helper);

        if self.iterative_minimisation {
            self.iterative_minimiser.remove_predicate(predicate);
        }

        (predicate, trail_position)
    }

    /// Add the predicate to the current conflict nogood if we know it needs to be added.
    ///
    /// If a `root_explanation_context` is provided, then root-level assignments are explained as
    /// well in the proof log.
    pub(crate) fn add_predicate_to_conflict_nogood(
        &mut self,
        predicate: Predicate,
        mode: AnalysisMode,
        context: &mut ConflictAnalysisContext,
        predicate_id_generator: &mut PredicateIdGenerator,
    ) {
        // Adding a predicate can lead to it being replaced by a new predicate (e.g., `[x >= 5]` /\
        // `[x != 5]` is replaced by `[x >= 6]`), which then needs to be added; this can again lead
        // to a replacement (e.g., if `[x != 6]` is present), etc. To avoid a recursion depth
        // proportional to the number of replacements, the new predicate is stored in
        // `replacing_predicate` and added here.
        let mut predicate = predicate;
        loop {
            self.add_single_predicate_to_conflict_nogood(
                predicate,
                mode,
                context,
                predicate_id_generator,
            );

            let Some(replacing_predicate) = self.replacing_predicate.take() else {
                break;
            };
            predicate = replacing_predicate;
        }
    }

    /// Adds the predicate to the current conflict nogood if it needs to be added; if it is replaced
    /// by a new predicate, then this new predicate is stored in `replacing_predicate`.
    fn add_single_predicate_to_conflict_nogood(
        &mut self,
        predicate: Predicate,
        mode: AnalysisMode,
        context: &mut ConflictAnalysisContext,
        predicate_id_generator: &mut PredicateIdGenerator,
    ) {
        // We look up the checkpoint and the trail position of the predicate once, since both are
        // used below.
        let (checkpoint, trail_position) = context
            .get_state()
            .checkpoint_and_trail_position(predicate)
            .unwrap_or_else(|| {
                panic!(
                    "Expected predicate {predicate} to be assigned but bounds were ({}, {})",
                    context.lower_bound(&predicate.get_domain()),
                    context.upper_bound(&predicate.get_domain()),
                )
            });
        // Ignore root level predicates.
        if checkpoint == 0 {
            context.explain_root_assignment(predicate);

            if self.iterative_minimisation {
                self.iterative_minimiser
                    .apply_root_predicate(predicate, context);
            }
        }
        // 1UIP
        // If the variables are from the current decision level then we want to potentially add
        // them to the heap, otherwise we add it to the predicates from lower-decision levels
        //
        // All-decision Learning
        // If the variables are not decisions then we want to potentially add them to the heap,
        // otherwise we add it to the decision predicates which have been discovered previously
        else if mode.predicate_should_be_processed(predicate, checkpoint, context) {
            let predicate_id = predicate_id_generator.get_id(predicate);
            // The first time we encounter the predicate, we initialise its value in the
            // heap.
            //
            // Note that if the predicate is already in the heap, no action needs to be
            // taken. It can happen that a predicate is returned
            // multiple times as a reason for other predicates.

            // TODO: could improve the heap structure to be more user-friendly.

            // Here we manually adjust the size of the heap to accommodate new elements.
            while self.to_process_heap.len() <= predicate_id.index() {
                let next_id = PredicateId::create_from_index(self.to_process_heap.len());
                self.to_process_heap.grow(next_id, 0);
                self.to_process_heap.delete_key(next_id);
            }

            // Then we check whether the predicate was not already present in the heap, if
            // this is not the case then we insert it
            if !self.to_process_heap.is_key_present(predicate_id)
                && *self.to_process_heap.get_value(predicate_id) == 0
            {
                context.predicate_appeared_in_conflict(predicate);

                self.add_predicate_current_checkpoint(
                    predicate,
                    trail_position,
                    context,
                    predicate_id_generator,
                    mode,
                );
            }
        } else {
            self.add_predicate_previous_checkpoint(
                predicate,
                context,
                predicate_id_generator,
                mode,
            );
        }
    }
}

/// Methods which reason about the semantic redundancy during conflict analysis.
impl WorkingNogood {
    /// Returns true if the provided [`Predicate`] was redundant and false otherwise.
    ///
    /// Note that this method also adjusts internal data structures
    fn is_redundant(
        &mut self,
        predicate: Predicate,
        context: &mut ConflictAnalysisContext<'_>,
        predicate_id: PredicateId,
        predicate_id_generator: &mut PredicateIdGenerator,
        mode: AnalysisMode,
    ) -> bool {
        if !self.iterative_minimisation {
            return false;
        }

        // We ask the iterative minimiser the status of the predicate.
        let process_predicate = self
            .iterative_minimiser
            .process_predicate(predicate, context);

        // Based on the status, we proceed accordingly.
        match process_predicate {
            ProcessingResult::Redundant => {
                // The provided predicate is redundant.
                self.remove_predicate_from_current_checkpoint(predicate, predicate_id, mode);

                self.iterative_minimisation_statistics.num_removed += 1;

                // We know that the element is redundant, so we can indicate that it does not need
                // to be processed.
                true
            }
            ProcessingResult::ReplacedPresent { removed } => {
                // First, we remove the predicates.
                self.remove_redundant_predicates(removed, predicate_id_generator, mode);

                // We also know that the provided predicate is not redundant so we can add it to
                // the nogood.
                false
            }
            ProcessingResult::PossiblyReplacedWithNew {
                potentially_removed: previous,
                new_predicate,
                removed,
            } => {
                // Adding the new predicate would lead it to be replaced with another predicate
                // (e.g. we are adding [x >= 5] and run into the situation that [x >= 5] /\ [x != 5]
                // -> [x >= 6] occurs; in this case, the removed predicate would be [x != 5] and the
                // new_predicate would be [x >= 6]).
                //
                // It is important to not enter a loop here due to implied predicates. In the
                // previous example, if the next predicate to be resolved upon is [x >= 6], then a
                // loop could be entered in which [x >= 5] /\ [x != 5] are merged into [x >= 6],
                // after which the reason for [x >= 6] is [x >= 5] /\ [x != 5] -> [x >= 6], which
                // are then merged back, etc.
                //
                // To resolve this issue, we only replace the provided predicate when the new
                // predicate would not be the next one to be resolved upon.
                self.iterative_minimisation_statistics.num_removed += 1;

                // First, we remove the predicates that are removed either way.
                self.remove_redundant_predicates(removed, predicate_id_generator, mode);

                // We split into two cases:
                // 1. The new predicate would be processed further (e.g., it is of the current
                //    decision level when using 1UIP).
                // 2. The new predicate would not be processed further (e.g., it is of a previous
                //    decision level when using 1UIP).
                let new_predicate_checkpoint =
                    context.get_checkpoint_for_predicate(new_predicate).unwrap();
                if mode.predicate_should_be_processed(
                    new_predicate,
                    new_predicate_checkpoint,
                    context,
                ) {
                    // Next, we check whether we can replace the elements with `new_predicate`.
                    if self.was_replaced(
                        context,
                        previous,
                        new_predicate,
                        predicate_id_generator,
                        mode,
                    ) {
                        self.remove_predicate_from_current_checkpoint(
                            predicate,
                            predicate_id,
                            mode,
                        );

                        // We can replace the elements with `new_predicate`, so we indicate that we
                        // do not need to add `predicate`.
                        true
                    } else {
                        // And we indicate that we need to add `predicate` to the nogood.
                        false
                    }
                } else {
                    // If `new_predicate` is not processed further, then we can always replace the
                    // elements, so we do this directly.
                    self.replace_previous_level(
                        context,
                        previous,
                        new_predicate,
                        predicate_id_generator,
                        mode,
                    );

                    self.remove_predicate_from_current_checkpoint(predicate, predicate_id, mode);

                    // And we indicate that we do not need to add `predicate` to the nogood.
                    true
                }
            }
            ProcessingResult::NotRedundant => false,
        }
    }

    /// Removes the provided predicates from the predicates to be resolved upon, or the ones
    /// already in the nogood.
    fn remove_redundant_predicates(
        &mut self,
        removed: Vec<Predicate>,
        predicate_id_generator: &mut PredicateIdGenerator,
        mode: AnalysisMode,
    ) {
        // The provided predicate has replaced a multitude of other predicates -> we need
        // to remove all of these predicates.
        //
        // Hence, we go over all of the removed predicates.
        for removed_predicate in removed {
            self.iterative_minimisation_statistics.num_removed += 1;

            self.remove_predicate(removed_predicate, predicate_id_generator, mode);
        }
    }

    /// Removes the provided predicate from the predicates to be resolved upon, or the ones
    /// already in the nogood.
    fn remove_predicate(
        &mut self,
        predicate: Predicate,
        predicate_id_generator: &mut PredicateIdGenerator,
        mode: AnalysisMode,
    ) {
        let predicate_id = predicate_id_generator.get_id(predicate);
        // We differentiate between two cases:
        // 1. The predicate is still to be processed (e.g., from the current decision level when
        //    using 1UIP), and we need to remove it from the heap.
        // 2. The predicate is not processed further (e.g., from a previous decision level when
        //    using 1UIP), and we remove it from the processed predicates.
        if self.to_process_heap.is_key_present(predicate_id) {
            self.remove_predicate_from_current_checkpoint(predicate, predicate_id, mode);
        } else {
            self.remove_predicate_previous_checkpoint(predicate);
        }
    }

    /// Returns true if `element` could be replaced by `new_predicate` and false otherwise.
    ///
    /// A replacement is not possible if `new_predicate` would be the next element to be resolved
    /// upon when added.
    fn was_replaced(
        &mut self,
        context: &ConflictAnalysisContext<'_>,
        element: Predicate,
        new_predicate: Predicate,
        predicate_id_generator: &mut PredicateIdGenerator,
        mode: AnalysisMode,
    ) -> bool {
        if mode.can_replace(
            element,
            new_predicate,
            context,
            predicate_id_generator,
            self,
        ) {
            // We can safely replace `element` with `new_predicate`.
            //
            // First, we remove `element`.
            self.remove_predicate(element, predicate_id_generator, mode);

            // Then we indicate that `new_predicate` should be added to the current nogood; this
            // is done by `add_predicate_to_conflict_nogood` to avoid recursion.
            pumpkin_assert_simple!(self.replacing_predicate.is_none());
            self.replacing_predicate = Some(new_predicate);

            // And we return that `element` was removed.
            return true;
        }

        // `new_predicate` would be the element to be removed, so we cannot replace `element`.
        false
    }

    /// Replaces `element` with `new_predicate`, where we know that `new_predicate` and `element`
    /// are from the previous checkpoint.
    fn replace_previous_level(
        &mut self,
        context: &ConflictAnalysisContext<'_>,
        element: Predicate,
        new_predicate: Predicate,
        predicate_id_generator: &mut PredicateIdGenerator,
        mode: AnalysisMode,
    ) {
        pumpkin_assert_simple!(
            !mode.predicate_should_be_processed(
                new_predicate,
                context.get_checkpoint_for_predicate(new_predicate).unwrap(),
                context
            ),
            "Expected {new_predicate} to not be processed further"
        );

        // We remove `element`.
        self.remove_predicate(element, predicate_id_generator, mode);

        // Next, we indicate that `new_predicate` should be added to the nogood; this is done by
        // `add_predicate_to_conflict_nogood` to avoid recursion.
        pumpkin_assert_simple!(self.replacing_predicate.is_none());
        self.replacing_predicate = Some(new_predicate);
    }
}

/// Returns the value assigned to the provided [`Predicate`] in the heap.
///
/// The idea is that implied predicates (i.e., predicates which are not explicitly on the trail)
/// should be resolved upon before the predicates which are explicitly on the trail.
///
/// The `trail_position` should be the trail position of the provided [`Predicate`] (see
/// [`State::trail_position`]); it is passed in to avoid looking it up again.
pub(crate) fn get_heap_value(
    predicate: Predicate,
    trail_position: usize,
    context: &ConflictAnalysisContext<'_>,
) -> u32 {
    pumpkin_assert_moderate!(context.get_state().trail_position(predicate) == Some(trail_position));

    if context
        .get_state()
        .is_on_trail_at(predicate, trail_position)
    {
        trail_position as u32 * 2
    } else {
        trail_position as u32 * 2 + 1
    }
}

#[cfg(test)]
mod tests {
    use pumpkin_core::Solver;
    use pumpkin_core::branching::Brancher;
    use pumpkin_core::branching::BrancherEvent;
    use pumpkin_core::branching::SelectionContext;
    use pumpkin_core::containers::HashSet;
    use pumpkin_core::predicate;

    use super::*;

    #[derive(Debug)]
    struct DummyBrancher;

    impl Brancher for DummyBrancher {
        fn next_decision(&mut self, _: &mut SelectionContext) -> Option<Predicate> {
            unreachable!()
        }

        fn subscribe_to_events(&self) -> Vec<BrancherEvent> {
            unreachable!()
        }
    }

    /// `[x >= 7]` (previous level) and `[x != 7]` (current level) should be merged into `[x >= 8]`,
    /// even though `[x >= 8]` would be the next predicate to resolve upon, since CPIP analysis
    /// stops after the merge.
    #[test]
    fn merges_when_analysis_stops_after_replacement() {
        for mode in [AnalysisMode::CPIP, AnalysisMode::BoundsCPIP] {
            let mut solver = Solver::default();
            let x = solver.new_bounded_integer(0, 10);
            let _ = solver.propagate_to_fixpoint();
            let mut brancher = DummyBrancher;
            #[allow(deprecated, reason = "test")]
            let mut context = solver.conflict_analysis_context(&mut brancher);

            context.new_checkpoint();
            let _ = context.post(predicate!(x >= 7)).unwrap();
            context.new_checkpoint();
            let _ = context.post(predicate!(x != 9)).unwrap();
            let _ = context.post(predicate!(x != 7)).unwrap();

            let mut working_nogood = WorkingNogood::new(true);
            let mut predicate_id_generator = PredicateIdGenerator::default();
            for predicate in [predicate!(x != 9), predicate!(x != 7), predicate!(x >= 7)] {
                working_nogood.add_predicate_to_conflict_nogood(
                    predicate,
                    mode,
                    &mut context,
                    &mut predicate_id_generator,
                );
            }

            let learned_nogood = working_nogood
                .drain_learned_nogood(
                    &predicate_id_generator,
                    mode,
                    &mut Default::default(),
                    &mut context,
                )
                .collect::<HashSet<_>>();
            assert_eq!(
                learned_nogood,
                HashSet::from_iter([predicate!(x >= 8), predicate!(x != 9)]),
                "{mode:?}"
            );
        }
    }

    /// With `[x >= 4]` (previous level) and `[x <= 8] /\ [x != 5] /\ [x != 4]` (current level),
    /// the minimal form of the current-level predicates is `[x >= 6] /\ [x <= 8]`, which cannot
    /// propagate a bound; so, bounds CPIP analysis should continue resolving.
    #[test]
    fn bounds_cpip_continues_when_minimal_form_cannot_propagate_bound() {
        for iterative_minimisation in [true, false] {
            let mut solver = Solver::default();
            let x = solver.new_bounded_integer(0, 10);
            let _ = solver.propagate_to_fixpoint();
            let mut brancher = DummyBrancher;
            #[allow(deprecated, reason = "test")]
            let mut context = solver.conflict_analysis_context(&mut brancher);

            context.new_checkpoint();
            let _ = context.post(predicate!(x >= 4)).unwrap();
            context.new_checkpoint();
            let _ = context.post(predicate!(x <= 8)).unwrap();
            let _ = context.post(predicate!(x != 5)).unwrap();
            let _ = context.post(predicate!(x != 4)).unwrap();

            let mut working_nogood = WorkingNogood::new(iterative_minimisation);
            let mut predicate_id_generator = PredicateIdGenerator::default();
            for predicate in [
                predicate!(x >= 4),
                predicate!(x <= 8),
                predicate!(x != 5),
                predicate!(x != 4),
            ] {
                working_nogood.add_predicate_to_conflict_nogood(
                    predicate,
                    AnalysisMode::BoundsCPIP,
                    &mut context,
                    &mut predicate_id_generator,
                );
            }

            assert!(
                AnalysisMode::BoundsCPIP.should_continue_resolving(
                    &predicate_id_generator,
                    &working_nogood,
                    &context
                ),
                "iterative minimisation: {iterative_minimisation}"
            );
        }
    }

    /// Merging a bound with a sequence of consecutive holes (`[x >= 1] /\ [x != 1]` becomes
    /// `[x >= 2]`, which is merged with `[x != 2]`, and so on) should not use stack space
    /// proportional to the number of holes.
    ///
    /// The test runs on a thread with the default main-thread stack size of 8 MB.
    #[test]
    fn merging_a_bound_with_many_consecutive_holes_does_not_overflow_the_stack() {
        const NUM_HOLES: i32 = 50_000;

        let handle = std::thread::Builder::new()
            .stack_size(8 * 1024 * 1024)
            .spawn(|| {
                let mut solver = Solver::default();
                let x = solver.new_bounded_integer(0, NUM_HOLES + 10);
                let _ = solver.propagate_to_fixpoint();
                let mut brancher = DummyBrancher;
                #[allow(deprecated, reason = "test")]
                let mut context = solver.conflict_analysis_context(&mut brancher);

                context.new_checkpoint();
                for value in 1..=NUM_HOLES {
                    let _ = context.post(predicate!(x != value)).unwrap();
                }
                context.new_checkpoint();
                let _ = context.post(predicate!(x >= 1)).unwrap();

                let mode = AnalysisMode::CPIP;
                let mut working_nogood = WorkingNogood::new(true);
                let mut predicate_id_generator = PredicateIdGenerator::default();
                for value in 1..=NUM_HOLES {
                    working_nogood.add_predicate_to_conflict_nogood(
                        predicate!(x != value),
                        mode,
                        &mut context,
                        &mut predicate_id_generator,
                    );
                }
                working_nogood.add_predicate_to_conflict_nogood(
                    predicate!(x >= 1),
                    mode,
                    &mut context,
                    &mut predicate_id_generator,
                );

                let learned_nogood = working_nogood
                    .drain_learned_nogood(
                        &predicate_id_generator,
                        mode,
                        &mut Default::default(),
                        &mut context,
                    )
                    .collect::<HashSet<_>>();
                (learned_nogood, predicate!(x >= NUM_HOLES + 1))
            })
            .expect("the thread can be created");

        let (learned_nogood, expected) = handle.join().expect("the analysis does not panic");
        assert_eq!(learned_nogood, HashSet::from_iter([expected]));
    }
}
