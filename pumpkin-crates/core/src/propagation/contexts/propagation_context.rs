use enumset::EnumSet;

use crate::basic_types::PredicateId;
use crate::engine::Assignments;
use crate::engine::EmptyDomain;
use crate::engine::EmptyDomainConflict;
use crate::engine::TrailedValues;
use crate::engine::notifications::NotificationEngine;
use crate::engine::notifications::Watchers;
use crate::engine::predicates::predicate::Predicate;
use crate::engine::reason::Reason;
use crate::engine::reason::ReasonStore;
use crate::engine::reason::StoredReason;
use crate::engine::variables::Literal;
use crate::propagation::DomainEvent;
use crate::propagation::DomainEvents;
use crate::propagation::Domains;
use crate::propagation::EventDispatcher;
use crate::propagation::HasAssignments;
use crate::propagation::LocalId;
#[cfg(doc)]
use crate::propagation::Propagator;
#[cfg(doc)]
use crate::propagation::PropagatorConstructorContext;
use crate::propagation::PropagatorId;
use crate::propagation::PropagatorVarId;
#[cfg(doc)]
use crate::propagation::ReadDomains;
use crate::pumpkin_assert_simple;
use crate::variables::DomainId;
use crate::variables::IntegerVariable;
use crate::variables::RangeOfUnderlyingDomain;

/// Provided to the propagator when it is notified of a domain event.
///
/// Domains can be read through the implementation of [`ReadDomains`].
///
/// The difference with [`PropagationContext`] is that it is not possible to perform a propagation
/// in the notify callback.
#[derive(Debug)]
pub struct NotificationContext<'a> {
    pub(crate) trailed_values: &'a mut TrailedValues,
    pub(crate) assignments: &'a Assignments,
}

impl<'a> NotificationContext<'a> {
    pub(crate) fn new(trailed_values: &'a mut TrailedValues, assignments: &'a Assignments) -> Self {
        Self {
            trailed_values,
            assignments,
        }
    }

    /// Get the current domains.
    pub fn domains(&mut self) -> Domains<'_> {
        Domains::new(self.assignments, self.trailed_values)
    }

    pub fn reborrow(&mut self) -> NotificationContext<'_> {
        NotificationContext {
            trailed_values: self.trailed_values,
            assignments: self.assignments,
        }
    }
}

impl<'a> HasAssignments for NotificationContext<'a> {
    fn assignments(&self) -> &Assignments {
        self.assignments
    }

    fn trailed_values(&self) -> &TrailedValues {
        self.trailed_values
    }

    fn trailed_values_mut(&mut self) -> &mut TrailedValues {
        self.trailed_values
    }
}

/// Provides information about the state of the solver to a propagator.
///
/// Domains can be read through the implementation of [`ReadDomains`], and changes to the state can
/// be made via [`Self::post`].
#[derive(Debug)]
pub struct PropagationContext<'a> {
    pub(crate) trailed_values: &'a mut TrailedValues,
    pub(crate) assignments: &'a mut Assignments,
    pub(crate) reason_store: &'a mut ReasonStore,
    pub(crate) propagator_id: PropagatorId,
    pub(crate) notification_engine: &'a mut NotificationEngine,
    reification_literal: Option<Literal>,
}

impl<'a> HasAssignments for PropagationContext<'a> {
    fn assignments(&self) -> &Assignments {
        self.assignments
    }

    fn trailed_values(&self) -> &TrailedValues {
        self.trailed_values
    }

    fn trailed_values_mut(&mut self) -> &mut TrailedValues {
        self.trailed_values
    }
}

impl<'a> PropagationContext<'a> {
    pub(crate) fn new(
        trailed_values: &'a mut TrailedValues,
        assignments: &'a mut Assignments,
        reason_store: &'a mut ReasonStore,
        notification_engine: &'a mut NotificationEngine,
        propagator_id: PropagatorId,
    ) -> Self {
        PropagationContext {
            trailed_values,
            assignments,
            reason_store,
            propagator_id,
            notification_engine,
            reification_literal: None,
        }
    }

    /// Register the propagator to be enqueued when the provided [`Predicate`] becomes true.
    ///
    /// Returns the [`PredicateId`] assigned to the provided predicate, which will be provided
    /// to [`Propagator::notify_predicate_id_satisfied`].
    pub fn register_predicate(&mut self, predicate: Predicate) -> PredicateId {
        self.notification_engine.watch_predicate(
            predicate,
            self.propagator_id,
            self.trailed_values,
            self.assignments,
        )
    }

    /// Stop being enqueued for the given predicate.
    pub fn unregister_predicate(&mut self, predicate_id: PredicateId) {
        self.notification_engine
            .unwatch_predicate(predicate_id, self.propagator_id);
    }

    /// Subscribes the propagator to the given [`DomainEvents`].
    pub fn register_domain_event(
        &mut self,
        var: impl IntegerVariable,
        domain_events: DomainEvents,
        local_id: LocalId,
    ) {
        var.register(
            &mut NotificationEngineWatchers {
                notificaton_engine: self.notification_engine,
                propagator_id: self.propagator_id,
            },
            domain_events.events(),
            local_id,
        );
    }

    /// Stop being enqueued for events on the given integer variable.
    pub fn unregister_domain_event(&mut self, var: impl IntegerVariable, local_id: LocalId) {
        let propagator_var = PropagatorVarId {
            propagator: self.propagator_id,
            variable: local_id,
        };

        let mut watchers = Watchers::new(propagator_var, self.notification_engine);
        var.unwatch_all(&mut watchers);
    }

    /// Get the [`Predicate`] for a given [`PredicateId`].
    pub fn get_predicate(&mut self, predicate_id: PredicateId) -> Predicate {
        self.notification_engine.get_predicate(predicate_id)
    }

    /// Get a [`PredicateId`] for the given [`Predicate`].
    ///
    /// If no ID exists, one will be created.
    pub fn get_id(&mut self, predicate: Predicate) -> PredicateId {
        self.notification_engine.get_id(predicate)
    }

    /// Apply a reification literal to all the explanations that are passed to the context.
    pub(crate) fn with_reification(&mut self, reification_literal: Literal) {
        pumpkin_assert_simple!(
            self.reification_literal.is_none(),
            "cannot reify an already reified propagation context"
        );

        self.reification_literal = Some(reification_literal);
    }

    /// Get the current domain information.
    pub fn domains(&mut self) -> Domains<'_> {
        Domains::new(self.assignments, self.trailed_values)
    }

    pub(crate) fn get_checkpoint(&self) -> usize {
        self.assignments.get_checkpoint()
    }

    /// Returns the position of the last entry on the trail.
    ///
    /// If the trail is empty, then this will return 0.
    pub fn trail_position(&self) -> usize {
        self.assignments.num_trail_entries().saturating_sub(1)
    }

    /// Returns whether the [`Predicate`] corresponding to the provided [`PredicateId`] is
    /// satisfied.
    pub(crate) fn is_predicate_id_falsified(&mut self, predicate_id: PredicateId) -> bool {
        self.notification_engine
            .is_predicate_id_falsified(predicate_id, self.assignments)
    }

    /// Returns whether the [`Predicate`] corresponding to the provided [`PredicateId`] is
    /// satisfied.
    pub(crate) fn is_predicate_id_satisfied(&mut self, predicate_id: PredicateId) -> bool {
        self.notification_engine
            .is_predicate_id_satisfied(predicate_id, self.assignments)
    }

    pub(crate) fn evaluate_predicate_id(&mut self, predicate_id: PredicateId) -> Option<bool> {
        self.notification_engine
            .evaluate_predicate_id(predicate_id, self.assignments)
    }

    /// Returns the number of [`PredicateId`]s.
    pub(crate) fn num_predicate_ids(&self) -> usize {
        self.notification_engine.num_predicate_ids()
    }

    pub fn reborrow(&mut self) -> PropagationContext<'_> {
        PropagationContext {
            trailed_values: self.trailed_values,
            assignments: self.assignments,
            reason_store: self.reason_store,
            propagator_id: self.propagator_id,
            notification_engine: self.notification_engine,
            reification_literal: self.reification_literal,
        }
    }
}

impl PropagationContext<'_> {
    /// Assign the truth-value of the given [`Predicate`] to `true` in the current partial
    /// assignment.
    ///
    /// If the truth-value is already `true`, then this is a no-op. Alternatively, if the
    /// truth-value is `false`, then a conflict is triggered and the [`EmptyDomain`] error is
    /// returned. At that point, no-more propagation should happen.
    pub fn post(
        &mut self,
        predicate: Predicate,
        reason: impl Into<Reason>,
    ) -> Result<(), EmptyDomainConflict> {
        let slot = self.reason_store.new_slot();

        let modification_result = self.assignments.post_predicate(
            predicate,
            Some(slot.reason_ref()),
            self.notification_engine,
        );

        match modification_result {
            Ok(false) => Ok(()),
            Ok(true) => {
                let _ = slot.populate(
                    self.propagator_id,
                    build_reason(reason, self.reification_literal),
                );
                Ok(())
            }
            Err(EmptyDomain) => {
                let _ = slot.populate(
                    self.propagator_id,
                    build_reason(reason, self.reification_literal),
                );
                let (trigger_predicate, trigger_reason) =
                    self.assignments.remove_last_trail_element();

                Err(EmptyDomainConflict {
                    trigger_predicate,
                    trigger_reason: Some(trigger_reason),
                })
            }
        }
    }

    /// Returns whether any of the values `start..=end` (both inclusive) is in the domain of `var`.
    ///
    /// This can be used to avoid creating a reason for [`PropagationContext::remove_range`] when
    /// all of the values have already been removed.
    pub fn contains_any_in_range<Var: IntegerVariable>(
        &self,
        var: &Var,
        start: i32,
        end: i32,
    ) -> bool {
        match var.range_of_underlying_domain(start, end) {
            RangeOfUnderlyingDomain::Domain {
                domain_id,
                range_start,
                range_end,
            } => self
                .assignments
                .contains_any_in_range(domain_id, range_start, range_end),
            RangeOfUnderlyingDomain::Constant(_) => true,
            RangeOfUnderlyingDomain::Empty => false,
        }
    }

    /// Removes the values `start..=end` (both inclusive) from the domain of `var`, i.e., it sets
    /// the predicates `[var != v]` for all `start <= v <= end` to true, with the provided reason.
    ///
    /// This is equivalent to calling [`PropagationContext::post`] with `[var != v]` for every
    /// value `v` in the range (with the same reason), but it is cheaper: the removed values are
    /// stored as a range, rather than one value at a time.
    ///
    /// # Notes
    /// - The reason should be valid for *every* removed value.
    /// - Any values which are already outside of the domain are ignored.
    /// - For views, the holes are translated and every maximal run of consecutive values of the
    ///   underlying domain are removed.
    /// - The trigger of the conflict is removal of the last value in the domain.
    ///
    /// # Examples
    /// Removing a range which contains an existing hole; the range is split into the runs of
    /// values which are still in the domain:
    /// ```text
    /// x in {0, 1, 2, 3, 7, 8, 9, 10}           (i.e., [0, 10] with the hole [4, 6])
    /// remove_range(&x, 2, 8, reason)
    /// x in {0, 1, 9, 10}                       (trail entries: [2, 3] and [7, 8])
    /// ```
    ///
    /// Removing a range which partially lies outside of the bounds; this moves the lower-bound:
    /// ```text
    /// x in [0, 10]
    /// remove_range(&x, -5, 3, reason)
    /// x in [4, 10]                             (trail entry: [0, 3])
    /// ```
    ///
    /// Removing a range of an affine view; the values of the view `y = 2x + 1` in `[4, 9]` (i.e.,
    /// 5, 7, and 9) correspond to the values `[2, 4]` of `x`:
    /// ```text
    /// x in [0, 10], y = 2x + 1
    /// remove_range(&y, 4, 9, reason)
    /// x in {0, 1, 5, 6, 7, 8, 9, 10}           (trail entry: [2, 4] of x)
    /// ```
    ///
    /// Removing a range which contains all values in the domain:
    /// ```text
    /// x in [3, 5]
    /// remove_range(&x, 0, 10, reason)          (returns an `EmptyDomainConflict` triggered by
    ///                                           [x != 5]; the values [3, 4] are removed with the
    ///                                           provided reason)
    /// ```
    pub fn remove_range<Var: IntegerVariable>(
        &mut self,
        var: &Var,
        start: i32,
        end: i32,
        reason: impl Into<Reason>,
    ) -> Result<(), EmptyDomainConflict> {
        // We reserve a slot for the reason up front, since the trail entries need to refer to it;
        // the reason itself is only stored if a value was actually removed (see below).
        let slot = self.reason_store.new_slot();

        let modification_result = match var.range_of_underlying_domain(start, end) {
            // The values of the underlying domain are removed as runs of consecutive values,
            // skipping the values which are not in the domain.
            RangeOfUnderlyingDomain::Domain {
                domain_id,
                range_start,
                range_end,
            } => self.assignments.remove_range_from_domain(
                domain_id,
                range_start,
                range_end,
                Some(slot.reason_ref()),
                self.notification_engine,
            ),
            // Removing the value of a constant results in an empty domain (since the disequality
            // predicate is trivially false).
            RangeOfUnderlyingDomain::Constant(value) => self.assignments.post_predicate(
                var.disequality_predicate(value),
                Some(slot.reason_ref()),
                self.notification_engine,
            ),
            RangeOfUnderlyingDomain::Empty => Ok(false),
        };

        match modification_result {
            // None of the values were in the domain, so no trail entry refers to the slot and the
            // reason does not need to be stored.
            Ok(false) => Ok(()),
            // At least one value was removed; the trail entries refer to the slot, so we store
            // the reason.
            Ok(true) => {
                let _ = slot.populate(
                    self.propagator_id,
                    build_reason(reason, self.reification_literal),
                );
                Ok(())
            }
            // The domain became empty. The values removed before the last one stay on the trail
            // (they are valid propagations with the provided reason), while the removal of the
            // last value is undone and reported as the trigger of the conflict, as is done in
            // `PropagationContext::post`.
            Err(EmptyDomain) => {
                let _ = slot.populate(
                    self.propagator_id,
                    build_reason(reason, self.reification_literal),
                );
                let (trigger_predicate, trigger_reason) =
                    self.assignments.remove_last_trail_element();

                Err(EmptyDomainConflict {
                    trigger_predicate,
                    trigger_reason: Some(trigger_reason),
                })
            }
        }
    }
}

pub(crate) fn build_reason(
    reason: impl Into<Reason>,
    reification_literal: Option<Literal>,
) -> StoredReason {
    match reason.into() {
        Reason::Eager(mut conjunction, inference_code) => {
            conjunction.extend(
                reification_literal
                    .iter()
                    .map(|lit| lit.get_true_predicate()),
            );
            StoredReason::Eager(conjunction, inference_code)
        }
        Reason::DynamicLazy(code) => StoredReason::DynamicLazy(code),
    }
}

/// Wrapper around the [`NotificationEngine`] that is tied to a specific propagator.
///
/// Implements [`EventDispatcher`] to handle registration of domain events.
struct NotificationEngineWatchers<'a> {
    propagator_id: PropagatorId,
    notificaton_engine: &'a mut NotificationEngine,
}

impl EventDispatcher for NotificationEngineWatchers<'_> {
    fn register(&mut self, domain_id: DomainId, events: EnumSet<DomainEvent>, local_id: LocalId) {
        self.notificaton_engine.register(
            domain_id,
            events,
            PropagatorVarId {
                propagator: self.propagator_id,
                variable: local_id,
            },
        );
    }
}
