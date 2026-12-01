use bit_set::BitSet;

use super::PredicateIdAssignments;
use crate::basic_types::PredicateId;
use crate::basic_types::PredicateIdGenerator;
use crate::containers::KeyedVec;
use crate::containers::StorageKey;
use crate::engine::Assignments;
use crate::engine::TrailedValues;
use crate::engine::notifications::DomainEvent;
use crate::engine::notifications::predicate_notification::predicate_tracker::PredicateTracker;
use crate::predicates::Predicate;
use crate::predicates::PredicateType;
use crate::pumpkin_assert_simple;
use crate::variables::DomainId;

/// An orchestrating struct which serves as the main contact point for the solver with
/// [`PredicateNotifier`].
///
/// Contains method for creating [`PredicateId`]s for [`Predicate`]s, retrieving the list of
/// updated [`Predicate`]s, and allowing propagators to indicate that the polarity of a
/// [`Predicate`] should be tracked (i.e. adding a [`Predicate`] to the scope of
/// [`PredicateNotifier`]).
///
/// It also contains the [`PredicateIdAssignments`] which serves as a (lazy) structure for
/// retrieving the polarity of [`Predicate`]s (represented by [`PredicateId`]s).
#[derive(Default, Debug, Clone)]
pub(crate) struct PredicateNotifier {
    /// Maps a [`Predicate`] to a [`PredicateId`]
    pub(crate) predicate_to_id: PredicateIdGenerator,
    /// Tracks the current status for [`PredicateId`]s.
    pub(crate) predicate_id_assignments: PredicateIdAssignments,
    /// Contains the [`PredicateTracker`] for each [`DomainId`]
    domain_id_to_predicate_tracker: KeyedVec<DomainId, PredicateTracker>,
    /// The [`PredicateId`]s (by index) which have been added to the scope of their
    /// [`PredicateTracker`].
    ///
    /// Predicates are re-tracked frequently (e.g., when a watch list of the nogood propagator
    /// becomes non-empty again), and determining whether a [`Predicate`] is tracked by the
    /// [`PredicateTracker`] itself requires traversing its values.
    ///
    /// It is also used by the [`PredicateTracker`] to determine which predicates to update when a
    /// disequality [`Predicate`] has been posted.
    is_tracked: BitSet,
    /// The tracked interval predicates (see [`Predicate`]) for each [`DomainId`].
    ///
    /// The [`PredicateTracker`]s track predicates over single values, so interval predicates are
    /// tracked separately: after every update of a domain, the tracked interval predicates over it
    /// are evaluated (see [`PredicateNotifier::update_interval_predicates`]).
    interval_predicates: KeyedVec<DomainId, Vec<IntervalPredicateWatcher>>,
    /// The round of notifications (see [`PredicateNotifier::start_notification_round`]) in which
    /// the interval predicates over each [`DomainId`] were last updated; a domain can have
    /// multiple events in one round, but its interval predicates only need to be updated once.
    interval_predicates_updated_in_round: KeyedVec<DomainId, u64>,
    /// The current round of notifications.
    notification_round: u64,
}

/// A tracked interval predicate, together with a value which is used to determine cheaply that it
/// cannot have become true.
#[derive(Debug, Clone, Copy)]
struct IntervalPredicateWatcher {
    predicate_id: PredicateId,
    /// For `[x not in [a, b]]`, a value in `[a, b]` which was in the domain of `x` when it was
    /// last checked; as long as it is in the domain, the predicate is not true. Since values are
    /// only added back to the domain when backtracking, the value does not need to be restored.
    ///
    /// For `[x in [a, b]]`, this is [`None`] and the predicate is always evaluated.
    value_in_domain: Option<i32>,
}

impl PredicateNotifier {
    pub(crate) fn debug_empty_clone(&self) -> Self {
        let predicate_id_assignments = self.predicate_id_assignments.debug_empty_clone();
        Self {
            predicate_to_id: self.predicate_to_id.clone(),
            predicate_id_assignments,
            ..Default::default()
        }
    }

    pub(crate) fn debug_create_from_assignments(&mut self, assignments: &Assignments) {
        self.predicate_id_assignments
            .debug_create_from_assignments(assignments, &self.predicate_to_id);
    }

    /// Returns the satisfied predicates; note that this structure will be cleared once it is
    /// dropped.
    pub(crate) fn drain_satisfied_predicates(&mut self) -> impl Iterator<Item = PredicateId> + '_ {
        self.predicate_id_assignments.drain_satisfied_predicates()
    }

    /// Returns the [`Predicate`] corresponding to a [`PredicateId`].
    ///
    /// This method will panic if there is no [`Predicate`] for the provided [`PredicateId`].
    pub(crate) fn get_predicate(&self, predicate_id: PredicateId) -> Predicate {
        self.predicate_to_id.get_predicate(predicate_id)
    }

    /// Method which is called when an update to a [`DomainId`] has taken place
    ///
    /// This method will pass it along to the correct [`PredicateNotifier::on_update`]
    /// corresponding to the [`DomainId`] for which the update took place.
    pub(crate) fn on_update(
        &mut self,
        trailed_values: &mut TrailedValues,
        assignments: &Assignments,
        event: DomainEvent,
        domain: DomainId,
    ) {
        self.update_interval_predicates(assignments, domain);

        if self.domain_id_to_predicate_tracker.len() <= domain.index() {
            // If no predicate has been registered for this domain id then we do nothing
            return;
        }

        let predicate_type: PredicateType = event.into();

        let predicate_tracker = &mut self.domain_id_to_predicate_tracker[domain];
        if predicate_type.is_disequality() {
            if predicate_tracker.can_be_updated_by_disequality()
                && !predicate_tracker.is_fixed(trailed_values)
            {
                for removed_value in assignments.get_holes_at_current_checkpoint(domain) {
                    let predicate =
                        predicate_type.into_predicate(domain, assignments, Some(removed_value));

                    predicate_tracker.on_update(
                        predicate,
                        trailed_values,
                        &self.predicate_to_id,
                        &self.is_tracked,
                        &mut self.predicate_id_assignments,
                    );
                }
            }
        } else {
            // Otherwise we update the structures
            predicate_tracker.on_update(
                predicate_type.into_predicate(domain, assignments, None),
                trailed_values,
                &self.predicate_to_id,
                &self.is_tracked,
                &mut self.predicate_id_assignments,
            );
        }
    }

    /// Indicates that a new round of notifications starts, in which each domain with events is
    /// passed to [`PredicateNotifier::on_update`] once per event.
    pub(crate) fn start_notification_round(&mut self) {
        self.notification_round += 1;
    }

    /// Evaluates the tracked interval predicates over the provided domain of which the value is
    /// not known yet; the ones which have become true are stored for notification.
    fn update_interval_predicates(&mut self, assignments: &Assignments, domain: DomainId) {
        let Some(watchers) = self.interval_predicates.get_mut(domain) else {
            return;
        };
        if self.interval_predicates_updated_in_round[domain] == self.notification_round {
            return;
        }
        self.interval_predicates_updated_in_round[domain] = self.notification_round;

        for watcher in watchers.iter_mut() {
            // A predicate of which the value is known does not change until backtracking (which
            // resets its value to unknown).
            if !self
                .predicate_id_assignments
                .is_unknown(watcher.predicate_id)
            {
                continue;
            }

            if let Some(value) = watcher.value_in_domain {
                if assignments.is_value_in_domain(domain, value) {
                    continue;
                }

                // The value was removed, so we look for another value of the interval in the
                // domain; only if there is none has the predicate become true.
                let predicate = self.predicate_to_id.get_predicate(watcher.predicate_id);
                let (lower_bound, upper_bound) = assignments.interval(predicate);
                if let Some(value) =
                    assignments.first_value_in_range(domain, lower_bound, upper_bound)
                {
                    watcher.value_in_domain = Some(value);
                    continue;
                }
            }

            // This stores the value of the predicate if it is known now.
            let _ = self.predicate_id_assignments.evaluate(
                watcher.predicate_id,
                assignments,
                &self.predicate_to_id,
            );
        }
    }

    /// Removes the provided [`PredicateId`] from the scope of the [`PredicateNotifier`] if it is an
    /// interval predicate; otherwise, this does nothing.
    pub(crate) fn untrack_interval_predicate(&mut self, id: PredicateId) {
        let predicate = self.predicate_to_id.get_predicate(id);
        if !predicate.is_interval_predicate() || !self.is_tracked.contains(id.index()) {
            return;
        }

        let watchers = &mut self.interval_predicates[predicate.get_domain()];
        let index = watchers
            .iter()
            .position(|watcher| watcher.predicate_id == id)
            .expect("a tracked interval predicate has a watcher");
        let _ = watchers.swap_remove(index);
        let _ = self.is_tracked.remove(id.index());
    }

    /// This method will extend the scope of [`PredicateNotifier`] by adding the provided
    /// [`Predicate`] to its scope.
    pub(crate) fn track_predicate(
        &mut self,
        id: PredicateId,
        trailed_values: &mut TrailedValues,
        assignments: &Assignments,
    ) {
        if !self.is_tracked.insert(id.index()) {
            // The predicate is already in the scope of its tracker
            return;
        }

        let predicate = self.predicate_to_id.get_predicate(id);

        if predicate.is_interval_predicate() {
            let value_in_domain = (predicate.get_predicate_type() == PredicateType::NotInInterval)
                .then(|| {
                    // If no value of the interval is in the domain, then any value of the interval
                    // indicates that the predicate should be evaluated.
                    let (lower_bound, upper_bound) = assignments.interval(predicate);
                    assignments
                        .first_value_in_range(predicate.get_domain(), lower_bound, upper_bound)
                        .unwrap_or(lower_bound)
                });
            self.interval_predicates
                .accomodate(predicate.get_domain(), Vec::new());
            self.interval_predicates_updated_in_round
                .accomodate(predicate.get_domain(), u64::MAX);
            self.interval_predicates[predicate.get_domain()].push(IntervalPredicateWatcher {
                predicate_id: id,
                value_in_domain,
            });
            return;
        }

        // First, we resize the number of DomainIds for which we store predicate trackers
        if self.domain_id_to_predicate_tracker.len() <= predicate.get_domain().index() {
            self.domain_id_to_predicate_tracker
                .resize(predicate.get_domain().index() + 1, PredicateTracker::new());
        }

        // Now we initialise the predicate tracker; this does not add it to the scope yet but it
        // initialises the structures
        self.domain_id_to_predicate_tracker[predicate.get_domain()].initialise(
            assignments.get_initial_lower_bound(predicate.get_domain()),
            assignments.get_initial_upper_bound(predicate.get_domain()),
            trailed_values,
        );

        // Now we add it to the scope of the tracker
        let added =
            self.domain_id_to_predicate_tracker[predicate.get_domain()].track(predicate, id);
        pumpkin_assert_simple!(added, "Expected {predicate:?} to not be tracked yet");
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::engine::notifications::NotificationEngine;
    use crate::predicate;

    #[test]
    fn untracked_interval_predicates_are_not_notified() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let mut trailed_values = TrailedValues::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 4);

        let mut notifier = PredicateNotifier::default();
        let not_in_id = notifier.predicate_to_id.get_id(not_in);
        notifier.track_predicate(not_in_id, &mut trailed_values, &assignments);
        notifier.untrack_interval_predicate(not_in_id);

        assignments.new_checkpoint();
        notifier.predicate_id_assignments.new_checkpoint();
        trailed_values.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x != 3), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignments
            .post_predicate(predicate!(x != 4), None, &mut notification_engine)
            .expect("non-empty domain");
        notifier.start_notification_round();
        notifier.on_update(&mut trailed_values, &assignments, DomainEvent::Removal, x);
        assert_eq!(notifier.drain_satisfied_predicates().count(), 0);

        // After tracking it again, it is notified when it becomes true.
        let _ = assignments.synchronise(0, &mut notification_engine);
        notifier.predicate_id_assignments.synchronise(0);
        trailed_values.synchronise(0);
        notifier.track_predicate(not_in_id, &mut trailed_values, &assignments);
        assignments.new_checkpoint();
        notifier.predicate_id_assignments.new_checkpoint();
        trailed_values.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x <= 2), None, &mut notification_engine)
            .expect("non-empty domain");
        notifier.start_notification_round();
        notifier.on_update(
            &mut trailed_values,
            &assignments,
            DomainEvent::UpperBound,
            x,
        );
        assert_eq!(
            notifier.drain_satisfied_predicates().collect::<Vec<_>>(),
            vec![not_in_id]
        );
    }

    #[test]
    fn interval_predicates_are_notified_when_they_become_true() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let mut trailed_values = TrailedValues::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);

        let mut notifier = PredicateNotifier::default();
        let not_in_id = notifier.predicate_to_id.get_id(not_in);
        let in_id = notifier.predicate_to_id.get_id(!not_in);
        notifier.track_predicate(not_in_id, &mut trailed_values, &assignments);
        notifier.track_predicate(in_id, &mut trailed_values, &assignments);

        // Removing all but one value of the interval does not make it true yet.
        assignments.new_checkpoint();
        notifier.predicate_id_assignments.new_checkpoint();
        trailed_values.new_checkpoint();
        for value in 3..=5 {
            let _ = assignments
                .post_predicate(predicate!(x != value), None, &mut notification_engine)
                .expect("non-empty domain");
        }
        notifier.start_notification_round();
        notifier.on_update(&mut trailed_values, &assignments, DomainEvent::Removal, x);
        assert_eq!(notifier.drain_satisfied_predicates().count(), 0);

        let _ = assignments
            .post_predicate(predicate!(x != 6), None, &mut notification_engine)
            .expect("non-empty domain");
        notifier.start_notification_round();
        notifier.on_update(&mut trailed_values, &assignments, DomainEvent::Removal, x);
        assert_eq!(
            notifier.drain_satisfied_predicates().collect::<Vec<_>>(),
            vec![not_in_id]
        );

        // A predicate of which the value is known is not notified again.
        let _ = assignments
            .post_predicate(predicate!(x != 8), None, &mut notification_engine)
            .expect("non-empty domain");
        notifier.start_notification_round();
        notifier.on_update(&mut trailed_values, &assignments, DomainEvent::Removal, x);
        assert_eq!(notifier.drain_satisfied_predicates().count(), 0);

        // After backtracking, the negation becomes true when the domain lies within the interval.
        let _ = assignments.synchronise(0, &mut notification_engine);
        notifier.predicate_id_assignments.synchronise(0);
        trailed_values.synchronise(0);
        assignments.new_checkpoint();
        notifier.predicate_id_assignments.new_checkpoint();
        trailed_values.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x >= 4), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignments
            .post_predicate(predicate!(x <= 5), None, &mut notification_engine)
            .expect("non-empty domain");
        notifier.start_notification_round();
        notifier.on_update(
            &mut trailed_values,
            &assignments,
            DomainEvent::UpperBound,
            x,
        );
        assert_eq!(
            notifier.drain_satisfied_predicates().collect::<Vec<_>>(),
            vec![in_id]
        );
    }
}
