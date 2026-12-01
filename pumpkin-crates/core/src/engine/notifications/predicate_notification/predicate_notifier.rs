use std::collections::BTreeSet;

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
use crate::pumpkin_assert_extreme;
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
    /// The tracked `[x not in [a, b]]` predicates for each [`DomainId`], as pairs of the value
    /// which they watch and their [`PredicateId`].
    ///
    /// The [`PredicateTracker`]s track predicates over single values, so interval predicates are
    /// tracked separately. A `[x not in [a, b]]` predicate watches a value in `[a, b]`; as long as
    /// that value is in the domain of `x`, the predicate is not true. Only when the watched value
    /// is removed is another value of the interval in the domain looked for, and if there is none,
    /// then the predicate has become true (see [`PredicateNotifier::update_interval_predicates`]).
    ///
    /// A watched value is only removed from the domain while the predicate is unknown or after
    /// its value became known; in the latter case, its watched value is in the domain again once
    /// the predicate is unknown again after backtracking. Values are only added back to the domain
    /// when backtracking, so the watched values do not need to be restored.
    not_in_interval_watchers: KeyedVec<DomainId, BTreeSet<(i32, PredicateId)>>,
    /// The value watched by each tracked `[x not in [a, b]]` predicate.
    watched_values: KeyedVec<PredicateId, i32>,
    /// The tracked `[x in [a, b]]` predicates for each [`DomainId`]; these are evaluated after
    /// every update of their domain.
    in_interval_watchers: KeyedVec<DomainId, Vec<PredicateId>>,
    /// The round of notifications (see [`PredicateNotifier::update_interval_predicates`]) in which
    /// the `[x in [a, b]]` predicates over each [`DomainId`] were last evaluated; a domain can
    /// have multiple trail entries in one round, but they only need to be evaluated once.
    in_interval_evaluated_in_round: KeyedVec<DomainId, u64>,
    /// The current round of notifications.
    notification_round: u64,
    /// The tracked interval predicates which were true when they started being tracked (and thus
    /// do not watch a value in the domain); they are evaluated in the next round.
    interval_predicates_to_evaluate: Vec<PredicateId>,
    /// A buffer for the `[x not in [a, b]]` predicates of which the watched value was removed.
    affected_buffer: Vec<PredicateId>,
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

    /// Updates the tracked interval predicates after the trail entries from `first_trail_index`
    /// onwards (which have not been notified yet) were made; the ones which have become true are
    /// stored for notification.
    ///
    /// For every trail entry, the `[x not in [a, b]]` predicates of which the watched value was
    /// removed by the entry look for another value of their interval in the domain, and are
    /// evaluated if there is none (see [`PredicateNotifier::not_in_interval_watchers`]). The
    /// `[x in [a, b]]` predicates over the domain of an entry are evaluated.
    pub(crate) fn update_interval_predicates(
        &mut self,
        assignments: &Assignments,
        first_trail_index: usize,
    ) {
        // No interval predicates have been tracked.
        if self.not_in_interval_watchers.is_empty() && self.in_interval_watchers.is_empty() {
            return;
        }
        self.notification_round += 1;

        for index in 0..self.interval_predicates_to_evaluate.len() {
            let predicate_id = self.interval_predicates_to_evaluate[index];
            self.evaluate_if_unknown(predicate_id, assignments);
        }
        self.interval_predicates_to_evaluate.clear();

        for trail_index in first_trail_index..assignments.num_trail_entries() {
            let entry = &assignments.trail[trail_index];
            let domain = entry.predicate.get_domain();

            if let Some(watchers) = self.not_in_interval_watchers.get(domain)
                && !watchers.is_empty()
            {
                let (first_range, second_range) = entry.removed_ranges();

                self.affected_buffer.clear();
                for (start, end) in std::iter::once(first_range).chain(second_range) {
                    if start <= end {
                        self.affected_buffer.extend(
                            watchers
                                .range(
                                    (start, PredicateId { id: 0 })
                                        ..=(end, PredicateId { id: u32::MAX }),
                                )
                                .map(|&(_, predicate_id)| predicate_id),
                        );
                    }
                }

                for index in 0..self.affected_buffer.len() {
                    let predicate_id = self.affected_buffer[index];
                    // A predicate of which the value is known does not change until backtracking
                    // (which resets its value to unknown).
                    if !self.predicate_id_assignments.is_unknown(predicate_id) {
                        continue;
                    }

                    let predicate = self.predicate_to_id.get_predicate(predicate_id);
                    let (lower_bound, upper_bound) = assignments.interval(predicate);
                    if let Some(new_value) =
                        assignments.first_value_in_range(domain, lower_bound, upper_bound)
                    {
                        let watchers = &mut self.not_in_interval_watchers[domain];
                        let _ = watchers.remove(&(self.watched_values[predicate_id], predicate_id));
                        let _ = watchers.insert((new_value, predicate_id));
                        self.watched_values[predicate_id] = new_value;
                    } else {
                        // This stores the value of the predicate, and notifies it if it is true.
                        let _ = self.predicate_id_assignments.evaluate(
                            predicate_id,
                            assignments,
                            &self.predicate_to_id,
                        );
                    }
                }
            }

            if self
                .in_interval_watchers
                .get(domain)
                .is_some_and(|watchers| !watchers.is_empty())
                && self.in_interval_evaluated_in_round[domain] != self.notification_round
            {
                self.in_interval_evaluated_in_round[domain] = self.notification_round;
                for index in 0..self.in_interval_watchers[domain].len() {
                    let predicate_id = self.in_interval_watchers[domain][index];
                    self.evaluate_if_unknown(predicate_id, assignments);
                }
            }
        }

        pumpkin_assert_extreme!(
            self.watched_values_of_unknown_predicates_are_in_domain(assignments)
        );
    }

    /// Returns whether the watched value of every tracked `[x not in [a, b]]` predicate of which
    /// the value is unknown is in the domain (except for the ones which still need to be
    /// evaluated); see [`PredicateNotifier::not_in_interval_watchers`].
    fn watched_values_of_unknown_predicates_are_in_domain(
        &self,
        assignments: &Assignments,
    ) -> bool {
        self.not_in_interval_watchers.iter().all(|watchers| {
            watchers.iter().all(|&(watched_value, predicate_id)| {
                let domain = self
                    .predicate_to_id
                    .get_predicate(predicate_id)
                    .get_domain();
                !self.predicate_id_assignments.is_unknown(predicate_id)
                    || self.interval_predicates_to_evaluate.contains(&predicate_id)
                    || assignments.is_value_in_domain(domain, watched_value)
            })
        })
    }

    /// Evaluates the provided predicate if its value is not known yet (and notifies it if it is
    /// true).
    fn evaluate_if_unknown(&mut self, predicate_id: PredicateId, assignments: &Assignments) {
        if self.is_tracked.contains(predicate_id.index())
            && self.predicate_id_assignments.is_unknown(predicate_id)
        {
            let _ = self.predicate_id_assignments.evaluate(
                predicate_id,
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

        let domain = predicate.get_domain();
        if predicate.get_predicate_type() == PredicateType::NotInInterval {
            let removed =
                self.not_in_interval_watchers[domain].remove(&(self.watched_values[id], id));
            pumpkin_assert_simple!(removed, "a tracked interval predicate has a watcher");
        } else {
            let watchers = &mut self.in_interval_watchers[domain];
            let index = watchers
                .iter()
                .position(|&watcher| watcher == id)
                .expect("a tracked interval predicate has a watcher");
            let _ = watchers.swap_remove(index);
        }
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
            let domain = predicate.get_domain();
            if predicate.get_predicate_type() == PredicateType::NotInInterval {
                let (lower_bound, upper_bound) = assignments.interval(predicate);
                // If no value of the interval is in the domain, then the predicate is true; it is
                // then evaluated in the next round. Its watched value is the value which was
                // removed last, which is in the domain again once backtracking makes it unknown.
                let watched_value = assignments
                    .first_value_in_range(domain, lower_bound, upper_bound)
                    .unwrap_or_else(|| {
                        self.interval_predicates_to_evaluate.push(id);
                        assignments
                            .value_in_range_removed_last(domain, lower_bound, upper_bound)
                            .unwrap_or(lower_bound)
                    });
                self.not_in_interval_watchers
                    .accomodate(domain, BTreeSet::new());
                let _ = self.not_in_interval_watchers[domain].insert((watched_value, id));
                self.watched_values.accomodate(id, 0);
                self.watched_values[id] = watched_value;
            } else {
                self.in_interval_watchers.accomodate(domain, Vec::new());
                self.in_interval_evaluated_in_round
                    .accomodate(domain, u64::MAX);
                self.in_interval_watchers[domain].push(id);
            }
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
        notifier.update_interval_predicates(&assignments, 0);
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
        notifier.update_interval_predicates(&assignments, 0);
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
        notifier.update_interval_predicates(&assignments, 0);
        assert_eq!(notifier.drain_satisfied_predicates().count(), 0);

        let _ = assignments
            .post_predicate(predicate!(x != 6), None, &mut notification_engine)
            .expect("non-empty domain");
        notifier.update_interval_predicates(&assignments, 0);
        assert_eq!(
            notifier.drain_satisfied_predicates().collect::<Vec<_>>(),
            vec![not_in_id]
        );

        // A predicate of which the value is known is not notified again.
        let _ = assignments
            .post_predicate(predicate!(x != 8), None, &mut notification_engine)
            .expect("non-empty domain");
        notifier.update_interval_predicates(&assignments, 0);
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
        notifier.update_interval_predicates(&assignments, 0);
        assert_eq!(
            notifier.drain_satisfied_predicates().collect::<Vec<_>>(),
            vec![in_id]
        );
    }

    #[test]
    fn interval_predicates_which_are_true_when_tracked_are_notified() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let mut trailed_values = TrailedValues::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);

        assignments.new_checkpoint();
        let _ = assignments
            .remove_range_from_domain(x, 2, 7, None, &mut notification_engine)
            .expect("non-empty domain");

        let mut notifier = PredicateNotifier::default();
        notifier.predicate_id_assignments.new_checkpoint();
        let not_in_id = notifier.predicate_to_id.get_id(not_in);
        notifier.track_predicate(not_in_id, &mut trailed_values, &assignments);

        // No trail entries are made after it is tracked.
        notifier.update_interval_predicates(&assignments, assignments.num_trail_entries());
        assert_eq!(
            notifier.drain_satisfied_predicates().collect::<Vec<_>>(),
            vec![not_in_id]
        );
    }

    /// A predicate which is true when it is tracked watches the value which was removed last, so
    /// that it is notified again after backtracking makes it unknown. Here, the upper-bound which
    /// made it true moved past a hole in the interval, which is not removed by the upper-bound.
    #[test]
    fn interval_predicates_which_are_true_when_tracked_are_notified_after_backtracking() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let mut trailed_values = TrailedValues::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);
        let mut notifier = PredicateNotifier::default();

        assignments.new_checkpoint();
        notifier.predicate_id_assignments.new_checkpoint();
        let _ = assignments
            .remove_range_from_domain(x, 3, 4, None, &mut notification_engine)
            .expect("non-empty domain");
        assignments.new_checkpoint();
        notifier.predicate_id_assignments.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x <= 2), None, &mut notification_engine)
            .expect("non-empty domain");

        let not_in_id = notifier.predicate_to_id.get_id(not_in);
        notifier.track_predicate(not_in_id, &mut trailed_values, &assignments);
        notifier.update_interval_predicates(&assignments, assignments.num_trail_entries());
        assert_eq!(
            notifier.drain_satisfied_predicates().collect::<Vec<_>>(),
            vec![not_in_id]
        );

        // After backtracking, the values 5 and 6 are in the domain again.
        let _ = assignments.synchronise(1, &mut notification_engine);
        notifier.predicate_id_assignments.synchronise(1);
        let num_trail_entries = assignments.num_trail_entries();
        let _ = assignments
            .remove_range_from_domain(x, 5, 6, None, &mut notification_engine)
            .expect("non-empty domain");
        notifier.update_interval_predicates(&assignments, num_trail_entries);
        assert_eq!(
            notifier.drain_satisfied_predicates().collect::<Vec<_>>(),
            vec![not_in_id]
        );
    }
}
