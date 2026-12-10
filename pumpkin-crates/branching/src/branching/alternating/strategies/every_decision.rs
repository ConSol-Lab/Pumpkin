use pumpkin_core::branching::Brancher;
use pumpkin_core::branching::BrancherEvent;
use pumpkin_core::branching::SelectionContext;

#[cfg(doc)]
use crate::branching::alternating::AlternatingBrancher;
use crate::branching::alternating::AlternatingStrategy;
use crate::branching::alternating::BrancherToUse;

/// Specifies that the [`AlternatingBrancher`] should switch between [`BrancherToUse::Other`] and
/// [`BrancherToUse::Default`] on every decision, starting with [`BrancherToUse::Other`].
#[derive(Debug, Clone, Copy, Default)]
pub struct EveryDecision {
    use_default_brancher: bool,
}

impl AlternatingStrategy for EveryDecision {
    fn next_decision(&mut self, _context: &mut SelectionContext) -> BrancherToUse {
        let brancher_to_use = if self.use_default_brancher {
            BrancherToUse::Default
        } else {
            BrancherToUse::Other
        };
        self.use_default_brancher = !self.use_default_brancher;

        brancher_to_use
    }

    fn is_restart_pointless(
        &mut self,
        default_brancher: &mut impl Brancher,
        other_brancher: &mut impl Brancher,
    ) -> bool {
        // Both branchers are used after the restart, so the restart is only pointless if it is
        // pointless for both of them.
        default_brancher.is_restart_pointless() && other_brancher.is_restart_pointless()
    }

    fn is_using_default_brancher(&self) -> bool {
        self.use_default_brancher
    }

    fn subscribe_to_events(&self) -> Vec<BrancherEvent> {
        vec![]
    }
}

#[cfg(test)]
mod tests {
    use pumpkin_core::branching::SelectionContext;
    use pumpkin_core::state::State;

    use super::EveryDecision;
    use crate::branching::alternating::AlternatingStrategy;
    use crate::branching::alternating::BrancherToUse;
    use crate::testing::TestRandom;

    #[test]
    fn alternates_every_decision() {
        let state = State::default();
        let mut test_rng = TestRandom::default();
        let mut context = SelectionContext::new(&state, &mut test_rng);
        let mut strategy = EveryDecision::default();

        assert!(matches!(
            strategy.next_decision(&mut context),
            BrancherToUse::Other
        ));
        assert!(matches!(
            strategy.next_decision(&mut context),
            BrancherToUse::Default
        ));
        assert!(matches!(
            strategy.next_decision(&mut context),
            BrancherToUse::Other
        ));
    }
}
