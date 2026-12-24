// SPDX-License-Identifier: MPL-2.0
//! Ponsbot is registered as a standard verifier and exposed by name.

use gitbot_shared_context::{BotId, Tier};

#[test]
fn ponsbot_round_trips_through_its_name() {
    assert_eq!(BotId::Ponsbot.to_string(), "ponsbot");
    assert_eq!(BotId::from_str("ponsbot"), Some(BotId::Ponsbot));
    assert_eq!(BotId::from_str("Pons-Bot"), Some(BotId::Ponsbot));
    assert_eq!(BotId::Ponsbot.tier(), Tier::Verifier);
}

#[test]
fn ponsbot_is_in_the_standard_verifier_roster() {
    assert!(BotId::all().contains(&BotId::Ponsbot));
    assert!(Tier::Verifier.bots().contains(&BotId::Ponsbot));

    let info = gitbot_shared_context::BotInfo::standard(BotId::Ponsbot);
    assert_eq!(info.name, "Ponsbot");
    assert!(!info.can_fix);
    assert!(
        info.categories
            .contains(&"static-analysis/pons".to_string())
    );
}
