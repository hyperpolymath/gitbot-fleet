// SPDX-License-Identifier: MPL-2.0
//! OikosBot is the wider identity/alias of the in-repository Sustainabot member.

use gitbot_shared_context::{BotId, Tier};

#[test]
fn oikosbot_alias_resolves_to_canonical_sustainabot_id() {
    assert_eq!(BotId::from_str("sustainabot"), Some(BotId::Sustainabot));
    assert_eq!(BotId::from_str("oikosbot"), Some(BotId::Sustainabot));
    assert_eq!(BotId::from_str("oikos-bot"), Some(BotId::Sustainabot));
    assert_eq!(BotId::Sustainabot.to_string(), "sustainabot");
    assert_eq!(BotId::Sustainabot.tier(), Tier::Verifier);
    assert!(BotId::all().contains(&BotId::Sustainabot));

    let info = gitbot_shared_context::BotInfo::standard(BotId::Sustainabot);
    assert_eq!(info.name, "Sustainabot");
    assert!(info.description.contains("OikosBot"));
}
