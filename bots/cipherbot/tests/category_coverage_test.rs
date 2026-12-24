// SPDX-License-Identifier: MPL-2.0
//! Coverage contract: every registered analyzer is exercised against a
//! representative input and emits into its declared fleet category.

use cipherbot::analyzers::{self, Analyzer};
use std::path::Path;

#[test]
fn every_registered_cipher_analyzer_has_a_detecting_probe() {
    let cases: Vec<(Box<dyn Analyzer>, &str, &str)> = vec![
        (Box::new(analyzers::hashing::HashingAnalyzer), "src/lib.rs", "md5::compute(data)"),
        (Box::new(analyzers::symmetric::SymmetricAnalyzer), "src/lib.rs", "AES-ECB"),
        (Box::new(analyzers::key_exchange::KeyExchangeAnalyzer), "src/lib.rs", "RSA-1024"),
        (Box::new(analyzers::signatures::SignatureAnalyzer), "src/lib.rs", "rsa_sha1"),
        (Box::new(analyzers::password::PasswordAnalyzer), "src/lib.rs", "password_md5"),
        (Box::new(analyzers::protocol::ProtocolAnalyzer), "src/lib.rs", "TLSv1.0"),
        (Box::new(analyzers::rng::RngAnalyzer), "src/main.js", "Math.random()"),
        (Box::new(analyzers::deps::DependencyAnalyzer), "Cargo.toml", "rust-crypto = \"0.2\""),
        (Box::new(analyzers::config::ConfigAnalyzer), "config.toml", "password = \"supersecret123\""),
        (Box::new(analyzers::dns::DnsAnalyzer), "example.zone", "@ IN TXT \"v=spf1 +all\""),
        (Box::new(analyzers::infra::InfraAnalyzer), "Dockerfile", "FROM alpine:latest"),
    ];

    let registry = analyzers::analyzer_registry();
    let mut registered_names: Vec<_> = registry.iter().map(|analyzer| analyzer.name()).collect();
    let mut probed_names: Vec<_> = cases.iter().map(|(analyzer, _, _)| analyzer.name()).collect();
    registered_names.sort_unstable();
    probed_names.sort_unstable();
    assert_eq!(registered_names, probed_names, "every registered analyzer needs a coverage probe");

    let mut seen_names = Vec::new();
    let mut seen_categories = std::collections::BTreeSet::new();
    for (analyzer, file, content) in cases {
        let name = analyzer.name();
        let expected_category = analyzer.category();
        let usages = analyzer.analyze_content(Path::new(file), content);
        assert!(
            !usages.is_empty(),
            "{name} did not detect its representative input in {file}"
        );
        assert!(
            usages.iter().all(|usage| usage.category == expected_category),
            "{name} emitted a finding outside its declared category {expected_category}"
        );
        seen_names.push(name.to_string());
        seen_categories.insert(expected_category.to_string());
    }

    assert_eq!(seen_names.len(), 11);
    assert_eq!(
        seen_categories,
        [
            "crypto/config",
            "crypto/dependency",
            "crypto/deprecated",
            "crypto/pq-vulnerable",
            "crypto/protocol",
            "crypto/weak",
        ]
        .into_iter()
        .map(str::to_string)
        .collect()
    );
}
