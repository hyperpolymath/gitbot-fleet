// SPDX-License-Identifier: MPL-2.0
//! Representative family coverage for RSA, elliptic-curve, and lattice crypto.

use cipherbot::analyzers::{self, Analyzer};
use std::path::Path;

#[test]
fn key_exchange_scans_rsa_ecc_and_lattice_kem_names() {
    let analyzer = analyzers::key_exchange::KeyExchangeAnalyzer;
    for token in ["rsa::RsaPrivateKey", "secp384r1", "ML-KEM-512", "NTRU-HPS"] {
        let findings = analyzer.analyze_content(Path::new("src/crypto.rs"), token);
        assert!(
            !findings.is_empty(),
            "key-exchange analyzer missed representative family token {token}"
        );
        assert!(findings
            .iter()
            .all(|finding| finding.category == "crypto/pq-vulnerable"));
    }
}

#[test]
fn signature_scans_rsa_ecc_and_lattice_signature_names() {
    let analyzer = analyzers::signatures::SignatureAnalyzer;
    for token in ["rsa_pss", "ECDSA", "ML-DSA-65", "Falcon-512"] {
        let findings = analyzer.analyze_content(Path::new("src/crypto.rs"), token);
        assert!(
            !findings.is_empty(),
            "signature analyzer missed representative family token {token}"
        );
        assert!(findings
            .iter()
            .all(|finding| finding.category == "crypto/pq-vulnerable"));
    }
}
