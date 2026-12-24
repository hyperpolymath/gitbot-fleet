// SPDX-License-Identifier: MPL-2.0
//! Key Exchange Analyzer — detects weak or non-PQ-safe key exchange algorithms.
//!
//! | Status  | Algorithm                  | Action                        |
//! |---------|----------------------------|-------------------------------|
//! | REJECT  | RSA-1024                   | Error — factorable            |
//! | REJECT  | DH-1024                    | Error — logjam attack         |
//! | WARN    | RSA-2048                   | Warning — not PQ-safe         |
//! | WARN    | ECDH (P-256)               | Warning — not PQ-safe         |
//! | ACCEPT  | X25519                     | OK for classical, not PQ      |
//! | ACCEPT  | X448                       | OK for classical, not PQ      |
//! | PREFER  | Kyber-1024 + SHAKE256-KDF  | Ideal — ML-KEM-1024, FIPS 203 |

use crate::analyzers::{Analyzer, CryptoStatus, CryptoUsage};
use regex::Regex;
use std::path::Path;
use std::sync::LazyLock;

struct KeyExchangePattern {
    regex: Regex,
    algorithm: &'static str,
    status: CryptoStatus,
    message: &'static str,
    suggestion: Option<&'static str>,
}

static KE_PATTERNS: LazyLock<Vec<KeyExchangePattern>> = LazyLock::new(|| {
    vec![
        // RSA-1024 — REJECT
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\brsa[_-]?1024\b"#).expect("static regex is valid"),
            algorithm: "RSA-1024",
            status: CryptoStatus::Reject,
            message: "RSA-1024 is factorable with current hardware — completely insecure.",
            suggestion: Some("Migrate to Kyber-1024 + SHAKE256-KDF (ML-KEM-1024, FIPS 203)"),
        },
        // DH-1024 — REJECT
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:dh[_-]?1024|diffie.?hellman.?1024)\b"#).expect("static regex is valid"),
            algorithm: "DH-1024",
            status: CryptoStatus::Reject,
            message: "DH-1024 is vulnerable to the Logjam attack — insecure.",
            suggestion: Some("Migrate to Kyber-1024 + SHAKE256-KDF (ML-KEM-1024, FIPS 203)"),
        },
        // RSA-2048 — WARN
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\brsa[_-]?2048\b"#).expect("static regex is valid"),
            algorithm: "RSA-2048",
            status: CryptoStatus::Warn,
            message: "RSA-2048 is not post-quantum safe — vulnerable to Shor's algorithm on quantum computers.",
            suggestion: Some("Migrate to Kyber-1024 + SHAKE256-KDF hybrid for PQ safety"),
        },
        // Larger classical RSA sizes remain quantum-vulnerable even when classically strong.
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\brsa[_-]?(?:3072|4096|8192)\b"#).expect("static regex is valid"),
            algorithm: "RSA-classical-size",
            status: CryptoStatus::Warn,
            message: "RSA key exchange is not post-quantum safe regardless of classical key size.",
            suggestion: Some("Plan migration or an approved hybrid with standardized ML-KEM (FIPS 203)"),
        },
        // RSA constructions with an unknown key size — WARN rather than silently miss them.
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)(?:\b(?:rsa[_-]?(?:oaep|pkcs1|key|encrypt|decrypt|generate)|rsa::)|-----BEGIN RSA PRIVATE[ ]KEY-----)"#).expect("static regex is valid"),
            algorithm: "RSA-unsized",
            status: CryptoStatus::Warn,
            message: "RSA key-exchange material detected, but the key size could not be established from this token.",
            suggestion: Some("Inspect the key size and plan migration to standardized ML-KEM (FIPS 203) where applicable"),
        },
        // ECDH P-256 — WARN
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:ecdh[_-]?p[_-]?256|P-?256|secp256r1|prime256v1|NistP256)\b"#).expect("static regex is valid"),
            algorithm: "ECDH-P256",
            status: CryptoStatus::Warn,
            message: "ECDH with P-256 is not post-quantum safe — vulnerable to quantum attacks.",
            suggestion: Some("Migrate to Kyber-1024 + X448 hybrid for PQ safety"),
        },
        // Other named elliptic-curve key exchange parameters — WARN.
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:ecdh|secp(?:192|224|256|384|521)r1|prime(?:192v1|256v1)|nistp(?:192|224|256|384|521)|p-?(?:384|521)|brainpoolp(?:256|384|512)r1)\b"#).expect("static regex is valid"),
            algorithm: "ECDH-named-curve",
            status: CryptoStatus::Warn,
            message: "Elliptic-curve key-exchange material detected; classical curves are not post-quantum safe.",
            suggestion: Some("Consider a hybrid deployment with standardized ML-KEM (FIPS 203)"),
        },
        // X25519 — ACCEPT
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:x25519|curve25519)\b"#).expect("static regex is valid"),
            algorithm: "X25519",
            status: CryptoStatus::Accept,
            message: "X25519 is strong for classical key exchange but not post-quantum safe.",
            suggestion: Some("Consider hybrid X25519 + Kyber-1024 for PQ readiness"),
        },
        // X448 — ACCEPT
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:x448|curve448)\b"#).expect("static regex is valid"),
            algorithm: "X448",
            status: CryptoStatus::Accept,
            message: "X448 is strong for classical key exchange but not post-quantum safe.",
            suggestion: Some("Consider hybrid X448 + Kyber-1024 for PQ readiness"),
        },
        // FIPS 203 / CRYSTALS-Kyber level 1 — valid lattice KEM, lowest parameter set.
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:kyber[_-]?512|ml[_-]?kem[_-]?512|crystals[_-]?kyber[_-]?512)\b"#).expect("static regex is valid"),
            algorithm: "ML-KEM-512",
            status: CryptoStatus::Warn,
            message: "ML-KEM-512 is a standardized lattice-based KEM at security category 1; confirm it meets your threat model.",
            suggestion: Some("Consider ML-KEM-768 or ML-KEM-1024 where a higher security category is required"),
        },
        // Kyber — PREFER
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:kyber[_-]?1024|ml[_-]?kem[_-]?1024)\b"#).expect("static regex is valid"),
            algorithm: "Kyber-1024",
            status: CryptoStatus::Prefer,
            message: "Kyber-1024 (ML-KEM-1024, FIPS 203) — ideal post-quantum key encapsulation.",
            suggestion: None,
        },
        // Other recognized lattice KEM families. Parameter/security details may vary by implementation.
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:ntru(?:[-_]?(?:encrypt|hps|hrss))?|frodo(?:[-_]?kem)?(?:-?\d+)?)\b"#).expect("static regex is valid"),
            algorithm: "Lattice-KEM-family",
            status: CryptoStatus::Prefer,
            message: "A lattice-based KEM family name was detected; verify the concrete scheme, parameter set, and implementation status.",
            suggestion: Some("Prefer a standardized NIST ML-KEM parameter set for new deployments"),
        },
        // Kyber-768 — ACCEPT (lower security level)
        KeyExchangePattern {
            regex: Regex::new(r#"(?i)\b(?:kyber[_-]?768|ml[_-]?kem[_-]?768)\b"#).expect("static regex is valid"),
            algorithm: "Kyber-768",
            status: CryptoStatus::Accept,
            message: "Kyber-768 (ML-KEM-768) provides PQ safety but Kyber-1024 is preferred.",
            suggestion: Some("Consider upgrading to Kyber-1024 (ML-KEM-1024) for maximum security"),
        },
    ]
});

/// Analyzer for key exchange algorithm usage.
pub struct KeyExchangeAnalyzer;

impl Analyzer for KeyExchangeAnalyzer {
    fn name(&self) -> &str {
        "Key Exchange Analyzer"
    }

    fn category(&self) -> &str {
        "crypto/pq-vulnerable"
    }

    fn analyze_content(&self, path: &Path, content: &str) -> Vec<CryptoUsage> {
        let mut usages = Vec::new();

        for (line_num, line) in content.lines().enumerate() {
            let trimmed = line.trim();
            if trimmed.starts_with("//") || trimmed.starts_with('#') || trimmed.starts_with("/*") {
                continue;
            }

            for pattern in KE_PATTERNS.iter() {
                if pattern.regex.is_match(line) {
                    usages.push(CryptoUsage {
                        algorithm: pattern.algorithm.to_string(),
                        status: pattern.status,
                        file: path.to_path_buf(),
                        line: line_num + 1,
                        matched_text: line.trim().to_string(),
                        category: self.category().to_string(),
                        message: pattern.message.to_string(),
                        suggestion: pattern.suggestion.map(String::from),
                    });
                }
            }
        }
        usages
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_detect_rsa_pem_header() {
        let analyzer = KeyExchangeAnalyzer;
        // Split so that secret scanners do not read this file as holding a key.
        let content = concat!("-----BEGIN RSA PRIVATE", " KEY-----");
        let usages = analyzer.analyze_content(Path::new("key.pem"), content);
        assert!(!usages.is_empty(), "Should detect an RSA PEM header");
    }

    #[test]
    fn test_detect_rsa_1024() {
        let analyzer = KeyExchangeAnalyzer;
        let content = "let key = rsa_1024::generate();";
        let usages = analyzer.analyze_content(Path::new("test.rs"), content);
        assert!(!usages.is_empty(), "Should detect RSA-1024");
        assert_eq!(usages[0].status, CryptoStatus::Reject);
    }

    #[test]
    fn test_detect_dh_1024() {
        let analyzer = KeyExchangeAnalyzer;
        let content = "key_size: dh_1024";
        let usages = analyzer.analyze_content(Path::new("config.yml"), content);
        assert!(!usages.is_empty(), "Should detect DH-1024");
        assert_eq!(usages[0].status, CryptoStatus::Reject);
    }

    #[test]
    fn test_detect_ecdh_p256_warn() {
        let analyzer = KeyExchangeAnalyzer;
        let content = "let kex = NistP256::key_exchange();";
        let usages = analyzer.analyze_content(Path::new("test.rs"), content);
        assert!(!usages.is_empty(), "Should detect ECDH P-256");
        assert_eq!(usages[0].status, CryptoStatus::Warn);
    }

    #[test]
    fn test_detect_x25519_accept() {
        let analyzer = KeyExchangeAnalyzer;
        let content = "let shared = x25519::diffie_hellman(&secret, &public);";
        let usages = analyzer.analyze_content(Path::new("test.rs"), content);
        assert!(!usages.is_empty(), "Should detect X25519");
        assert_eq!(usages[0].status, CryptoStatus::Accept);
    }

    #[test]
    fn test_detect_kyber_1024_prefer() {
        let analyzer = KeyExchangeAnalyzer;
        let content = "let kem = ml_kem_1024::encapsulate(&pk);";
        let usages = analyzer.analyze_content(Path::new("test.rs"), content);
        assert!(!usages.is_empty(), "Should detect Kyber-1024");
        assert_eq!(usages[0].status, CryptoStatus::Prefer);
    }

    #[test]
    fn test_clean_file() {
        let analyzer = KeyExchangeAnalyzer;
        let content = "fn main() { let x = 1024; }";
        let usages = analyzer.analyze_content(Path::new("clean.rs"), content);
        assert!(usages.is_empty(), "Clean file should have no findings");
    }
}
