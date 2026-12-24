// SPDX-License-Identifier: MPL-2.0
//! Golden-output test: records what every analyser reports, in order, so that
//! a refactor of the scanning code cannot silently gain or lose a finding.
//!
//! To re-record after an intended change: `UPDATE_GOLDEN=1 cargo test --test golden_findings_test`

use cipherbot::analyzers::analyzer_registry;
use std::collections::BTreeSet;
use std::fmt::Write as _;
use std::path::Path;

/// Sample input with at least one hit for every rule. Credential-shaped lines
/// are split with `concat!` so secret scanners do not read them as real.
const CORPUS: &[&str] = &[
    // hashing
    "md5(x); sha1(x); sha256 sha_512 blake3 shake3_512",
    // symmetric
    "3des rc4 aes_ecb aes-cbc Aes128Gcm Aes256Gcm XChaCha20Poly1305 ChaCha20Poly1305",
    "crypto.createCipheriv('des3', k) crypto.createCipher('aes-128-ecb', k)",
    // key exchange
    "rsa_1024 dh_1024 rsa_2048 rsa_4096 rsa_oaep P-256 secp384r1 x25519 x448",
    "kyber512 kyber1024 ntru-hps kyber768",
    concat!("-----BEGIN RSA PRIVATE", " KEY-----"),
    // signatures
    "rsa_sha1 dsa_sign rsa2048_sign rsa_pss ecdsa ed25519 ed448",
    "dilithium5 dilithium3 falcon512 sphincs+",
    // password
    "md5_password sha256_password bcrypt( scrypt( argon2id argon2i pbkdf2",
    // protocol, including the loopback filter
    "sslv3 tls1.0 tls1.1 tls1.2 tls1.3 quic verify_ssl: false",
    "fetch http://example.com",
    "fetch http://localhost:80",
    "fetch http://127.0.0.1",
    "fetch http://0.0.0.0",
    // rng
    "Math.random() rand() srand(time(NULL)) random.choice(a) OsRng getrandom(b) ChaCha20Rng thread_rng",
    // deps
    "rust-crypto \"crypto-js\" \"node-forge\" \"sjcl\" \"bcryptjs\"",
    "openssl = \"0.10\"",
    // config
    concat!("pass", "word = \"abcdefgh1234\""),
    "cipher: rc4",
    "hash: md5",
    "insecure_skip_verify: true",
    "key_size: 1024",
    "tls: disabled",
    // dns
    "v=spf1 +all",
    "v=DMARC1; p=none",
    "v=DMARC1; p=quarantine",
    "SSHFP 4 1 abc",
    "TLSA 3 1 1 abc",
    "A 10.0.0.1",
    "mode: testing",
    // infra, including its narrower loopback filter
    "image: nginx:latest",
    concat!("secret", "_key = \"abcdefgh1234\""),
    concat!("env: PASS", "WORD = \"x\""),
    "privileged: true",
    "url = \"http://example.com\"",
    "url = \"http://localhost\"",
    "url = \"http://0.0.0.0\"",
    "skip_tls_verify: true",
    // comment prefixes, indented or not
    "// md5( rsa_2048",
    "# md5( rsa_2048",
    "  /* md5( rsa_2048",
    "; md5( rsa_2048",
    "#[derive(Md5)] md5(",
];

/// Paths chosen to exercise each analyser's file gating.
const PATHS: &[&str] = &[
    "src/sample.rs",
    "Cargo.toml",
    "package.json",
    "dns/zone.db",
    "deploy/main.tf",
    "notes.md",
];

#[test]
fn analyzer_output_matches_golden_record() {
    let content = CORPUS.join("\n");
    let mut report = String::new();
    let mut seen = BTreeSet::new();

    for analyzer in analyzer_registry() {
        // Group paths that give identical output, to keep the record short.
        let mut groups: Vec<(String, Vec<&str>)> = Vec::new();
        for path in PATHS {
            let mut rows = String::new();
            for u in analyzer.analyze_content(Path::new(path), &content) {
                assert_eq!(u.file, Path::new(path));
                assert_eq!(u.matched_text, CORPUS[u.line - 1].trim());
                seen.insert(u.algorithm.clone());
                writeln!(
                    rows,
                    "  {}\t{}\t{:?}\t{}\t{}\t{}",
                    u.line,
                    u.algorithm,
                    u.status,
                    u.category,
                    u.message,
                    u.suggestion.as_deref().unwrap_or("-"),
                )
                .unwrap();
            }
            match groups.iter_mut().find(|(r, _)| *r == rows) {
                Some((_, paths)) => paths.push(path),
                None => groups.push((rows, vec![path])),
            }
        }
        for (rows, paths) in groups {
            write!(report, "{} [{}]\n{rows}", analyzer.name(), paths.join(", ")).unwrap();
        }
    }

    assert_eq!(seen.len(), 86, "every rule name should be hit: {seen:?}");

    let golden = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/golden/findings.tsv");
    if std::env::var_os("UPDATE_GOLDEN").is_some() {
        std::fs::write(golden, &report).unwrap();
    }
    let expected = std::fs::read_to_string(golden).expect("golden record exists");
    assert_eq!(report, expected);
}
