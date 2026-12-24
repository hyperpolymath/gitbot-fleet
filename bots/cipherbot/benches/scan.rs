// SPDX-License-Identifier: MPL-2.0
//! Times every analyser over a generated source file. No benchmark framework,
//! so no new dependencies. Run with `cargo bench --bench scan`.

use cipherbot::analyzers::analyzer_registry;
use std::hint::black_box;
use std::path::Path;
use std::time::Instant;

fn main() {
    // Mostly lines with no findings, as in real source.
    let block = "let total = items.iter().map(|i| i.price).sum::<u64>();\n".repeat(200)
        + "use sha2::Sha256; // rsa_2048 ed25519 tls1.2 md5(x)\n";
    let content = block.repeat(20);
    let analyzers = analyzer_registry();

    let mut times = Vec::new();
    for _ in 0..15 {
        let start = Instant::now();
        for analyzer in &analyzers {
            black_box(analyzer.analyze_content(Path::new("deploy/main.tf"), black_box(&content)));
        }
        times.push(start.elapsed());
    }
    times.sort();
    println!(
        "median {:?} over {} lines",
        times[times.len() / 2],
        content.lines().count()
    );
}
