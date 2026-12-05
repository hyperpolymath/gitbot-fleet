// SPDX-License-Identifier: MPL-2.0
//! `panicbot --format json scan` reports panic-attack's own severity word, so
//! the verdict grid grades panicbot's row exactly as it grades the direct
//! panic-attack row. Before this, panicbot printed the fleet word (`error` for
//! a Critical), which the grid reads as `high`: every finding read one level
//! milder, though both rows ran the same panic-attack revision.
//!
//! panic-attack is a stub shell script on PATH here; this proves panicbot's
//! output, not panic-attack's analysis.

use std::fs;
use std::os::unix::fs::PermissionsExt;
use std::path::Path;
use std::process::{Command, Output};
use tempfile::TempDir;

/// One weak point at each panic-attack severity level.
const ALL_LEVELS: &str = r#"Running assail analysis on: .
{"program_path":"/t","language":"rust","statistics":{"total_lines":40},"weak_points":[
{"category":"UnsafeCode","location":"a.rs:1","severity":"Critical","description":"c"},
{"category":"UnsafeCode","location":"a.rs:2","severity":"High","description":"h"},
{"category":"UnsafeCode","location":"a.rs:3","severity":"Medium","description":"m"},
{"category":"UnsafeCode","location":"a.rs:4","severity":"Low","description":"l"}]}"#;

fn stub(dir: &Path) {
    let body = format!(
        r#"#!/usr/bin/env bash
case "$1" in
  --version) echo "panic-attack 2.5.5" ;;
  diagnostics) exit 0 ;;
  assay)
    out=""
    while [ $# -gt 0 ]; do [ "$1" = "-o" ] && out="$2"; shift; done
    echo '{{"candidates":[],"catalogue_entries":2,"notes":[]}}' > "$out"
    ;;
  *) cat <<'J'
{ALL_LEVELS}
J
    ;;
esac
exit 0
"#
    );
    let p = dir.join("panic-attack");
    fs::write(&p, body).unwrap();
    fs::set_permissions(&p, fs::Permissions::from_mode(0o755)).unwrap();
}

fn scan(bin_dir: &Path, tree: &Path) -> Output {
    let home = TempDir::new().unwrap();
    Command::new(env!("CARGO_BIN_EXE_panicbot"))
        .env_clear()
        .env("PATH", format!("{}:/usr/bin:/bin", bin_dir.display()))
        .env("HOME", home.path())
        .env("RUST_LOG", "off")
        .args(["--format", "json", "scan"])
        .arg(tree)
        .output()
        .unwrap()
}

#[test]
fn json_scan_reports_panic_attack_severity_at_every_level() {
    let bin = TempDir::new().unwrap();
    stub(bin.path());
    let tree = TempDir::new().unwrap();
    fs::write(tree.path().join("a.rs"), "fn main() {}\n").unwrap();

    let o = scan(bin.path(), tree.path());
    // A Critical blocks release (fleet `error`), so exit 1 with a findings array.
    assert_eq!(
        o.status.code(),
        Some(1),
        "stderr: {}",
        String::from_utf8_lossy(&o.stderr)
    );
    let v: serde_json::Value = serde_json::from_slice(&o.stdout).expect("a findings array");
    let mut got: Vec<(u64, String, String)> = v
        .as_array()
        .unwrap()
        .iter()
        .filter(|f| f["rule_id"].as_str().unwrap().starts_with("PA"))
        .map(|f| {
            (
                f["line"].as_u64().unwrap(),
                f["severity"].as_str().unwrap().to_string(),
                f["fleet_severity"].as_str().unwrap().to_string(),
            )
        })
        .collect();
    got.sort();
    let want: Vec<(u64, String, String)> = [
        (1, "critical", "error"),
        (2, "high", "warning"),
        (3, "medium", "info"),
        (4, "low", "suggestion"),
    ]
    .iter()
    .map(|(l, s, f)| (*l, s.to_string(), f.to_string()))
    .collect();
    assert_eq!(got, want, "{v}");
}
