#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copilot duplicate-concern classes: silence fixture, one firing fixture per
# class, and registry/docs/checker agreement. Offline; fixtures are written
# at run time in a temporary directory. Three outcomes are kept apart:
# the checker exits 0 clean, 1 findings, 2 could not check.
# Run with: bash tests/copilot-concern-classes-test.sh
set -uo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
checker="$root/scripts/check-copilot-concern-classes.sh"
failures=0
pass() { printf 'PASS: %s\n' "$1"; }
fail() { printf 'FAIL: %s\n' "$1" >&2; failures=$((failures + 1)); }

# Registry, docs and checker agree on every rule id and owning bot.
if python3 - "$root/shared-context/concern-classes.json" <<'PY'
import json, sys
want = {
    "FLEET-CC-01": "finishingbot",
    "FLEET-CC-02": "seambot",
    "FLEET-CC-03": "cipherbot",
    "FLEET-CC-04": "echidnabot",
    "FLEET-CC-05": "cipherbot",
    "FLEET-CC-06": "panicbot",
}
got = {c["rule_id"]: c["owner"] for c in json.load(open(sys.argv[1]))["classes"]}
sys.exit(0 if got == want else 1)
PY
then
    pass "registry assigns each class to its owning bot"
else
    fail "registry bot assignments disagree with the taught classes"
fi
for rule in FLEET-CC-01 FLEET-CC-02 FLEET-CC-03 FLEET-CC-04 FLEET-CC-05 FLEET-CC-06; do
    if grep -q "$rule" "$root/docs/COPILOT-CONCERN-CLASSES.adoc" \
        && grep -q "$rule" "$checker"; then
        pass "$rule in docs and checker"
    else
        fail "$rule missing from docs or checker"
    fi
done

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
sha="0123456789abcdef0123456789abcdef01234567"

make_clean() { # dir
    mkdir -p "$1/.github/workflows" "$1/.gitbot-fleet"
    printf '%s\n' "$sha" > "$1/.github/workflows/actions.lock"
    cat > "$1/.gitbot-fleet/concern-ledger.jsonl" <<'EOF'
{"fingerprint":"example-1","class":"FLEET-CC-01","status":"resolved","attempts":1}
EOF
    cat > "$1/.github/workflows/ci.yml" <<EOF
name: CI
on: [pull_request]
jobs:
  scan:
    uses: hyperpolymath/proven-cicd-and-workflows/.github/workflows/secret-scanner-reusable.yml@$sha
  proven:
    runs-on: ubuntu-24.04
    steps:
      - run: bash scripts/proven-lock-gate.sh
  hypatia:
    runs-on: ubuntu-24.04
    steps:
      - run: hypatia-scan --severity=high
EOF
}

expect() { # label expected_exit rule_id_or_empty dir
    local label="$1" want="$2" rule="$3" dir="$4" out rc
    out="$(bash "$checker" "$dir" 2>&1)"; rc=$?
    if [[ $rc -ne $want ]]; then
        fail "$label: exit $rc, want $want ($out)"
    elif [[ -n "$rule" ]] && ! grep -q "$rule" <<< "$out"; then
        fail "$label: $rule not reported ($out)"
    else
        pass "$label"
    fi
}

# Silence: a clean tree is clean.
make_clean "$tmp/clean"
expect "silence fixture passes" 0 "" "$tmp/clean"

# CC-01: missing ledger, and a duplicate unresolved fingerprint.
make_clean "$tmp/no-ledger"; rm "$tmp/no-ledger/.gitbot-fleet/concern-ledger.jsonl"
expect "missing ledger fires FLEET-CC-01" 1 FLEET-CC-01 "$tmp/no-ledger"
make_clean "$tmp/dupe"
cat >> "$tmp/dupe/.gitbot-fleet/concern-ledger.jsonl" <<'EOF'
{"fingerprint":"dup-1","class":"FLEET-CC-01","status":"forbidden-403","attempts":1}
{"fingerprint":"dup-1","class":"FLEET-CC-01","status":"tried","attempts":2}
EOF
expect "403-and-forget duplicate fires FLEET-CC-01" 1 FLEET-CC-01 "$tmp/dupe"
# A malformed ledger is could-not-check (2), never a pass.
make_clean "$tmp/bad-ledger"
echo 'not json, no fingerprint' >> "$tmp/bad-ledger/.gitbot-fleet/concern-ledger.jsonl"
expect "malformed ledger is exit 2" 2 "" "$tmp/bad-ledger"

# CC-02: tag pin, and a SHA pin absent from actions.lock.
make_clean "$tmp/tag-pin"
sed -i 's/@0123456789abcdef0123456789abcdef01234567/@v1/' "$tmp/tag-pin/.github/workflows/ci.yml"
expect "tag pin fires FLEET-CC-02" 1 FLEET-CC-02 "$tmp/tag-pin"
make_clean "$tmp/lock-drift"
printf '%s\n' "ffffffffffffffffffffffffffffffffffffffff" > "$tmp/lock-drift/.github/workflows/actions.lock"
expect "pin absent from actions.lock fires FLEET-CC-02" 1 FLEET-CC-02 "$tmp/lock-drift"

# CC-03: secrets: inherit.
make_clean "$tmp/inherit"
printf '    secrets: inherit\n' >> "$tmp/inherit/.github/workflows/ci.yml"
expect "secrets: inherit fires FLEET-CC-03" 1 FLEET-CC-03 "$tmp/inherit"

# CC-04: Proven shell gate, and Proven continue-on-error.
make_clean "$tmp/proven-shell"
sed -i 's|bash scripts/proven-lock-gate.sh|echo proven ok|' "$tmp/proven-shell/.github/workflows/ci.yml"
# The hypatia step still has a real run; isolate the proven job.
cat > "$tmp/proven-shell/.github/workflows/ci.yml" <<EOF
name: CI
on: [pull_request]
jobs:
  proven:
    runs-on: ubuntu-24.04
    steps:
      - run: echo proven ok
EOF
expect "Proven shell fires FLEET-CC-04" 1 FLEET-CC-04 "$tmp/proven-shell"
make_clean "$tmp/proven-coe"
printf '    continue-on-error: true\n' >> "$tmp/proven-coe/.github/workflows/ci.yml"
expect "Proven continue-on-error fires FLEET-CC-04" 1 FLEET-CC-04 "$tmp/proven-coe"

# CC-05: secret scanner from the wrong organisation.
make_clean "$tmp/wrong-org"
sed -i 's|hyperpolymath/proven-cicd-and-workflows|someone-else/proven-cicd-and-workflows|' \
    "$tmp/wrong-org/.github/workflows/ci.yml"
expect "wrong-org secret scanner fires FLEET-CC-05" 1 FLEET-CC-05 "$tmp/wrong-org"

# CC-06: Hypatia fallback masking a crash.
make_clean "$tmp/hypatia-fallback"
sed -i 's#hypatia-scan --severity=high#hypatia-scan --severity=high || true#' \
    "$tmp/hypatia-fallback/.github/workflows/ci.yml"
expect "Hypatia || true fallback fires FLEET-CC-06" 1 FLEET-CC-06 "$tmp/hypatia-fallback"

# Could-not-check stays distinct from clean.
expect "missing tree is exit 2" 2 "" "$tmp/does-not-exist"

if [[ $failures -gt 0 ]]; then
    printf '%d failure(s)\n' "$failures" >&2
    exit 1
fi
echo "all copilot concern-class checks passed"
