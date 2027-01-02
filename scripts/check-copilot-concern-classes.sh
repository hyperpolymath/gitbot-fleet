#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath)
#
# check-copilot-concern-classes.sh — teach the fleet the Copilot
# duplicate-concern classes (docs/COPILOT-CONCERN-CLASSES.adoc,
# shared-context/concern-classes.json). Read-only: scans a repository tree,
# writes nothing into it, calls no network.
#
# Usage: check-copilot-concern-classes.sh [--org <expected-org>] [<repo>]
#   --org   organisation the secret scanner must be called from
#           (default: hyperpolymath, the estate default; outsiders override)
#   <repo>  tree to scan (default: .)
#
# Three outcomes, never conflated:
#   0  checked, no findings
#   1  checked, findings (one line each: RULE_ID owner path: message)
#   2  could not check (bad arguments, unreadable tree or ledger)
# Exit 2 is a failure to check, not a pass.
set -uo pipefail

org="hyperpolymath"
repo="."
while [[ $# -gt 0 ]]; do
    case "$1" in
        --org)
            [[ $# -ge 2 && -n "$2" ]] || { echo "could not check: --org needs a value" >&2; exit 2; }
            org="$2"; shift 2 ;;
        --) shift; break ;;
        -*) echo "could not check: unknown option $1" >&2; exit 2 ;;
        *) repo="$1"; shift ;;
    esac
done
[[ $# -eq 0 ]] || { echo "could not check: unexpected arguments: $*" >&2; exit 2; }
[[ -d "$repo" ]] || { echo "could not check: $repo is not a directory" >&2; exit 2; }

findings=0
report() { # rule_id owner path message
    printf '%s %s %s: %s\n' "$1" "$2" "$3" "$4"
    findings=$((findings + 1))
}

workflows="$repo/.github/workflows"
lock="$workflows/actions.lock"
shopt -s nullglob
yamls=("$workflows"/*.yml "$workflows"/*.yaml)

# FLEET-CC-01 (finishingbot): idempotency ledger / dedup. A fingerprint
# recorded more than once while still tried/blocked/forbidden-403, with no
# resolution, is a duplicate concern being retried or reopened. A missing
# ledger is reported too: without it, 403-and-forget is undetectable.
ledger="$repo/.gitbot-fleet/concern-ledger.jsonl"
if [[ ! -f "$ledger" ]]; then
    report FLEET-CC-01 finishingbot ".gitbot-fleet/concern-ledger.jsonl" \
        "concern ledger is missing; tried/blocked/403 attempts leave no record, so duplicate concerns reopen"
else
    if ! awk '
        NF == 0 { next }
        $0 !~ /"fingerprint"[[:space:]]*:/ || $0 !~ /"status"[[:space:]]*:/ { bad = 1 }
        END { exit bad }
    ' "$ledger"; then
        echo "could not check: $ledger has a line without fingerprint/status" >&2
        exit 2
    fi
    dupes="$(sed -n 's/.*"fingerprint"[[:space:]]*:[[:space:]]*"\([^"]*\)".*/\1/p' "$ledger" \
        | sort | uniq -d)"
    while IFS= read -r fp; do
        [[ -n "$fp" ]] || continue
        if grep -F "\"$fp\"" "$ledger" | grep -Eq '"status"[[:space:]]*:[[:space:]]*"(tried|blocked|forbidden-403)"' \
            && ! grep -F "\"$fp\"" "$ledger" | grep -Eq '"status"[[:space:]]*:[[:space:]]*"resolved"'; then
            report FLEET-CC-01 finishingbot ".gitbot-fleet/concern-ledger.jsonl" \
                "fingerprint $fp is recorded repeatedly while tried/blocked/forbidden-403 and never resolved; do not retry or reopen without new evidence"
        fi
    done <<< "$dupes"
fi

for y in "${yamls[@]}"; do
    rel="${y#"$repo"/}"

    # FLEET-CC-03 (cipherbot): secrets: inherit forwards everything.
    if grep -Eq '^[[:space:]]*secrets:[[:space:]]*inherit[[:space:]]*(#.*)?$' "$y"; then
        report FLEET-CC-03 cipherbot "$rel" \
            "secrets: inherit forwards every repository and organisation secret; pass only named secrets the callee declares"
    fi

    # FLEET-CC-02 (seambot): every uses: pin is a full 40-hex commit and,
    # when actions.lock exists, appears in it. Local ./ actions are exempt.
    while IFS= read -r ref; do
        [[ -n "$ref" ]] || continue
        case "$ref" in ./*|docker://*) continue ;; esac
        pin="${ref##*@}"
        if [[ "$ref" != *@* || ! "$pin" =~ ^[0-9a-f]{40}$ ]]; then
            report FLEET-CC-02 seambot "$rel" \
                "uses: $ref is not pinned by a full 40-hex commit; actions.lock cannot hold an invalid pin"
        elif [[ -f "$lock" ]] && ! grep -qF "$pin" "$lock"; then
            report FLEET-CC-02 seambot "$rel" \
                "uses: $ref pin $pin does not appear in .github/workflows/actions.lock; lock and YAML disagree"
        fi
    done < <(sed -n 's/^[[:space:]]*-\{0,1\}[[:space:]]*uses:[[:space:]]*//p' "$y" \
        | sed 's/[[:space:]]*#.*$//; s/^["'\'']//; s/["'\'']$//')

    # FLEET-CC-05 (cipherbot, sillybot triage): secret scanner, wrong org.
    while IFS= read -r ref; do
        [[ "$ref" == *secret-scanner* ]] || continue
        owner="${ref%%/*}"
        if [[ "$owner" != "$org" ]]; then
            report FLEET-CC-05 cipherbot "$rel" \
                "secret scanner called from $owner, not the expected organisation $org; a green scan from the wrong org is not evidence"
        fi
    done < <(sed -n 's/^[[:space:]]*-\{0,1\}[[:space:]]*uses:[[:space:]]*//p' "$y" \
        | sed 's/[[:space:]]*#.*$//; s/^["'\'']//; s/["'\'']$//')

    # FLEET-CC-04 (echidnabot): a Proven gate that is only a shell, or is
    # continue-on-error, reports green without a verdict.
    if grep -Eiq 'proven' "$y"; then
        if grep -Eq '^[[:space:]]*continue-on-error:[[:space:]]*true' "$y"; then
            report FLEET-CC-04 echidnabot "$rel" \
                "Proven gate is continue-on-error; a gate that could not run must fail as not_run, never pass"
        fi
        runs="$(sed -n 's/^[[:space:]]*-\{0,1\}[[:space:]]*run:[[:space:]]*//p' "$y" | grep -Ev '^[[:space:]]*$' || true)"
        if [[ -n "$runs" ]] && ! grep -Evq '^[[:space:]]*(echo|true|exit 0)([[:space:]]|$)' <<< "$runs"; then
            report FLEET-CC-04 echidnabot "$rel" \
                "Proven gate steps only echo/true/exit 0; a missing-runner shell is not a verdict"
        fi
    fi

    # FLEET-CC-06 (panicbot): a Hypatia crash masked by a fallback.
    if grep -Eiq 'hypatia' "$y"; then
        if grep -Eq '^[[:space:]]*continue-on-error:[[:space:]]*true' "$y"; then
            report FLEET-CC-06 panicbot "$rel" \
                "Hypatia job is continue-on-error; a segfault would read as a pass instead of indeterminate"
        fi
        if grep -Eiq 'hypatia[^#]*\|\|[[:space:]]*(true|echo|exit 0)' "$y"; then
            report FLEET-CC-06 panicbot "$rel" \
                "Hypatia invocation has a || fallback; a crash must stay indeterminate, never green"
        fi
    fi
done

if [[ $findings -gt 0 ]]; then
    printf '%d concern-class finding(s)\n' "$findings" >&2
    exit 1
fi
echo "no concern-class findings in $repo"
exit 0
