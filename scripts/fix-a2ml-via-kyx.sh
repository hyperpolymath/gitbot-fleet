#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell <j.d.a.jewell@open.ac.uk>
#
# fix-a2ml-via-kyx.sh — convert a repository's retired .a2ml files with kyX,
# or fail loudly. Owner directive 2026-11-17: rid the estate of A2ML,
# opportunistically, when a bot sees it as a priority-1 task (rhodibot
# `rhodibot.no-a2ml` / RSR-A2ML-001).
#
# Conversion is kyX's front end and nothing else (D313): this script NEVER
# hand-converts, never guesses a field, and never edits a deed. For each
# tracked .a2ml it either
#
#   * converts it: kyX translates it under the standards mapping spec, and the
#     output must pass every gate below; the deed is staged, the .a2ml is
#     staged for deletion, and a PR body is written; or
#   * refuses it, with every reason, and writes a P1 issue body. Nothing in the
#     tree changes for a refused file.
#
# The gates, all of them, for every converted file:
#   1. kyX exits 0. kyX is fail-closed: a table, field or value shape its
#      mapping spec does not list is refused with its line (exit 1).
#   2. kyX drops nothing. kyX reports what spec §4 lets it drop (empty values,
#      comment lines, @directives) on stderr; any such line is information
#      that does not reach the deed, so it is a refusal. A2ML_ACCEPT_SPEC_DROPS=1
#      accepts drops the spec sanctions and lists each in the PR body instead
#      (an owner decision, off by default).
#   3. The deed parses under the canon grammar: standards
#      `deed_lint.js --ecosystem --root <repo>` (deed.abnf + ecosystem.abnf).
#      A .k9/.k9.ncl output, when a kyX front end emits one, must pass
#      standards `k9-validate.sh --strict` (K9_VALIDATE); none does today.
#   4. No value is lost: scripts/lib/a2ml-census.js checks that every non-empty
#      scalar value in the source appears in the deed (deed_lint --ast-json).
#      Independent of kyX, and conservative: a value a spec rewrites reads as
#      lost, so the error is always towards refusing.
#
# kyX translates ECOSYSTEM.a2ml only (metadatastician/kyx README, "Status");
# every other family is refused here as "no kyX front end", with the mapping
# spec that will decide it when there is one. An ECOSYSTEM.a2ml is converted
# only at a canonical location (.machine_readable/descriptiles/, 6a2/, or the
# retired direct .machine_readable/ layout), into
# .machine_readable/descriptiles/ECOSYSTEM.deed, and only when the repository
# has exactly one chora deed: kyX reads the id from it and never mints one.
#
# Writes in the repository: only the staged deed and the staged deletion of
# the .a2ml it replaces. Never commits, never pushes, never opens anything:
# the caller opens a PR on a branch (never the default branch) and the P1
# issue. Report files go to A2ML_REPORT_DIR (default: a fresh temp directory,
# printed), never into the tree:
#   a2ml-report.json    {converted: [...], refused: [...], ...}
#   a2ml-pr.md          when something was converted
#   a2ml-p1-issue.md    when something was refused (fingerprinted, so a caller
#                       can find an open issue for the same refusal)
#
# Environment (needed only when a file is routed to kyX):
#   KYX               path to kyX's built Bun module (_build/kyx/kyx.bun.js)
#   KYX_COMMIT        the 40-hex kyX commit it was built from (recorded)
#   DEED_LINT         path to standards 1-formats/deed/tools/deed_lint.js
#   STANDARDS_COMMIT  the 40-hex standards commit DEED_LINT is from (recorded)
#   AFFIRMED          YYYY-MM-DD for :affirmed (default: today, UTC)
#   K9_VALIDATE       standards 1-formats/k9/tools/k9-validate.sh (k9 outputs)
#
# Idempotent: a converted file is gone on the next run; a refused one is
# refused again with the same fingerprint.
#
# Exit: 0 no .a2ml left (converted, or none to begin with) · 2 refused and
# nothing converted (P1 issue) · 3 partial: some converted (PR), some refused
# (P1 issue) — a dispatcher must not record 2 or 3 as a clean success · 64
# usage · 69 a file needs kyX and a tool or its provenance is missing · 70
# INCONSISTENT: a rollback failed, so the index and work tree need a human ·
# 73 the report directory is not writable (checked before anything changes).
# Any other non-zero exit after a conversion was staged rolls it back first:
# a conversion stays in the tree only together with the reports describing it.
#
# outcome-predicate: --check
#
# Usage:
#   fix-a2ml-via-kyx.sh <repo-path> [finding.json]
#   fix-a2ml-via-kyx.sh --check <repo-path>     print the number of tracked .a2ml
set -euo pipefail

SELF_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CENSUS="$SELF_DIR/lib/a2ml-census.js"

usage() { sed -n '/^# Usage:/,/^set -euo/p' "$0" | sed '$d; s/^# \{0,1\}//' >&2; exit 64; }
die() { printf 'fix-a2ml-via-kyx: %s\n' "$1" >&2; exit "${2:-2}"; }

# Redact common secret-bearing fragments before including tool output in reports.
redact_lines() {
  sed -E \
    -e 's/([Pp]assword|[Pp]ass|[Ss]ecret|[Tt]oken|[Aa]pi[-_ ]?[Kk]ey|[Aa]uthorization|[Bb]earer)[[:space:]]*[:=][[:space:]]*[^[:space:]]+/\1=[REDACTED]/g' \
    -e 's/(-----BEGIN [A-Z ]*PRIVATE KEY-----).*/\1 [REDACTED]/g' \
    -e 's/(gh[pousr]_[A-Za-z0-9_]+)/[REDACTED_GITHUB_TOKEN]/g'
}

# The tracked .a2ml files, NUL-delimited end to end (a name with a newline in
# it stays one name, and is refused below), sorted, case-insensitive suffix.
a2ml_files() {
  local repo="$1"
  local -a statuses
  if git -C "$repo" ls-files -z | grep -zaiE '\.a2ml$' | LC_ALL=C sort -z; then
    return 0
  else
    statuses=("${PIPESTATUS[@]}")
    [[ "${statuses[0]}" -eq 0 ]] || return "${statuses[0]}"
    [[ "${statuses[1]}" -le 1 ]] || return "${statuses[1]}"
    return "${statuses[2]}"
  fi
}

check_mode=0
if [[ "${1:-}" == "--check" ]]; then check_mode=1; shift; fi
[[ $# -ge 1 && $# -le 2 ]] || usage
REPO="$1"
[[ -d "$REPO" ]] || die "not a directory: $REPO" 64
git -C "$REPO" rev-parse --is-inside-work-tree >/dev/null 2>&1 || die "not a git work tree: $REPO" 64
REPO="$(cd "$REPO" && git rev-parse --show-toplevel)"
REPO="$(cd "$REPO" && pwd -P)"

if [[ "$check_mode" -ne 1 ]]; then
  # Every refusal is recorded with jq, so it is needed before anything is
  # classified, not only on kyX's path: without it there would be no report.
  for tool in jq sha256sum; do
    command -v "$tool" >/dev/null 2>&1 || die "$tool is required to record any outcome; nothing was changed" 69
  done

fi

# Materialize discovery so mapfile cannot hide a producer failure. Keep NULs
# in a file: command substitution cannot preserve them.
discovery="$(mktemp "${TMPDIR:-/tmp}/a2ml-discovery.XXXXXX")"
trap 'rm -f -- "$discovery"' EXIT
a2ml_files "$REPO" > "$discovery" || die "tracked .a2ml discovery failed; nothing was changed" "$?"
mapfile -d '' -t FILES < "$discovery"
rm -f -- "$discovery"
trap - EXIT

if [[ "$check_mode" -eq 1 ]]; then
  printf '%s\n' "${#FILES[@]}"
  exit 0
fi

if [[ "${#FILES[@]}" -eq 0 ]]; then
  echo "fix-a2ml-via-kyx: no .a2ml in $REPO; nothing to do"
  exit 0
fi

# Any ASCII control character (0x01-0x1F, 0x7F; NUL cannot occur in a bash
# string) would reach stderr and the issue body as terminal escape sequences.
has_control_char() { # name
  local LC_ALL=C name="$1"
  [[ "$name" =~ [[:cntrl:]] ]]
}
for f in "${FILES[@]}"; do
  if has_control_char "$f" || [[ "$f" == -* ]]; then
    die "refusing a tracked path with a control character or leading dash: ${f@Q}" 2
  fi
done

REPORT_DIR="${A2ML_REPORT_DIR:-}"
if [[ -z "$REPORT_DIR" ]]; then REPORT_DIR="$(mktemp -d "${TMPDIR:-/tmp}/a2ml-kyx.XXXXXX")"; fi
mkdir -p "$REPORT_DIR"
# Physical paths on both sides: a symlink outside that points inside is inside.
REPORT_DIR="$(cd "$REPORT_DIR" && pwd -P)"
case "$REPORT_DIR/" in
  "$REPO"/*) die "A2ML_REPORT_DIR must be outside the repository" 64 ;;
  *) ;; # outside the repository: fine
esac
for name in a2ml-report.json a2ml-pr.md a2ml-p1-issue.md; do
  if [[ -L "$REPORT_DIR/$name" || ( -e "$REPORT_DIR/$name" && ! -f "$REPORT_DIR/$name" ) ]]; then
    die "$REPORT_DIR/$name exists and is not a regular file; refusing to write through it" 64
  fi
done
# The reports must be writable BEFORE anything is staged: a run that stages a
# conversion and then cannot report it leaves a change nobody was told about.
probe="$(mktemp "$REPORT_DIR/.a2ml-probe.XXXXXX" 2>/dev/null)" \
  || die "cannot write to A2ML_REPORT_DIR $REPORT_DIR; nothing was changed" 73
rm -f -- "$probe"

WORK="$(mktemp -d "${TMPDIR:-/tmp}/a2ml-kyx-work.XXXXXX")"
# Physical path, like A2ML_REPORT_DIR: a work directory inside the repository
# (TMPDIR pointed into it, or through a symlink) would put scratch files in the
# tree being changed. Fail closed before anything else is written.
WORK_REAL="$(cd "$WORK" && pwd -P)" || { rmdir -- "$WORK" 2>/dev/null; die "cannot resolve the work directory; nothing was changed" 73; }
case "$WORK_REAL/" in
  "$REPO"/*) rmdir -- "$WORK" 2>/dev/null; die "TMPDIR resolves inside the repository ($WORK_REAL); nothing was changed" 64 ;;
  *) ;; # outside the repository: fine
esac
STAGED=()        # sources whose conversion is staged in the index
REPORTS_DONE=0   # set once every report is published
CREATED_TARGET=0 # set once THIS run created the target file (never a file that was already there)
SOURCE_REMOVED=0 # set only after git rm succeeds

# Roll back the generated target independently of the source.
undo_target() {
  if [[ -e "$REPO/$TARGET" || -L "$REPO/$TARGET" ]] &&
     { [[ ! -f "$REPO/$TARGET" || -L "$REPO/$TARGET" ]] || ! cmp -s -- "$REPO/$TARGET" "$WORK/ECOSYSTEM.deed"; }; then
    echo "$TARGET was changed after it was generated; left unchanged" >> "$WORK/undo.err"; return 1
  fi
  local entry
  entry="$(git -C "$REPO" ls-files --stage -- "$TARGET" 2>> "$WORK/undo.err")" || return 1
  if [[ -n "$entry" ]]; then
    git -C "$REPO" show ":$TARGET" 2>> "$WORK/undo.err" | cmp -s -- - "$WORK/ECOSYSTEM.deed" \
      || { echo "$TARGET was changed in the index after it was generated; left unchanged" >> "$WORK/undo.err"; return 1; }
  fi
  git -C "$REPO" reset -q -- "$TARGET" 2>> "$WORK/undo.err" || return 1
  rm -f -- "$REPO/$TARGET" 2>> "$WORK/undo.err"
}

# Expect the original entry if git rm failed, or no entry if it succeeded.
undo_source() {
  local src="$1" entry expected="$SOURCE_INDEX"
  [[ "$SOURCE_REMOVED" -ne 1 ]] || expected=
  if ! entry="$(git -C "$REPO" ls-files --stage -- "$src" 2>> "$WORK/undo.err")"; then
    echo "could not verify the index entry for $src; left unchanged" >> "$WORK/undo.err"
    return 1
  fi
  if [[ "$entry" != "$expected" ]]; then
    echo "$src was changed in the index during staging; left unchanged" >> "$WORK/undo.err"
    return 1
  fi
  if [[ "$SOURCE_REMOVED" -eq 1 ]]; then
    git -C "$REPO" reset -q -- "$src" 2>> "$WORK/undo.err" || return 1
  fi
  # A missing source is the expected result of git rm. If it still exists,
  # preserve any edits made since preflight rather than checking over them.
  if [[ -e "$REPO/$src" || -L "$REPO/$src" ]]; then
    git -C "$REPO" diff --quiet -- "$src" 2>> "$WORK/undo.err" || return 1
  fi
  git -C "$REPO" checkout -q -- "$src" 2>> "$WORK/undo.err"
}

undo_stage() { # src
  local src="$1" status failed=0
  local -a paths=("$src")
  undo_source "$src" || failed=1
  if [[ "$CREATED_TARGET" -eq 1 ]]; then
    paths+=("$TARGET")
    undo_target || failed=1
  fi
  [[ "$failed" -eq 0 ]] || return 1
  # The check itself must succeed: a failed `git status` prints nothing, and
  # nothing would read as clean.
  status="$(git -C "$REPO" status --porcelain -- "${paths[@]}" 2>> "$WORK/undo.err")" || return 1
  [[ -z "$status" ]]
}

# A rollback that failed leaves a state this script cannot vouch for. Say so
# loudly, with its own exit code, and do nothing further.
inconsistent() {
  printf 'fix-a2ml-via-kyx: INCONSISTENT: %s. The index and work tree of %s need a human (git status); nothing further was done.\n' "$1" "$REPO" >&2
  [[ -s "$WORK/undo.err" ]] && sed 's/^/fix-a2ml-via-kyx:   /' "$WORK/undo.err" >&2
  exit 70
}

# On any exit before the reports are out, undo what was staged: a conversion
# is only left in the tree together with the PR body that describes it.
# shellcheck disable=SC2317  # invoked by the EXIT trap below
on_exit() {
  local rc=$? src
  trap - EXIT
  if [[ "$REPORTS_DONE" -ne 1 && "${#STAGED[@]}" -gt 0 ]]; then
    for src in "${STAGED[@]}"; do
      if undo_stage "$src"; then
        printf 'fix-a2ml-via-kyx: the run stopped before its reports were written; the staged conversion of %s was rolled back\n' "$src" >&2
      else
        printf 'fix-a2ml-via-kyx: INCONSISTENT: the run stopped before its reports were written, and rolling back %s failed. The index and work tree of %s need a human (git status).\n' "$src" "$REPO" >&2
        [[ ! -s "$WORK/undo.err" ]] || sed 's/^/fix-a2ml-via-kyx:   /' "$WORK/undo.err" >&2
        rc=70
      fi
    done
    [[ "$rc" -ne 0 ]] || rc=1
  fi
  rm -rf "$WORK"
  exit "$rc"
}
trap on_exit EXIT

: > "$WORK/converted.jsonl"
: > "$WORK/refused.jsonl"

# Replace the random work directory with <work> in a file, literally.
scrub() {
  local file="$1" text
  text="$(<"$file")"
  [[ -n "$text" ]] || return 0
  printf '%s\n' "${text//"$WORK"/<work>}" > "$file"
}

refuse() { # path family spec reason...
  local path="$1" family="$2" spec="$3"; shift 3
  jq -nc --arg path "$path" --arg family "$family" --arg spec "$spec" \
    --args '{path:$path, family:$family, spec:(if $spec=="" then null else $spec end), reasons:$ARGS.positional}' \
    -- "$@" >> "$WORK/refused.jsonl"
}

# family <path> -> "family|spec|kyx(0|1)", spec empty when none; the table
# rhodibot's canon/a2ml.rs reports from, so the finding and the fixer agree.
# The delimiter is "|", not a tab: a tab is IFS whitespace, so `read` would
# collapse an empty spec and shift kyx into it.
family_of() {
  local lower name
  lower="$(printf '%s' "$1" | tr '[:upper:]' '[:lower:]')"
  name="${lower##*/}"
  case "$name" in
    ecosystem.a2ml) printf 'ECOSYSTEM|meta-ecosystem-to-repo-deed.adoc|1\n' ;;
    meta.a2ml) printf 'META|meta-ecosystem-to-repo-deed.adoc|0\n' ;;
    state.a2ml) printf 'STATE|state-v1-decision.adoc|0\n' ;;
    agentic.a2ml) printf 'AGENTIC|agentic-neurosym-playbook-to-repo-deed.adoc|0\n' ;;
    neurosym.a2ml) printf 'NEUROSYM|agentic-neurosym-playbook-to-repo-deed.adoc|0\n' ;;
    playbook.a2ml) printf 'PLAYBOOK|agentic-neurosym-playbook-to-repo-deed.adoc|0\n' ;;
    clade.a2ml) printf 'CLADE|clade-to-repo-deed.adoc|0\n' ;;
    0-ai-manifest.a2ml) printf 'AI-MANIFEST|ai-manifest-decision.adoc|0\n' ;;
    anchor.a2ml) printf 'ANCHOR||0\n' ;;
    rsr-profile.a2ml) printf 'RSR-PROFILE||0\n' ;;
    rsr-criteria-v2.a2ml) printf 'RSR-CRITERIA|rsr-criteria-to-praxis-deed.adoc|0\n' ;;
    *)
      if [[ "$lower" == *bot_directives/* ]]; then printf 'BOT-DIRECTIVES||0\n'
      elif [[ "$name" == *file.a2ml && "$lower" == *contractiles/* ]]; then printf 'CONTRACTILE||0\n'
      else printf 'UNMAPPED||0\n'; fi ;;
  esac
}

# Canonical ECOSYSTEM.a2ml sources (anything else is refused, not guessed).
is_canonical_ecosystem() {
  case "$1" in
    .machine_readable/descriptiles/ECOSYSTEM.a2ml|.machine_readable/6a2/ECOSYSTEM.a2ml|.machine_readable/ECOSYSTEM.a2ml) return 0 ;;
    *) return 1 ;;
  esac
}
TARGET=".machine_readable/descriptiles/ECOSYSTEM.deed"

need_tools() {
  local missing=()
  [[ -n "${KYX:-}" && -f "${KYX:-}" ]] || missing+=("KYX (kyX's built kyx.bun.js)")
  [[ "${KYX_COMMIT:-}" =~ ^[0-9a-f]{40}$ ]] || missing+=("KYX_COMMIT (40-hex)")
  [[ -n "${DEED_LINT:-}" && -f "${DEED_LINT:-}" ]] || missing+=("DEED_LINT (standards deed_lint.js)")
  [[ "${STANDARDS_COMMIT:-}" =~ ^[0-9a-f]{40}$ ]] || missing+=("STANDARDS_COMMIT (40-hex)")
  command -v bun >/dev/null 2>&1 || missing+=("bun")
  command -v jq >/dev/null 2>&1 || missing+=("jq")
  if [[ "${#missing[@]}" -gt 0 ]]; then
    printf 'fix-a2ml-via-kyx: a file needs kyX, and these are missing: %s\n' "${missing[*]}" >&2
    printf 'fix-a2ml-via-kyx: nothing was changed; this is an operator error, not the repository'"'"'s\n' >&2
    exit 69
  fi
}

AFFIRMED="${AFFIRMED:-$(date -u +%Y-%m-%d)}"
[[ "$AFFIRMED" =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]] || die "AFFIRMED must be YYYY-MM-DD" 64
ACCEPT_DROPS="${A2ML_ACCEPT_SPEC_DROPS:-0}"
[[ "$ACCEPT_DROPS" == 0 || "$ACCEPT_DROPS" == 1 ]] || die "A2ML_ACCEPT_SPEC_DROPS must be 0 or 1" 64

# Exactly one chora deed at the root (D312), or none to convert against. It is
# taken from the index, not the filesystem: the PR carries only the deed and
# the deletion, so the chora kyX reads must be the committed one.
mapfile -d '' -t choras < <(git -C "$REPO" ls-files -z -- ':(glob)*_chora.deed')

# Why `src` cannot be converted in this work tree right now, or nothing. Asked
# BEFORE kyX runs, so a failed `git add`/`git rm` cannot leave half a change.
preflight() { # src
  local src="$1" dir st
  if [[ -L "$REPO/${choras[0]}" ]]; then
    echo "${choras[0]} is a symlink; kyX must read a regular file with the committed chora deed content."; return
  fi
  # A failed `git status` prints nothing, which would read as clean: check
  # that it ran before reading what it printed. Its stderr is kept apart:
  # a harmless warning (a missing parent directory of an absent target) is
  # not a change, and a real failure is quoted from it.
  st="$(git -C "$REPO" status --porcelain -- "${choras[0]}" 2> "$WORK/status.err")" \
    || { echo "git status could not read ${choras[0]}, so its state is unknown: $(head -c 200 "$WORK/status.err")"; return; }
  if [[ -n "$st" ]]; then
    echo "${choras[0]} has uncommitted changes; kyX must read the committed chora deed the PR will reference."; return
  fi
  if [[ -L "$REPO/$src" ]]; then
    echo "the source is a symlink; kyX must read content Git tracks."; return
  fi
  st="$(git -C "$REPO" status --porcelain -- "$src" 2> "$WORK/status.err")" \
    || { echo "git status could not read the source, so its state is unknown: $(head -c 200 "$WORK/status.err")"; return; }
  if [[ -n "$st" ]]; then
    echo "the source has uncommitted changes; kyX would convert content the PR does not delete."; return
  fi
  st="$(git -C "$REPO" status --porcelain -- "$TARGET" 2> "$WORK/status.err")" \
    || { echo "git status could not read the target, so its state is unknown: $(head -c 200 "$WORK/status.err")"; return; }
  if [[ -n "$st" ]]; then
    echo "$TARGET has uncommitted changes; they must be preserved."; return
  fi
  # Each directory on the way to the target must be absent or a real
  # directory: a symlink would put the deed outside the work tree.
  dir="$REPO"
  for part in .machine_readable descriptiles; do
    dir="$dir/$part"
    if [[ -L "$dir" || ( -e "$dir" && ! -d "$dir" ) ]]; then
      echo "${dir#"$REPO"/} is a symlink or not a directory; the deed is written only inside the work tree."; return
    fi
  done
  if git -C "$REPO" check-ignore -q --no-index -- "$TARGET"; then
    echo "$TARGET is gitignored here, so it could not be staged."; return
  fi
}

# Check both the committed state and the bytes kyX would read.
chora_identity() {
  local deed="$1" status
  [[ -f "$REPO/$deed" && ! -L "$REPO/$deed" ]] || return 1
  status="$(git -C "$REPO" status --porcelain -- "$deed")" || return 1
  [[ -z "$status" ]] || return 1
  git hash-object --no-filters -- "$REPO/$deed"
}

write_target() { # src
  local src="$1"
  local -
  set -o noclobber
  # The redirection must succeed before we claim the path, and we must claim
  # it before the write so rollback can detect a partial file.
  { CREATED_TARGET=1; cat -- "$src" >&3; } 3> "$REPO/$TARGET"
}

eco_sources=()
for f in "${FILES[@]}"; do
  IFS='|' read -r fam spec kyx <<< "$(family_of "$f")"
  if [[ "$kyx" != 1 ]]; then
    if [[ -n "$spec" ]]; then
      refuse "$f" "$fam" "$spec" "kyX has no front end for $fam yet; $spec decides where it goes. Do not hand-convert (D313)."
    else
      refuse "$f" "$fam" "" "no mapping spec decides $fam yet, and kyX has no front end for it. Do not hand-convert (D313)."
    fi
    continue
  fi
  if ! is_canonical_ecosystem "$f"; then
    refuse "$f" "$fam" "$spec" "not at a canonical descriptile location, so it may describe another tree (a template, a vendored copy); kyX needs the chora deed of the tree it describes."
    continue
  fi
  eco_sources+=("$f")
done

if [[ "${#eco_sources[@]}" -gt 1 ]]; then
  for f in "${eco_sources[@]}"; do
    refuse "$f" ECOSYSTEM meta-ecosystem-to-repo-deed.adoc "more than one ECOSYSTEM.a2ml (${eco_sources[*]}) for one $TARGET; which is authoritative is a human decision."
  done
  eco_sources=()
fi

for src in "${eco_sources[@]}"; do
  spec=meta-ecosystem-to-repo-deed.adoc
  if [[ "${#choras[@]}" -ne 1 ]]; then
    refuse "$src" ECOSYSTEM "$spec" "kyX reads :canonical-name and the chora id from the repository's one *_chora.deed and never mints one (U1); found ${#choras[@]}."
    continue
  fi
  if [[ -e "$REPO/$TARGET" || -L "$REPO/$TARGET" ]]; then
    refuse "$src" ECOSYSTEM "$spec" "$TARGET already exists; it is never overwritten. Reconcile the two by hand-review, not by hand-conversion."
    continue
  fi
  blocked="$(preflight "$src")"
  if [[ -n "$blocked" ]]; then
    refuse "$src" ECOSYSTEM "$spec" "$blocked"
    continue
  fi
  # The index, not only the work tree: skip-worktree, sparse-checkout and
  # assume-unchanged entries are tracked but absent or stale on disk.
  indexed="$(git -C "$REPO" ls-files --cached -v -- "$TARGET")" \
    || { refuse "$src" ECOSYSTEM "$spec" "cannot read the index for $TARGET; nothing was changed."; continue; }
  if [[ -n "$indexed" ]]; then
    refuse "$src" ECOSYSTEM "$spec" "$TARGET is already tracked (index entry: ${indexed%% *}), though it may be absent from the work tree (sparse checkout, skip-worktree); it is never overwritten."
    continue
  fi
  if ! SOURCE_INDEX="$(git -C "$REPO" ls-files --stage -- "$src")" || [[ -z "$SOURCE_INDEX" ]]; then
    refuse "$src" ECOSYSTEM "$spec" "could not record the source's index entry before conversion."
    continue
  fi
  need_tools
  out="$WORK/ECOSYSTEM.deed"; rm -f "$out" "$WORK/kyx.err" "$WORK/ast.json"
  chora="${choras[0]}"
  chora_input="$WORK/$chora"
  # Use a private copy so kyX cannot follow a link substituted at the repo path.
  if ! chora_before="$(chora_identity "$chora")" \
      || ! cp -P -- "$REPO/$chora" "$chora_input" \
      || [[ ! -f "$chora_input" || -L "$chora_input" ]] \
      || ! chora_copy="$(git hash-object --no-filters -- "$chora_input")" \
      || [[ "$chora_copy" != "$chora_before" ]]; then
    refuse "$src" ECOSYSTEM "$spec" "$chora changed or could not be read before conversion."
    continue
  fi
  rc=0
  bun "$KYX" a2ml ecosystem "$REPO/$src" --chora "$chora_input" --affirmed "$AFFIRMED" --out "$out" \
    > "$WORK/kyx.out" 2> "$WORK/kyx.err" || rc=$?
  # The work directory is random per run; a reason that names it would give
  # the same refusal a new fingerprint every time, and a duplicate P1 issue.
  scrub "$WORK/kyx.err"
  mapfile -t kyx_err < <(redact_lines < "$WORK/kyx.err")
  if [[ "$rc" -eq 1 ]]; then
    mapfile -t why < <(grep '^kyx: refused: ' "$WORK/kyx.err" | sed 's/^kyx: refused: /kyX refused: /' | redact_lines)
    [[ "${#why[@]}" -gt 0 ]] || why=("kyX refused it (exit 1) without a reason line: ${kyx_err[*]:-}")
    refuse "$src" ECOSYSTEM "$spec" "${why[@]}"
    continue
  elif [[ "$rc" -ne 0 || ! -s "$out" ]]; then
    refuse "$src" ECOSYSTEM "$spec" "kyX failed (exit $rc), so nothing is known about the conversion: ${kyx_err[*]:-no output}"
    continue
  fi
  mapfile -t drops < <(grep '^kyx: dropped' "$WORK/kyx.err" | redact_lines || true)
  if [[ "${#drops[@]}" -gt 0 && "$ACCEPT_DROPS" != 1 ]]; then
    refuse "$src" ECOSYSTEM "$spec" "not lossless: kyX dropped content the deed does not carry (spec §4); A2ML_ACCEPT_SPEC_DROPS is off:" "${drops[@]}"
    continue
  fi
  if ! bun "$DEED_LINT" --ecosystem --root "$REPO" "$out" > "$WORK/lint.out" 2>&1; then
    scrub "$WORK/lint.out"
    mapfile -t lint < <(redact_lines < "$WORK/lint.out")
    refuse "$src" ECOSYSTEM "$spec" "kyX's output does not pass standards deed_lint --ecosystem --root (canon grammar):" "${lint[@]}"
    continue
  fi
  for k9 in "$WORK"/*.k9 "$WORK"/*.k9.ncl; do
    [[ -e "$k9" ]] || continue
    if [[ -z "${K9_VALIDATE:-}" ]] || ! bash "$K9_VALIDATE" --strict "$k9" > "$WORK/k9.out" 2>&1; then
      refuse "$src" ECOSYSTEM "$spec" "a k9 output does not pass standards k9-validate.sh --strict (or K9_VALIDATE is unset)"
      continue 2
    fi
  done
  if ! bun "$DEED_LINT" --ast-json "$out" > "$WORK/ast.json" 2> "$WORK/ast.err"; then
    refuse "$src" ECOSYSTEM "$spec" "deed_lint --ast-json could not read kyX's output: $(scrub "$WORK/ast.err"; redact_lines < "$WORK/ast.err" | head -c 400)"
    continue
  fi
  crc=0
  census_json="$(bun "$CENSUS" check "$REPO/$src" "$WORK/ast.json" 2> "$WORK/census.err")" || crc=$?
  if [[ "$crc" -ne 0 ]]; then
    if [[ "$crc" -eq 1 ]]; then
      mapfile -t lost < <(jq -r '.short[] | "a value occurs \(.source) time(s) in the source, \(.deed) in the deed"' <<< "$census_json")
      refuse "$src" ECOSYSTEM "$spec" "not lossless: the value census found source values the deed carries fewer times than the source:" "${lost[@]}"
    else
      refuse "$src" ECOSYSTEM "$spec" "the value census could not read the source, so losslessness is unproven: $(scrub "$WORK/census.err"; head -c 400 "$WORK/census.err")"
    fi
    continue
  fi
  if ! chora_now="$(chora_identity "$chora")" || [[ "$chora_now" != "$chora_before" ]]; then
    refuse "$src" ECOSYSTEM "$spec" "$chora changed during conversion or could no longer be verified; nothing was staged."
    continue
  fi
  # Every gate passed: stage the deed and the deletion, all or nothing. The
  # preflight makes a failure here unlikely; if one happens anyway, the tree
  # and index are put back (checked) and the file is refused with the reason.
  if ! { mkdir -p "$REPO/$(dirname "$TARGET")" \
      && write_target "$out" \
      && git -C "$REPO" add -- "$TARGET" \
      && git -C "$REPO" rm -q -- "$src" \
      && SOURCE_REMOVED=1; } 2> "$WORK/stage.err"; then
    scrub "$WORK/stage.err"
    undo_stage "$src" \
      || inconsistent "staging the conversion of $src failed ($(head -c 200 "$WORK/stage.err")), and rolling it back failed too"
    refuse "$src" ECOSYSTEM "$spec" "staging the conversion failed and was rolled back: $(head -c 400 "$WORK/stage.err")"
    continue
  fi
  STAGED+=("$src")
  jq -nc --arg source "$src" --arg target "$TARGET" --arg kyx "$KYX_COMMIT" --arg std "$STANDARDS_COMMIT" \
    --arg affirmed "$AFFIRMED" --argjson census "$census_json" --args \
    '{source:$source, target:$target, kyx_commit:$kyx, standards_commit:$std, affirmed:$affirmed,
      values_checked:$census.source_values, spec_drops:$ARGS.positional}' \
    -- "${drops[@]}" >> "$WORK/converted.jsonl"
done

repo_name="$(basename "$REPO")"
jq -n --arg repo "$repo_name" --arg accept "$ACCEPT_DROPS" \
  --slurpfile converted "$WORK/converted.jsonl" --slurpfile refused "$WORK/refused.jsonl" \
  '{repo:$repo, accept_spec_drops:($accept=="1"), converted:$converted, refused:$refused}' \
  > "$WORK/a2ml-report.json"

# Each report is written to a new file in REPORT_DIR and renamed over the old
# one: a rename replaces a link instead of writing through it.
publish() { # source name
  local src="$1" name="$2" tmp
  tmp="$(mktemp "$REPORT_DIR/.$name.XXXXXX")"
  cat -- "$src" > "$tmp"
  mv -fT -- "$tmp" "$REPORT_DIR/$name"
}
publish "$WORK/a2ml-report.json" a2ml-report.json
rm -f -- "$REPORT_DIR/a2ml-pr.md" "$REPORT_DIR/a2ml-p1-issue.md"

n_conv="$(jq '.converted | length' "$REPORT_DIR/a2ml-report.json")"
n_ref="$(jq '.refused | length' "$REPORT_DIR/a2ml-report.json")"

if [[ "$n_conv" -gt 0 ]]; then
  jq -r '
    "## Retire A2ML: kyX conversion\n",
    "A2ML is retired (D99, D269c, D312, D313). Each file below was converted by **kyX** under its standards mapping spec. Nothing was converted by hand.\n",
    "| Source (deleted) | Deed (added) | kyX | standards | values checked |",
    "|---|---|---|---|---|",
    (.converted[] | "| `\(.source)` | `\(.target)` | `\(.kyx_commit[0:12])` | `\(.standards_commit[0:12])` | \(.values_checked) |"),
    "",
    "Gates passed for every file: kyX exit 0 (fail-closed), " + (if .accept_spec_drops then "spec §4 drops accepted by A2ML_ACCEPT_SPEC_DROPS=1 and listed below" else "no content dropped" end) + ", `deed_lint --ecosystem --root` (canon grammar), and the value census (every source value is in the deed, as often as in the source).",
    (if any(.converted[]; (.spec_drops|length) > 0) then ("\nDropped under spec §4:\n" + ([.converted[] | .spec_drops[] | "- " + .] | join("\n"))) else empty end),
    "",
    "Review it like any PR: the deed is owner-facing, and :affirmed records the date of this conversion.\n",
    "_Opened by gitbot-fleet `scripts/fix-a2ml-via-kyx.sh` (opportunistic A2ML retirement)._"
  ' "$REPORT_DIR/a2ml-report.json" > "$WORK/a2ml-pr.md"
  publish "$WORK/a2ml-pr.md" a2ml-pr.md
fi

if [[ "$n_ref" -gt 0 ]]; then
  fp="$(jq -cS '[.refused[] | {path, reasons}]' "$REPORT_DIR/a2ml-report.json" | sha256sum | cut -c1-16)"
  jq -r --arg fp "$fp" '
    "<!-- a2ml-kyx:fingerprint=\($fp) -->",
    "## P1: retired A2ML that kyX cannot convert (\(.refused | length) file(s))\n",
    "A2ML is retired (D99, D269c, D312, D313), and conversion is kyX'"'"'s front end only (D313). These files could not be converted **losslessly by kyX**, so nothing was changed. **Do not hand-convert them.**\n",
    (.refused | group_by(.family)[] |
      "### \(.[0].family)" + (if .[0].spec then " — `1-formats/deed/mappings/\(.[0].spec)`" else " — no mapping spec yet" end) + "\n",
      (.[] | "- `\(.path)`\n  Refusal reasons withheld from published issue body to avoid sensitive data disclosure (reason count: \(.reasons | length))."),
      ""),
    "What unblocks each: a kyX front end for the family (metadatastician/kyx), a mapping spec where there is none, or a fix to the source that kyX names.\n",
    "_Opened by gitbot-fleet `scripts/fix-a2ml-via-kyx.sh`; it will not open a second issue for the same refusal._"
  ' "$REPORT_DIR/a2ml-report.json" > "$WORK/a2ml-p1-issue.md"
  publish "$WORK/a2ml-p1-issue.md" a2ml-p1-issue.md
fi
REPORTS_DONE=1

echo "fix-a2ml-via-kyx: $n_conv converted, $n_ref refused; reports in $REPORT_DIR"
if [[ "$n_ref" -gt 0 ]]; then
  jq -r '.refused[] | "REFUSED\t\(.path)\treasons=\((.reasons|length))"' "$REPORT_DIR/a2ml-report.json" >&2
fi
if [[ "$n_ref" -eq 0 ]]; then exit 0; fi
if [[ "$n_conv" -gt 0 ]]; then exit 3; fi
exit 2
