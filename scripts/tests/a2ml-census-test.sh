#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Unit tests for the value census, independent of kyX and standards.
# Exit: 0 ran, every required outcome observed · 1 ran, wrong outcome (an assertion
# failed) · 2 NO CHECK PERFORMED (missing bun/fixture, harness crash); never 0 or 1.
# Declared defect class: a source value absent from the deed (value loss).
# Fixtures: the specimens below (written at run time: no A2ML file may be
# committed) judged against scripts/tests/corpus/a2ml-kyx/census/*.ast.json
# Usage: bash scripts/tests/a2ml-census-test.sh (Bun only; normally < 5s).
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
command -v bun >/dev/null || { echo 'NOT RUN: needs bun' >&2; exit 2; }
CORPUS="$ROOT/scripts/tests/corpus/a2ml-kyx/census"
for f in deed.ast.json deed-generated.ast.json; do
  [[ -f "$CORPUS/$f" ]] || { echo "NOT RUN: missing fixture $CORPUS/$f" >&2; exit 2; }
done
CENSUS="$ROOT/scripts/lib/a2ml-census.js" CORPUS="$CORPUS" bun run - <<'JS'
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
const { a2mlValues, deedValues, census } = await import(process.env.CENSUS);
let passed = 0, failed = 0;
// An assertion failure is a wrong outcome (exit 1); anything else thrown is a
// harness fault, never blamed on the subject: exit 2 (NO CHECK PERFORMED).
const harnessFault = e => { console.error(`NOT RUN: harness fault: ${e && e.stack || e}`); process.exit(2); };
process.on('uncaughtException', harnessFault);
process.on('unhandledRejection', harnessFault);
function test(name, fn) {
  try { fn(); } catch (e) {
    if (e instanceof assert.AssertionError) { console.log(`FAIL: ${name}\n${e.message}`); failed++; return; }
    throw e;
  }
  console.log(`PASS: ${name}`); passed++;
}
const field = (key, kind, value) => ['field', key, [kind, value]];
const ast = (...items) => ({ items });
const strings = (...values) => ast(...values.map(v => field('renamed', 'string', v)));

const lexCases = [
  ['empty input and comments', '# ignored = "value"\r\n\t\r\n', []],
  ['headers, directives and keys are not values', '[project]\n[[related.projects]]\n@drop("ignored")\n"key=with equals".name = "kept" # ignored\n', ['kept']],
  ['literal strings preserve escapes and comment markers', "a = 'C:\\tmp#file'\nb = '''\nraw\\n\nline'''\n", ['C:\\tmp#file', 'raw\\n\nline']],
  ['CRLF normalizes before multiline parsing', 'a = """\r\nfirst\r\nsecond"""\r\n', ['first\nsecond']],
  ['nested containers collect only values in order', 'a = [{name = "x", nested = [false, 0]}, ["y",], {}]\n', ['x', 'false', '0', 'y']],
  ['bare scalars retain their spelling', 'a = [-1, 1.20, 2026-11-17, true, false]\n', ['-1', '1.20', '2026-11-17', 'true', 'false']],
  ['basic escapes decode', String.raw`a = "\b\t\n\f\r\"\\"`, ['\b\t\n\f\r"\\']],
  ['Unicode scalar boundaries decode', String.raw`a = "\u0000\uD7FF\uE000\U0010FFFF"`, ['\0\uD7FF\uE000\u{10FFFF}']],
  ['continuations trim blank lines and indentation', 'a = """\none \\\n \t\n  two"""', ['one two']],
  ['multiline continuation permits padding after the backslash', 'a = """one\\ \t\r\n  two"""', ['onetwo']],
  ['array comments and literal keys do not contribute values',
    "a = [ # ignored\n  {'key=with#punctuation' = 'kept#literally'},\n  0 # ignored\n]\n", ['kept#literally', '0']],
];
for (const [name, source, expected] of lexCases) test(name, () => assert.deepEqual(a2mlValues(source), expected));

test('AST recursively collects clauses and lists, normalizing booleans', () => {
  assert.deepEqual(deedValues(ast(['clause', 'ignored-name', [
    field('ignored-key', 'list', [['string', 'x'], ['list', [['boolean', '#t'], ['boolean', '#f']]], ['integer', '0']]),
    ['clause', 'nested', [field('id', 'uuid', 'id-value')]],
  ]])), ['x', 'true', 'false', '0', 'id-value']);
});
test('AST names and unknown items cannot satisfy missing values', () => {
  assert.deepEqual(census('a = "needle"', ast(field('needle', 'string', 'other'), ['unknown', 'needle'])), {
    source_values: 1, missing: ['needle'], short: [{ value: 'needle', source: 1, deed: 0 }],
  });
});
test('only empty values are excluded; whitespace-only values are counted', () => {
  // A value that is only spaces or a tab is still a value: a deed that drops
  // it has lost something, so it must show as a shortfall.
  assert.deepEqual(census('a = ["", "  ", "\\t", "x"]', strings('x')), {
    source_values: 3, missing: ['  ', '\t'],
    short: [{value: '  ', source: 1, deed: 0}, {value: '\t', source: 1, deed: 0}],
  });
  assert.deepEqual(census('a = ["", "  ", "\\t", "x"]', strings('x', '  ', '\t')).missing, []);
});
test('nonempty values retain significant whitespace', () => {
  assert.deepEqual(census('a = " x "', strings('x')).missing, [' x ']);
});
test('duplicate deficits report exact counts and stable first-seen order', () => {
  assert.deepEqual(census('a = ["b", "a", "b", "a", "b"]', strings('b', 'a')), {
    source_values: 5, missing: ['b', 'a'], short: [{value: 'b', source: 3, deed: 1}, {value: 'a', source: 2, deed: 1}],
  });
});
test('surplus deed values and reordered fields are permitted', () => {
  assert.deepEqual(census('a = ["x", "x", true, 0]', ast(...strings('extra', 'x', 'x', 'x').items, field('n', 'integer', '0'), field('b', 'boolean', '#t'))), {source_values: 4, missing: [], short: []});
});
test('different source encodings of the same value share a count across deed clauses', () => {
  const source = "a = [\"\\u00e9\", 'é', \"e\\u0301\"]";
  const deed = ast(['clause', 'related', [field('first', 'string', 'é'), field('second', 'string', 'e\u0301')]]);
  // Escapes decode before counting, but canonically equivalent Unicode spellings stay distinct.
  assert.deepEqual(census(source, deed), {
    source_values: 3, missing: ['é'], short: [{ value: 'é', source: 2, deed: 1 }],
  });
});
test('census does not mutate caller AST', () => {
  const input = strings('x'); const before = structuredClone(input);
  census('a = "x"', input); assert.deepEqual(input, before);
});

// Parse failures exit the process: exercise the public CLI in isolated children.
const tmp = mkdtempSync(join(tmpdir(), 'a2ml-census-test-'));
try {
  const source = join(tmp, 'source.a2ml'), deed = join(tmp, 'ast.json');
  const cli = (...args) => {
    const r = spawnSync(process.execPath, [process.env.CENSUS, ...args], {encoding: 'utf8', timeout: 3000});
    assert.equal(r.error, undefined); assert.equal(r.signal, null); return r;
  };
  writeFileSync(deed, JSON.stringify(strings('x')));
  const invalid = [
    ['missing assignment', 'oops\n', /key without '='/],
    ['missing value', 'a =', /expected a value/],
    ['unterminated basic string', 'a = "oops', /unterminated string/],
    ['newline in literal', "a = 'one\ntwo'", /unterminated literal/],
    ['unterminated multiline', 'a = """oops', /unterminated multi-line/],
    ['unknown escape', String.raw`a = "\q"`, /bad escape/],
    ['short Unicode escape', String.raw`a = "\u123"`, /bad \\u escape/],
    ['surrogate escape', String.raw`a = "\uD800"`, /not a Unicode scalar/],
    ['out of range escape', String.raw`a = "\U00110000"`, /not a Unicode scalar/],
    ['missing array comma', 'a = ["x" "y"]', /expected , or \]/],
    ['missing table comma', 'a = {b = "x" c = "y"}', /expected , or }/],
    ['trailing content', 'a = "x" junk', /trailing content/],
    ['line number after CRLF', '# comment\r\na = "oops\r\n', /A2ML line 2/],
    ['line number after a multiline continuation', 'a = """first\\ \t\r\n  second"""\r\nb =\r\n', /A2ML line 3: expected a value/],
  ];
  for (const [name, text, error] of invalid) test(`CLI rejects ${name}`, () => {
    writeFileSync(source, text); const r = cli('check', source, deed);
    assert.equal(r.status, 2); assert.equal(r.stdout, ''); assert.match(r.stderr, error);
  });
  for (const [name, args] of [['no arguments', []], ['wrong command', ['convert', source, deed]], ['missing AST argument', ['check', source]]]) {
    test(`CLI usage: ${name}`, () => { const r = cli(...args); assert.equal(r.status, 2); assert.match(r.stderr, /usage:/); });
  }
  test('CLI unreadable source', () => { const r = cli('check', join(tmp, 'absent'), deed); assert.equal(r.status, 2); assert.match(r.stderr, /cannot read/); });
  writeFileSync(source, 'a = "x"');
  test('CLI invalid JSON', () => { writeFileSync(deed, '{'); const r = cli('check', source, deed); assert.equal(r.status, 2); assert.match(r.stderr, /cannot read/); });
  test('CLI rejects AST without items', () => { writeFileSync(deed, '{}'); const r = cli('check', source, deed); assert.equal(r.status, 2); assert.match(r.stderr, /AST has no items/); });
  for (const [name, values, status, expected] of [
    ['matching values', ['x'], 0, {source_values: 1, missing: [], short: []}],
    ['missing values', [], 1, {source_values: 1, missing: ['x'], short: [{value: 'x', source: 1, deed: 0}]}],
  ]) test(`CLI ${name}: status and JSON`, () => {
    writeFileSync(deed, JSON.stringify(strings(...values))); const r = cli('check', source, deed);
    assert.equal(r.status, status); assert.equal(r.stderr, ''); assert.deepEqual(JSON.parse(r.stdout), expected);
  });
} finally { rmSync(tmp, { recursive: true, force: true }); }
// Committed fixture pair. SILENCE: clean input must not fire (a fire is a harness fault).
// FIRING: a specimen of the declared class must fire (silence is a payload fault).
{
  const specimens = mkdtempSync(join(tmpdir(), 'a2ml-specimens-'));
  process.on('exit', () => rmSync(specimens, { recursive: true, force: true }));
  const specimen = (name, body) => { const p = join(specimens, name); writeFileSync(p, `# SPDX-License-Identifier: MPL-2.0\n${body}`); return p; };
  const silence = specimen('silence.a2ml', 'name = "kept"\n');
  const firing = specimen('fixture-firing.a2ml', 'name = "kept"\nextra = "never mapped"\n');
  const generatedSilence = specimen('generated-silence.a2ml', 'name = "kept"\n');
  const generatedFiring = specimen('generated-firing.a2ml', 'name = "kept"\nnote = "demo"\n');
  const run = src => spawnSync('bun', [process.env.CENSUS, 'check', src, join(process.env.CORPUS, 'deed.ast.json')], { encoding: 'utf8' });
  const quiet = run(silence);
  if (quiet.status !== 0) harnessFault(`silence fixture fired or crashed (status ${quiet.status}): ${quiet.stderr}`);
  console.log('PASS: silence fixture: clean source does not fire'); passed++;
  // Generated deed fields (canonical-name, ...) must not satisfy source values.
  const gen = src => spawnSync('bun', [process.env.CENSUS, 'check', src, join(process.env.CORPUS, 'deed-generated.ast.json')], { encoding: 'utf8' });
  const genQuiet = gen(generatedSilence);
  if (genQuiet.status !== 0) harnessFault(`generated-field silence fixture fired or crashed (status ${genQuiet.status}): ${genQuiet.stderr}`);
  console.log('PASS: generated-field silence fixture: a mapped value does not fire'); passed++;
  test('generated-field firing fixture: a source note equal to the canonical name is NOT satisfied by it', () => {
    const r = gen(generatedFiring);
    assert.equal(r.status, 1); assert.deepEqual(JSON.parse(r.stdout).missing, ['demo']);
  });
  test('firing fixture: value loss is reported (exit 1, missing = ["never mapped"])', () => {
    const r = run(firing);
    assert.equal(r.status, 1); assert.deepEqual(JSON.parse(r.stdout).missing, ['never mapped']);
  });
}
console.log(`a2ml-census-test: ${passed} passed, ${failed} failed`);
if (failed) process.exit(1);
JS
