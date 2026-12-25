// SPDX-License-Identifier: MPL-2.0
// SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell <j.d.a.jewell@open.ac.uk>
//
// a2ml-census.js — the value census behind fix-a2ml-via-kyx.sh's "no
// information is lost" gate. Runs under Bun, zero dependencies.
//
//   bun a2ml-census.js check SOURCE.a2ml AST.json
//
// AST.json is `bun deed_lint.js --ast-json OUT.deed` (standards). Every
// non-empty scalar VALUE in the A2ML source (strings, numbers, booleans, dates)
// must appear as a value in the deed at least as many times as in the source
// (a multiset check, so a field collapsed into another is caught). Keys and
// table names are not values (a mapping spec renames them), and comments are not values (kyX's own
// drop report covers those). Prints one JSON object
//   {"source_values": N, "missing": [value, ...],
//    "short": [{"value", "source": count, "deed": count}, ...]}
// and exits 0 when nothing is missing, 1 when something is, 2 on a usage or
// parse error. It is a NECESSARY condition for losslessness, checked
// independently of kyX: it errs towards reporting loss (a value a spec
// legitimately rewrites shows as missing), never towards hiding it.
//
// This is a verifier, not a converter: it never writes a deed.

import { readFileSync } from "node:fs";

function fail(msg) {
  process.stderr.write(`a2ml-census: ${msg}\n`);
  process.exit(2);
}

// --- A2ML (the retired TOML-like record dialect) value lexer --------------
// State is one small object so each lexing rule is a named helper of low
// complexity: { s: normalized text, i: offset, line: 1-based, out: values }.

const ESCAPES = { n: "\n", t: "\t", r: "\r", '"': '"', "\\": "\\", b: "\b", f: "\f" };
const HEX = /^[0-9A-Fa-f]+$/;

const peek = (L) => L.s[L.i];
const err = (L, m) => fail(`A2ML line ${L.line}: ${m}`);

function skipToEol(L) {
  while (L.i < L.s.length && peek(L) !== "\n") {
    L.i++;
  }
}

function skipWs(L, newlines) {
  for (;;) {
    const c = peek(L);
    if (c === " " || c === "\t") {
      L.i++;
    } else if (newlines && c === "\n") {
      L.i++;
      L.line++;
    } else if (c === "#") {
      skipToEol(L);
    } else {
      return;
    }
  }
}

// \u (4 hex digits) or \U (8), after the letter: one Unicode scalar value.
function unicodeEscape(L, e) {
  const n = e === "u" ? 4 : 8;
  const hex = L.s.slice(L.i, L.i + n);
  if (!HEX.test(hex) || hex.length !== n) {
    err(L, String.raw`bad \u escape`);
  }
  const cp = Number.parseInt(hex, 16);
  if (cp > 0x10ffff || (cp >= 0xd800 && cp <= 0xdfff)) {
    err(L, String.raw`\u escape is not a Unicode scalar value`);
  }
  L.i += n;
  return String.fromCodePoint(cp);
}

// One escape, after its backslash; the same rules in "..." and """...""".
function escape(L) {
  const e = L.s[L.i++];
  if (e in ESCAPES) {
    return ESCAPES[e];
  }
  if (e === "u" || e === "U") {
    return unicodeEscape(L, e);
  }
  return err(L, `bad escape \\${e}`);
}

// After the opening quote of a "..." string.
function basic(L) {
  let v = "";
  for (;;) {
    const c = L.s[L.i++];
    if (c === undefined || c === "\n") {
      err(L, "unterminated string");
    }
    if (c === '"') {
      return v;
    }
    v += c === "\\" ? escape(L) : c;
  }
}

// After a backslash in """...""": a line-ending backslash is the last
// non-whitespace character on its line (TOML 1.0), so spaces or tabs may
// follow it before the break. If so, trim the padding, the break and the next
// indent and return true; otherwise leave the position alone and return false.
function lineContinuation(L) {
  let j = L.i;
  while (L.s[j] === " " || L.s[j] === "\t") {
    j++;
  }
  if (L.s[j] !== "\n") {
    return false;
  }
  L.i = j;
  while (peek(L) === "\n" || peek(L) === " " || peek(L) === "\t") {
    if (peek(L) === "\n") {
      L.line++;
    }
    L.i++;
  }
  return true;
}

// After the opening triple quote; a newline right after it is trimmed.
function multi(L, q) {
  if (peek(L) === "\n") {
    L.i++;
    L.line++;
  }
  let v = "";
  for (;;) {
    if (L.i >= L.s.length) {
      err(L, "unterminated multi-line string");
    }
    if (L.s.startsWith(q + q + q, L.i)) {
      L.i += 3;
      return v;
    }
    const c = L.s[L.i++];
    if (c === "\n") {
      L.line++;
    }
    if (q === '"' && c === "\\") {
      if (!lineContinuation(L)) {
        v += escape(L);
      }
    } else {
      v += c;
    }
  }
}

// 'literal': no escapes, single line.
function literal(L) {
  L.i++;
  const j = L.s.indexOf("'", L.i);
  const nl = L.s.indexOf("\n", L.i);
  if (j < 0 || (nl >= 0 && nl < j)) {
    err(L, "unterminated literal string");
  }
  L.out.push(L.s.slice(L.i, j));
  L.i = j + 1;
}

// Bare scalar: bool, number, date.
function bare(L) {
  let j = L.i;
  while (j < L.s.length && !/[\s,\]}#]/.test(L.s[j])) {
    j++;
  }
  const tok = L.s.slice(L.i, j);
  if (tok === "") {
    err(L, "expected a value");
  }
  L.out.push(tok);
  L.i = j;
}

// An array or inline table: items separated by commas, a trailing comma allowed.
function collection(L, close, newlines, item, what) {
  L.i++;
  for (;;) {
    skipWs(L, newlines);
    if (peek(L) === close) {
      L.i++;
      return;
    }
    item(L);
    skipWs(L, newlines);
    if (peek(L) === ",") {
      L.i++;
      continue;
    }
    if (peek(L) === close) {
      L.i++;
      return;
    }
    err(L, `expected , or ${close} in ${what}`);
  }
}

function value(L) {
  skipWs(L, false);
  const c = peek(L);
  if (L.s.startsWith('"""', L.i)) {
    L.i += 3;
    L.out.push(multi(L, '"'));
  } else if (L.s.startsWith("'''", L.i)) {
    L.i += 3;
    L.out.push(multi(L, "'"));
  } else if (c === '"') {
    L.i++;
    L.out.push(basic(L));
  } else if (c === "'") {
    literal(L);
  } else if (c === "[") {
    collection(L, "]", true, value, "an array");
  } else if (c === "{") {
    collection(L, "}", false, (M) => { key(M); value(M); }, "an inline table");
  } else {
    bare(L);
  }
}

function skipLiteralKey(L) {
  const j = L.s.indexOf("'", L.i + 1);
  if (j < 0) {
    err(L, "bad key");
  }
  L.i = j + 1;
}

// A bare, quoted or dotted key, then '='.
function key(L) {
  skipWs(L, false);
  while (L.i < L.s.length && peek(L) !== "=") {
    const c = peek(L);
    if (c === "\n") {
      err(L, "a key without '='");
    }
    if (c === '"') {
      L.i++;
      basic(L);
    } else if (c === "'") {
      skipLiteralKey(L);
    } else {
      L.i++;
    }
  }
  if (peek(L) !== "=") {
    err(L, "expected '='");
  }
  L.i++;
}

export function a2mlValues(text) {
  const L = { s: text.replaceAll("\r\n", "\n"), i: 0, line: 1, out: [] };
  while (L.i < L.s.length) {
    skipWs(L, true);
    if (L.i >= L.s.length) {
      break;
    }
    if (peek(L) === "[" || peek(L) === "@") {
      // A table header is a name, not a value. An `@directive(...)` line is
      // kyX's drop doctrine's to report (spec §4), so the drop gate covers it.
      skipToEol(L);
      continue;
    }
    key(L);
    value(L);
    skipWs(L, false);
    if (L.i < L.s.length && peek(L) !== "\n") {
      err(L, "trailing content after a value");
    }
  }
  return L.out;
}

// --- deed AST (deed_lint.js --ast-json) value collector -------------------

// Top-level fields kyX writes itself rather than copying from the source. They
// must never satisfy a source value: a source note equal to the canonical name
// would otherwise pass with the field it maps to dropped.
const GENERATED_FIELDS = new Set(["schema-version", "canonical-name", "of-chora", "affirmed", "affirmed-by"]);

export function deedValues(ast) {
  const out = [];
  const node = (n) => {
    if (!Array.isArray(n) || n.length < 2) return;
    const [kind, v] = n;
    if (kind === "list") {
      for (const x of v) {
        node(x);
      }
    } else if (kind === "boolean") {
      out.push(v === "#t" ? "true" : "false");
    } else if (typeof v === "string") {
      out.push(v);
    }
  };
  const items = (xs, top) => {
    for (const it of xs) {
      if (it[0] === "field") {
        if (!(top && GENERATED_FIELDS.has(it[1]))) {
          node(it[2]);
        }
      } else if (it[0] === "clause") {
        items(it[2], false);
      }
    }
  };
  if (!ast || !Array.isArray(ast.items)) fail("AST has no items (is it deed_lint --ast-json output?)");
  items(ast.items, true);
  return out;
}

// A multiset count: how many times each value occurs.
function tally(values) {
  const n = new Map();
  for (const v of values) n.set(v, (n.get(v) ?? 0) + 1);
  return n;
}

export function census(sourceText, ast) {
  const want = a2mlValues(sourceText).filter((v) => v !== "");
  // Counted, not just present: two source fields holding the same value must
  // be two deed values, or a field collapsed into another passes unseen.
  const need = tally(want);
  const have = tally(deedValues(ast));
  const short = [];
  for (const [value, source] of need) {
    const deed = have.get(value) ?? 0;
    if (deed < source) short.push({ value, source, deed });
  }
  return { source_values: want.length, missing: short.map((s) => s.value), short };
}

if (import.meta.main) {
  const [cmd, src, astPath] = process.argv.slice(2);
  if (cmd !== "check" || !src || !astPath) fail("usage: a2ml-census.js check SOURCE.a2ml AST.json");
  let text, ast;
  try { text = readFileSync(src, "utf8"); } catch (e) { fail(`cannot read ${src}: ${e.message}`); }
  try { ast = JSON.parse(readFileSync(astPath, "utf8")); } catch (e) { fail(`cannot read ${astPath}: ${e.message}`); }
  const r = census(text, ast);
  process.stdout.write(JSON.stringify(r) + "\n");
  process.exit(r.missing.length === 0 ? 0 : 1);
}
