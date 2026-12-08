// Checks the grammar with the tokenizer VS Code uses: that chosen pieces of
// code get the scopes they should, and that every example and standard
// library file ends with nothing left open (an unclosed string or brace
// would colour the rest of a file wrongly). Run with `npm test`.

const fs = require("fs");
const path = require("path");
const assert = require("assert");
const vsctm = require("vscode-textmate");
const oniguruma = require("vscode-oniguruma");

const repo = path.join(__dirname, "..", "..", "..");
const grammarPath = path.join(__dirname, "..", "syntaxes", "aja.tmLanguage.json");

async function loadGrammar() {
  const wasm = fs.readFileSync(require.resolve("vscode-oniguruma/release/onig.wasm"));
  await oniguruma.loadWASM(wasm.buffer.slice(wasm.byteOffset, wasm.byteOffset + wasm.byteLength));
  const registry = new vsctm.Registry({
    onigLib: Promise.resolve({
      createOnigScanner: (patterns) => new oniguruma.OnigScanner(patterns),
      createOnigString: (s) => new oniguruma.OnigString(s),
    }),
    loadGrammar: async () =>
      vsctm.parseRawGrammar(fs.readFileSync(grammarPath, "utf8"), grammarPath),
  });
  return registry.loadGrammar("source.aja");
}

/** Every token of `text`, as [text, innermost scope, all scopes]. */
function tokenize(grammar, text) {
  let stack = vsctm.INITIAL;
  const tokens = [];
  for (const line of text.split("\n")) {
    const r = grammar.tokenizeLine(line, stack);
    for (const t of r.tokens) {
      const scopes = t.scopes;
      tokens.push([line.slice(t.startIndex, t.endIndex), scopes[scopes.length - 1], scopes]);
    }
    stack = r.ruleStack;
  }
  return { tokens, stack };
}

/** The innermost scope of the first token whose text is `text`. */
function scopeOf(tokens, text, nth = 0) {
  const found = tokens.filter(([t]) => t.trim() === text);
  assert(found.length > nth, `no token ${JSON.stringify(text)}`);
  return found[nth][1];
}

const CASES = [
  [
    "fn low(n: u32) -> u8 { n.wrap_to_u8() }",
    { u32: "support.type.primitive.aja", u8: "support.type.primitive.aja" },
  ],
  [
    'pub fn area(w: int, h: float) -> int { w * h }',
    {
      pub: "storage.modifier.aja",
      fn: "storage.type.function.aja",
      area: "entity.name.function.aja",
      int: "support.type.primitive.aja",
      "->": "keyword.operator.arrow.aja",
    },
  ],
  [
    "struct Point<T> { x: T }",
    { struct: "storage.type.struct.aja", Point: "entity.name.type.aja", T: "entity.name.type.aja" },
  ],
  ['import std::io;', { import: "keyword.control.import.aja", std: "entity.name.namespace.aja" }],
  [
    'let s = "a {p.name} b \\{ c \\n";',
    {
      let: "storage.type.aja",
      "{": "punctuation.section.interpolation.begin.aja",
      name: "variable.other.member.aja",
      "\\{": "constant.character.escape.aja",
      "\\n": "constant.character.escape.aja",
    },
  ],
  // Braces inside an interpolation nest, and the string goes on after it.
  [
    '"x {match o { Some(v) => v, None => 0 }} y"; let z = 1;',
    { match: "keyword.control.aja", Some: "entity.name.type.aja", y: "string.quoted.double.aja", z: "source.aja" },
  ],
  [
    "for i in 0..10 { if i % 2 == 0 { continue; } }",
    {
      for: "keyword.control.aja",
      "0": "constant.numeric.integer.aja",
      "..": "keyword.operator.range.aja",
      "==": "keyword.operator.comparison.aja",
      continue: "keyword.control.aja",
    },
  ],
  [
    "let f = 1.5 + 0xff + 0b1010 + 0o17 + 3.min(9);",
    {
      "1.5": "constant.numeric.float.aja",
      "0xff": "constant.numeric.hex.aja",
      "0b1010": "constant.numeric.binary.aja",
      "0o17": "constant.numeric.octal.aja",
      "3": "constant.numeric.integer.aja",
      min: "entity.name.function.call.aja",
    },
  ],
  [
    'test "adds two numbers" { assert_eq(add(1, 2), 3); }',
    { test: "keyword.other.test.aja", assert_eq: "entity.name.function.call.aja" },
  ],
  ["native fn len(self) -> int;", { native: "storage.modifier.native.aja", self: "variable.language.self.aja" }],
  ["let x = true; // a comment", { true: "constant.language.boolean.aja", "a comment": "comment.line.double-slash.aja" }],
  ["println(x?);", { println: "support.function.builtin.aja", "?": "keyword.operator.try.aja" }],
  [
    "let m = x & 0xff | y << 8 >> 2;",
    {
      "&": "keyword.operator.bitwise.aja",
      "|": "keyword.operator.bitwise.aja",
      "<<": "keyword.operator.bitwise.shift.aja",
      ">>": "keyword.operator.bitwise.shift.aja",
    },
  ],
  ["let f = a ^ ~b;", { "^": "keyword.operator.bitwise.aja", "~": "keyword.operator.bitwise.aja" }],
  ["if a && b || !c {}", { "&&": "keyword.operator.logical.aja", "||": "keyword.operator.logical.aja" }],
  // `test` is only a keyword before a test's name.
  ["let test = 1;", { test: "source.aja" }],
];

function aja(dir, out = []) {
  for (const entry of fs.readdirSync(dir, { withFileTypes: true })) {
    const p = path.join(dir, entry.name);
    if (entry.isDirectory()) aja(p, out);
    else if (entry.name.endsWith(".aja")) out.push(p);
  }
  return out;
}

(async () => {
  const grammar = await loadGrammar();
  let failed = 0;
  for (const [code, expected] of CASES) {
    const { tokens } = tokenize(grammar, code);
    for (const [text, scope] of Object.entries(expected)) {
      try {
        assert.strictEqual(scopeOf(tokens, text), scope);
      } catch (e) {
        failed++;
        console.error(`FAIL ${JSON.stringify(code)}: ${JSON.stringify(text)}: ${e.message}`);
      }
    }
  }
  const files = [
    ...aja(path.join(repo, "examples")),
    ...aja(path.join(repo, "crates", "frontend", "src")),
  ];
  for (const file of files) {
    const { stack } = tokenize(grammar, fs.readFileSync(file, "utf8"));
    // Only the grammar's own rule is open at the end of a well-formed file.
    if (stack.depth !== 1) {
      failed++;
      console.error(`FAIL ${path.relative(repo, file)}: ends with ${stack.depth - 1} scopes open`);
    }
  }
  console.log(`${CASES.length} cases, ${files.length} files: ${failed ? `${failed} failed` : "ok"}`);
  process.exit(failed ? 1 : 0);
})();
