// CLONE GROUPS of 50+ tokens, found by jscpd over every measured file at once (so a copy across two areas is found
// too). jscpd reports PAIRS of copies; a group is every copy linked through pairs sharing one fragment, as PMD CPD
// (the Scala measure, quality/Clones.scala) reports a group of N copies once. Import and require lines are skipped
// (`--ignore-pattern`), as CPD reads Scala with its imports blanked: two modules importing alike are no clone.
'use strict';

const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { execFileSync } = require('node:child_process');
const { object, list, text, number } = require('./decode');

const MinTokens = 50;

const ImportPatterns = [
  String.raw`import\s[^;]*?from\s*['"][^'"]+['"];?`,
  String.raw`import\s*['"][^'"]+['"];?`,
  String.raw`(const|let|var)\s+[\w{}\s,:]+=\s*require\(['"][^'"]+['"]\)[\w.]*;?`,
];

const ScriptBlock = /(<script\b[^>]*>)([\s\S]*?)<\/script>/g;
const ScriptCopy = /\.script\.(js|ts)$/;

// jscpd has no Svelte format, so a .svelte file is read as its `<script>` blocks: every line outside them blanked (line numbers
// kept), and the language they are written in. Markup is not compared.
function scriptsOf(text) {
  const blank = (part) => part.replace(/[^\n]/g, '');
  let out = '';
  let last = 0;
  let typescript = false;
  for (const match of text.matchAll(ScriptBlock)) {
    const contentStart = match.index + match[1].length;
    out += blank(text.slice(last, contentStart)) + match[2];
    last = contentStart + match[2].length;
    if (/\blang=["']ts["']/.test(match[1])) typescript = true;
  }
  return { text: out + blank(text.slice(last)), extension: typescript ? 'ts' : 'js' };
}

// The file jscpd reads for each measured file: the file itself, or a .svelte file's script copy under `scratch`.
function jscpdInputs(root, files, texts, scratch) {
  return files.map((file) => {
    if (!file.endsWith('.svelte')) return path.join(root, file);
    const { text, extension } = scriptsOf(texts.get(file));
    const copy = path.join(scratch, `${file}.script.${extension}`);
    fs.mkdirSync(path.dirname(copy), { recursive: true });
    fs.writeFileSync(copy, text);
    return copy;
  });
}

// One side of a duplicate in jscpd's report, what copyOf reads of it checked.
function decodeSide(value, what) {
  const side = object(value, what);
  text(side.name, `${what}.name`);
  number(object(side.startLoc, `${what}.startLoc`).line, `${what}.startLoc.line`);
  number(object(side.endLoc, `${what}.endLoc`).line, `${what}.endLoc.line`);
  return side;
}

// The duplicates of jscpd's JSON report (a report naming none holds no such key).
function decodeReport(value) {
  const { duplicates = [] } = object(value, 'jscpd report');
  return list(duplicates, 'jscpd report.duplicates').map((entry, n) => {
    const what = `jscpd report.duplicates[${n}]`;
    const { tokens, firstFile, secondFile } = object(entry, what);
    return { tokens: number(tokens, `${what}.tokens`), firstFile: decodeSide(firstFile, `${what}.firstFile`), secondFile: decodeSide(secondFile, `${what}.secondFile`) };
  });
}

function runJscpd(root, inputs, jscpd, report, minTokens = MinTokens) {
  execFileSync(jscpd, [
    '--min-tokens', String(minTokens), '--min-lines', '1', '--mode', 'mild', '--absolute', '--silent',
    '--format', 'javascript,typescript', '--ignore-pattern', ImportPatterns.join(','),
    '--reporters', 'json', '--output', report, ...inputs,
  ], { cwd: root, stdio: ['ignore', 'ignore', 'pipe'], maxBuffer: 256 * 1024 * 1024 });
  return decodeReport(JSON.parse(fs.readFileSync(path.join(report, 'jscpd-report.json'), 'utf8')));
}

// A copy side as a measured file: a .svelte file's script copy maps back to the .svelte file.
function copyOf(root, scratch, side) {
  const relative = side.name.startsWith(scratch + path.sep)
    ? path.relative(scratch, side.name).replace(ScriptCopy, '')
    : path.relative(root, side.name);
  return { file: relative, start: side.startLoc.line, end: side.endLoc.line };
}

// Union-find over the copies: a pair joins the groups of its two fragments.
function groupPairs(pairs) {
  const parent = new Map();
  const find = (key) => {
    while (parent.get(key) !== key) key = parent.get(key);
    return key;
  };
  const copies = new Map();
  const tokens = new Map();
  for (const pair of pairs) {
    const keys = pair.copies.map((copy) => `${copy.file}:${copy.start}-${copy.end}`);
    keys.forEach((key, index) => {
      if (!parent.has(key)) parent.set(key, key);
      copies.set(key, pair.copies[index]);
    });
    const [a, b] = keys.map(find);
    if (a !== b) parent.set(b, a);
    tokens.set(keys[0], Math.max(tokens.get(keys[0]) || 0, pair.tokens));
  }
  const groups = new Map();
  for (const key of parent.keys()) {
    const top = find(key);
    const group = groups.get(top) || { tokens: 0, copies: [] };
    group.copies.push(copies.get(key));
    group.tokens = Math.max(group.tokens, tokens.get(key) || 0);
    groups.set(top, group);
  }
  return [...groups.values()].map((group) => ({
    ...group,
    lines: Math.max(...group.copies.map((copy) => copy.end - copy.start + 1)),
    copies: group.copies.sort((x, y) => x.file.localeCompare(y.file) || x.start - y.start),
  }));
}

// `texts` (file -> text) is read for the .svelte files only.
function findClones(root, files, texts, jscpd) {
  if (files.length < 1) return [];
  const scratch = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'js-quality-cpd-')));
  const svelte = path.join(scratch, 'svelte');
  try {
    const pairs = runJscpd(root, jscpdInputs(root, files, texts, svelte), jscpd, path.join(scratch, 'report')).map((duplicate) => ({
      tokens: duplicate.tokens,
      copies: [copyOf(root, svelte, duplicate.firstFile), copyOf(root, svelte, duplicate.secondFile)],
    }));
    return groupPairs(pairs).sort((x, y) => y.tokens - x.tokens);
  } finally {
    fs.rmSync(scratch, { recursive: true, force: true });
  }
}

// The clone groups among `named` texts (`name.ts` -> text, the lines outside what is compared blank), runs of `minTokens` or more:
// the family measure reads a family's members at 30 tokens. Each copy names the text it is in.
function findTextClones(named, jscpd, minTokens) {
  if (named.size < 2) return [];
  const scratch = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'js-quality-family-')));
  try {
    const inputs = [...named].map(([name, text]) => {
      const file = path.join(scratch, 'texts', name);
      fs.mkdirSync(path.dirname(file), { recursive: true });
      fs.writeFileSync(file, text);
      return file;
    });
    // A copy beginning past a line's indentation (the tail of a line that differs) is read from the next line: the lines it
    // copies whole are what a family's logic check reads.
    const lines = new Map([...named].map(([name, text]) => [name, text.split('\n')]));
    const side = (s) => {
      const file = path.relative(path.join(scratch, 'texts'), s.name);
      const first = lines.get(file)[s.startLoc.line - 1] || '';
      const midLine = s.startLoc.column > first.length - first.trimStart().length;
      return { file, start: s.startLoc.line + (midLine ? 1 : 0), end: s.endLoc.line };
    };
    const pairs = runJscpd(scratch, inputs, jscpd, path.join(scratch, 'report'), minTokens).map((d) => ({
      tokens: d.tokens,
      copies: [side(d.firstFile), side(d.secondFile)],
    }));
    return groupPairs(pairs);
  } finally {
    fs.rmSync(scratch, { recursive: true, force: true });
  }
}

module.exports = { findClones, findTextClones, groupPairs, scriptsOf, decodeReport, MinTokens };
