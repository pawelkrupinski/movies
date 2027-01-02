// THE CLONE GROUPS AMONG A FAMILY'S MEMBERS, found by jscpd as the typescript consumer's family measure always found them (the `typescript`
// dialect's clone finder; the `estree` one counts tokens in python/ratchets/clone_groups.py):
//
//   node family_clones.js --root DIR --spans FILE.json --out FILE.json
//
// `--spans` lists the members' spans `[{file, start, end}]`; each is compared as a file of its own, the lines of the source outside
// it blanked (a .svelte file read as its script blocks); `--out` lists the groups `[{tokens, copies: [{index, start, end}]}]`, a
// copy naming the span it is in by its place in `--spans`, runs of 30 tokens or more.
'use strict';

const fs = require('node:fs');
const path = require('node:path');
const { argumentsOf } = require('./arguments');
const { object, list, text, number } = require('./decode');
const { findTextClones, scriptsOf } = require('./clones');

const CloneTokens = 30;
const bin = (name) => path.join(process.env.JS_QUALITY_NODE_MODULES || path.join(__dirname, 'node_modules'), '.bin', name);

// The text's lines from `start` to `end`, every other line blank.
const spanned = (text, start, end) => text.split('\n').map((line, n) => (n + 1 >= start && n + 1 <= end ? line : '')).join('\n');

function textOf(root, file) {
  const text = fs.readFileSync(path.join(root, file), 'utf8');
  return file.endsWith('.svelte') ? scriptsOf(text).text : text;
}

function groupsOf(root, spans) {
  const texts = new Map(spans.map((span, index) => [`${index}.ts`, spanned(textOf(root, span.file), span.start, span.end)]));
  return findTextClones(texts, bin('jscpd'), CloneTokens).map((group) => ({
    tokens: group.tokens,
    copies: group.copies.map((copy) => ({ index: Number.parseInt(copy.file, 10), start: copy.start, end: copy.end })),
  }));
}

// The `--spans` file's list, each span checked.
const decodeSpans = (value) => list(value, '--spans').map((span, n) => {
  const { file, start, end } = object(span, `--spans[${n}]`);
  return { file: text(file, `--spans[${n}].file`), start: number(start, `--spans[${n}].start`), end: number(end, `--spans[${n}].end`) };
});

function main(argv) {
  const { at } = argumentsOf(argv, []);
  const spans = decodeSpans(JSON.parse(fs.readFileSync(at('--spans'), 'utf8')));
  fs.writeFileSync(at('--out'), JSON.stringify(groupsOf(at('--root'), spans)));
}

if (require.main === module) main(process.argv.slice(2));

module.exports = { groupsOf, decodeSpans };
