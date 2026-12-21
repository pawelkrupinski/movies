// THE TYPES OF THE JS/TS/SVELTE, read for the family measure (python/ratchets/family_js.py, families.py): each file's types with
// what the measure reads of them and its tokens, as JSON `{ "<file>": { "types": [...], "tokens": [[text, line], ...] } }`.
//
//   node family_facts.js --dialect estree|typescript --root DIR --out FILE.json FILE...
//
// Two readers, each the rules of a consumer that measured families before the library did:
//   estree     family_estree.js: the ESLint parsers' estree; an interface declaring a method, an abstract class and an
//              object literal typed as one; parents and wrapped types as WRITTEN (family_js.py resolves them by name)
//   typescript  family_typescript.js: the TypeScript compiler API, .svelte script blocks too; interfaces, object types,
//              classes with a throw-only method; ids with their scope, parents and wrapped types already RESOLVED
// A file that does not parse is said on stderr and left out (the estree consumer's reader; the TypeScript one reads any text).
'use strict';

const fs = require('node:fs');
const path = require('node:path');

const readers = {
  estree: (root, files) => {
    const { parse } = require('./facts');
    const { typesOf } = require('./family_estree');
    const parsers = { espree: require('espree'), typescript: require('@typescript-eslint/typescript-estree') };
    const read = {};
    for (const file of files) {
      try {
        const found = typesOf(file, parse(file, fs.readFileSync(path.join(root, file), 'utf8'), parsers, { tokens: true }));
        read[file] = { types: found.types, tokens: found.tokens };
      } catch (error) {
        process.stderr.write(`family_facts: ${file}: not read (${String(error.message || error).split('\n')[0]})\n`);
      }
    }
    return read;
  },
  typescript: (root, files) => {
    const { typesOf, resolved } = require('./family_typescript');
    const found = files.map((file) => ({ file, ...typesOf(file, fs.readFileSync(path.join(root, file), 'utf8')) }));
    const types = resolved(found.flatMap((f) => f.types)).map(({ imports, ...type }) => type);
    return Object.fromEntries(found.map((f) => [f.file, { types: types.filter((t) => t.path === f.file), tokens: f.types.length ? f.tokens : [] }]));
  },
};

function main(argv) {
  const at = (flag) => argv[argv.indexOf(flag) + 1];
  const reader = readers[at('--dialect')];
  if (!reader) throw new Error(`--dialect: one of ${Object.keys(readers).join(', ')}`);
  const flags = ['--dialect', '--root', '--out'];
  const files = argv.filter((word, n) => !word.startsWith('--') && !flags.includes(argv[n - 1]));
  fs.writeFileSync(at('--out'), JSON.stringify(reader(at('--root'), files)));
}

if (require.main === module) main(process.argv.slice(2));

module.exports = { readers };
