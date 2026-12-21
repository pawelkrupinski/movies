// THE FUNCTIONS OF THE FILES a family measure found members in (python/ratchets/family_js_run.py), each measured by itself --
// functions.js's rows -- as JSON `[{file, line, name, cognitive, cyclomatic, lines, innerDefs}]`.
//
//   node family_functions.js --root DIR --out FILE.json FILE...
'use strict';

const fs = require('node:fs');
const path = require('node:path');
const { measureFunctions } = require('./functions');

async function main(argv) {
  const at = (flag) => argv[argv.indexOf(flag) + 1];
  const root = at('--root');
  const files = argv.filter((word, n) => !word.startsWith('--') && !['--root', '--out'].includes(argv[n - 1]));
  const texts = new Map(files.map((file) => [file, fs.readFileSync(path.join(root, file), 'utf8')]));
  const { functions, unparsed } = await measureFunctions(root, files, texts);
  for (const { file, why } of unparsed) process.stderr.write(`family_functions: ${file}: not read (${why})\n`);
  fs.writeFileSync(at('--out'), JSON.stringify(functions));
}

if (require.main === module) {
  main(process.argv.slice(2)).catch((error) => {
    process.stderr.write(`family_functions: ${error.stack || error}\n`);
    process.exit(2);
  });
}
