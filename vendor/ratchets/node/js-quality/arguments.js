// THE COMMAND LINE of the library's node scripts (family_facts.js, family_functions.js, family_clones.js, concept_units.js):
// `--flag VALUE` options and the files named after them.
'use strict';

// `{ at, files }`: `at(flag)` the word after a flag, `files` every word that is no flag nor the value of one of `flags`.
function argumentsOf(argv, flags) {
  const at = (flag) => argv[argv.indexOf(flag) + 1];
  const files = argv.filter((word, n) => !word.startsWith('--') && !flags.includes(argv[n - 1]));
  return { at, files };
}

module.exports = { argumentsOf };
