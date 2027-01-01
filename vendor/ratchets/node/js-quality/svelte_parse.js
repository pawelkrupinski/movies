// A .SVELTE FILE'S SYNTAX TREE, through the pinned svelte-eslint-parser (its `<script>` blocks by typescript-eslint's parser, so
// `lang="ts"` parses too): the whole tree (markup handlers included) for the source rules, the scripts' statements as one
// Program for the design gate's facts.
'use strict';

function svelteTree(text) {
  const parser = require('svelte-eslint-parser');
  return parser.parseForESLint(text, { parser: require('typescript-eslint').parser, sourceType: 'module', ecmaVersion: 'latest' }).ast;
}

function scriptProgram(text) {
  const scripts = svelteTree(text).body.filter((node) => node.type === 'SvelteScriptElement');
  return { type: 'Program', sourceType: 'module', body: scripts.flatMap((script) => script.body), loc: { start: { line: 1, column: 0 } } };
}

module.exports = { svelteTree, scriptProgram };
