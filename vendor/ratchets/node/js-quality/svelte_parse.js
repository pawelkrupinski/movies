// A .SVELTE FILE'S SYNTAX TREE, through the pinned svelte-eslint-parser (its `<script>` blocks by typescript-eslint's parser, so
// `lang="ts"` parses too): the whole tree (markup handlers included) for the source rules, the scripts' statements as one
// Program for the design gate's facts, an instance script's statements marked `perInstance`: what they declare lives in each
// component instance, only a module script's (`<script module>`, `<script context="module">`) in the module.
'use strict';

function svelteTree(text) {
  const parser = require('svelte-eslint-parser');
  return parser.parseForESLint(text, { parser: require('typescript-eslint').parser, sourceType: 'module', ecmaVersion: 'latest' }).ast;
}

const isModuleScript = (script) => script.startTag.attributes.some((attribute) => attribute.type === 'SvelteAttribute'
  && (attribute.key.name === 'module' || (attribute.key.name === 'context' && attribute.value.some((part) => part.value === 'module'))));

function statementsOf(script) {
  if (!isModuleScript(script)) script.body.forEach((statement) => Object.assign(statement, { perInstance: true }));
  return script.body;
}

function scriptProgram(text) {
  const scripts = svelteTree(text).body.filter((node) => node.type === 'SvelteScriptElement');
  return { type: 'Program', sourceType: 'module', body: scripts.flatMap(statementsOf), loc: { start: { line: 1, column: 0 } } };
}

module.exports = { svelteTree, scriptProgram };
