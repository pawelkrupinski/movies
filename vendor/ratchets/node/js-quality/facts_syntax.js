// THE SYNTAX READS the extractor's files share (facts.js, facts_functions.js, facts_dispatch.js): the walk over an ESTree, a node's
// dotted name, the effect a node is (a chain's top, `new Date()`, an import of an effectful node module) and the statements that
// run when a module loads.
'use strict';

// A dotted name (with a leading `window.` / `globalThis.` dropped) -> its effect; the first match wins.
const EffectNames = [
  ['clock', ['Date.now', 'performance.now']],
  ['env', ['process.env']],
  ['network', ['fetch', 'XMLHttpRequest', 'WebSocket', 'EventSource', 'navigator.sendBeacon']],
  ['storage', ['localStorage', 'sessionStorage', 'indexedDB', 'document.cookie']],
  ['random', ['Math.random', 'crypto.getRandomValues', 'crypto.randomUUID']],
  ['logging', ['console']],
  ['dom', ['document', 'window', 'navigator', 'location', 'history']],
];
const EffectModules = new Map([['child_process', 'process'], ['fs', 'files'], ['fs/promises', 'files'],
  ['http', 'network'], ['https', 'network'], ['net', 'network']]);
const Skipped = new Set(['parent', 'loc', 'range', 'tokens', 'comments']);
const Definitions = /^(FunctionDeclaration|ClassDeclaration|ImportDeclaration|TSInterfaceDeclaration|TSTypeAliasDeclaration)$/;
const Branches = /^(IfStatement|ConditionalExpression|ForStatement|ForInStatement|ForOfStatement|WhileStatement|DoWhileStatement|CatchClause)$/;

const isFunction = (node) => /Function/.test(node.type) && node.type !== 'TSDeclareFunction';
const isNode = (value) => Boolean(value) && typeof value.type === 'string';

function children(node) {
  const out = [];
  for (const [key, value] of Object.entries(node)) {
    if (Skipped.has(key) || !value || typeof value !== 'object') continue;
    out.push(...(Array.isArray(value) ? value : [value]).filter(isNode));
  }
  return out;
}

// Every node under `node`; `enter(node)` false stops the descent below it.
function walk(node, enter) {
  if (enter(node) === false) return;
  for (const child of children(node)) walk(child, enter);
}

function dotted(node) {
  const parts = [];
  let at = node;
  while (at.type === 'MemberExpression' && !at.computed && at.property.type === 'Identifier') {
    parts.unshift(at.property.name);
    at = at.object;
  }
  if (at.type !== 'Identifier') return null;
  const name = [at.name, ...parts].join('.');
  return name.replace(/^(window|globalThis|self)\.(?=.)/, '');
}

function effectOf(name) {
  for (const [kind, prefixes] of EffectNames) {
    if (prefixes.some((p) => name === p || name.startsWith(`${p}.`))) return kind;
  }
  return null;
}

const moduleSource = (node) => {
  if (node.type === 'ImportDeclaration') return node.source.value;
  const isRequire = node.type === 'CallExpression' && node.callee.type === 'Identifier' && node.callee.name === 'require';
  return isRequire && node.arguments[0] && node.arguments[0].type === 'Literal' ? node.arguments[0].value : null;
};

const effectOfModule = (source) => (typeof source === 'string' ? EffectModules.get(source.replace(/^node:/, '')) || null : null);

const isNewDate = (node) => node.type === 'NewExpression' && node.callee.type === 'Identifier' && node.callee.name === 'Date' && node.arguments.length === 0;
const isMemberPart = (node, parent) => Boolean(parent) && parent.type === 'MemberExpression' && (parent.object === node || parent.property === node);
const isKeyOf = (node, parent) => Boolean(parent) && /Property|MethodDefinition/.test(parent.type) && parent.key === node;

// The effect one node is (null for most): a chain's top, `new Date()`, an import of an effectful node module.
function effectAt(node, parent) {
  const source = moduleSource(node);
  if (typeof source === 'string') return effectOfModule(source);
  if (isNewDate(node)) return 'clock';
  if (node.type !== 'MemberExpression' && node.type !== 'Identifier') return null;
  if (isMemberPart(node, parent) || isKeyOf(node, parent)) return null;
  const name = dotted(node);
  return name ? effectOf(name) : null;
}

function decisionsAt(node) {
  if (Branches.test(node.type)) return 1;
  if (node.type === 'SwitchCase') return node.test ? 1 : 0;
  return node.type === 'LogicalExpression' ? 1 : 0;
}

const declarationOf = (statement) => (/^Export/.test(statement.type) && statement.declaration ? statement.declaration : statement);

// The statements run when a module loads: every top-level one but the definitions (an `export` unwrapped to its declaration).
const loadStatements = (program) => program.body.map(declarationOf).filter((statement) => !Definitions.test(statement.type));

// An identifier read as a name: no property key, member name, import specifier or TypeScript type.
const isReference = (node, parent) => !parent || !(
  (parent.type === 'MemberExpression' && parent.property === node && !parent.computed)
  || (/Property|MethodDefinition/.test(parent.type) && parent.key === node && !parent.computed)
  || /^Import/.test(parent.type) || /^TS/.test(parent.type));

const isBareCall = (node, parent) => node.type === 'Identifier' && parent && parent.type === 'CallExpression' && parent.callee === node;

// What an identifier read as a name is bound to by an import (`{ effect }` or `{ module, imported }`), or null.
const boundAt = (node, parent, bindings) => (node.type === 'Identifier' && isReference(node, parent) ? bindings.get(node.name) : null);

module.exports = {
  children, walk, dotted, isFunction, effectOf, effectOfModule, moduleSource, effectAt, decisionsAt, declarationOf, loadStatements,
  isReference, isBareCall, boundAt,
};
