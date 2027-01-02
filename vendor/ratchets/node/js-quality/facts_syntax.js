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
// module -> its members that only compute: loading or calling one of them is no effect
const PureMembers = new Map([['net', new Set(['isIP', 'isIPv4', 'isIPv6'])]]);
const Skipped = new Set(['parent', 'loc', 'range', 'tokens', 'comments']);
const Definitions = /^(FunctionDeclaration|ClassDeclaration|ImportDeclaration|TSInterfaceDeclaration|TSTypeAliasDeclaration)$/;
const Branches = /^(IfStatement|ConditionalExpression|ForStatement|ForInStatement|ForOfStatement|WhileStatement|DoWhileStatement|CatchClause)$/;

const isFunction = (node) => /Function/.test(node.type) && node.type !== 'TSDeclareFunction';
const isNode = (value) => Boolean(value) && typeof value.type === 'string';

// The nodes held in `node`'s properties (one or an array), those `skipsKey(key)` names left out, only the values `accepts` takes.
function nodesIn(node, skipsKey, accepts) {
  const out = [];
  for (const [key, value] of Object.entries(node)) {
    if (skipsKey(key) || !value || typeof value !== 'object') continue;
    out.push(...(Array.isArray(value) ? value : [value]).filter(accepts));
  }
  return out;
}

const children = (node) => nodesIn(node, (key) => Skipped.has(key), isNode);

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

const pureMembersOf = (source) => (typeof source === 'string' && PureMembers.get(source.replace(/^node:/, ''))) || null;

const isPureMember = (source, name) => Boolean(pureMembersOf(source)?.has(name));

// what a member chain starts at: `a` of `a.b.c`, the `require(..)` of `require('fs').promises`
const memberRoot = (node) => (node.type === 'MemberExpression' ? memberRoot(node.object) : node);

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

// THE IMPORTED CALLS: `<module>#<name>` of a call of a measured local module's function -- a named import or destructured
// require called (`save()`), or a whole module's member (`store.save()`) -- so design_lint.py follows the call into the
// function it names, as it follows a same-file call.
function namedImportCall(node, bindings) {
  const bound = bindings.get(node.name);
  return bound && bound.module && bound.imported && bound.imported !== 'default' ? `${bound.module}#${bound.imported}` : null;
}

function memberImportCall(node, bindings) {
  if (node.computed || node.object.type !== 'Identifier' || node.property.type !== 'Identifier') return null;
  const whole = bindings.get(node.object.name);
  return whole && whole.module && whole.imported === null ? `${whole.module}#${node.property.name}` : null;
}

function importedCall(node, parent, bindings) {
  if (!parent || parent.type !== 'CallExpression' || parent.callee !== node) return null;
  if (node.type === 'Identifier') return namedImportCall(node, bindings);
  return node.type === 'MemberExpression' ? memberImportCall(node, bindings) : null;
}

// The names a binding pattern declares (`x`, `{ a, b: c }`, `[d, ...e]`, `f = 1`), added to `out`.
function patternNames(id, out = new Set()) {
  if (!id) return out;
  if (id.type === 'Identifier') out.add(id.name);
  else if (id.type === 'ObjectPattern') id.properties.forEach((p) => patternNames(p.type === 'RestElement' ? p.argument : p.value, out));
  else if (id.type === 'ArrayPattern') id.elements.forEach((e) => patternNames(e, out));
  else if (id.type === 'RestElement') patternNames(id.argument, out);
  else if (id.type === 'AssignmentPattern') patternNames(id.left, out);
  return out;
}

const isPureRead = (node, parent, source) => Boolean(parent) && parent.type === 'MemberExpression' && parent.object === node
  && !parent.computed && isPureMember(source, parent.property.name);

// Whether every read of `name` (a whole module's binding) is of a pure member, and there is one.
function readsPureOnly(program, name, source) {
  const reads = [];
  const visit = (node, parent) => {
    const declares = parent && parent.type === 'VariableDeclarator' && parent.id === node;
    if (node.type === 'Identifier' && node.name === name && !declares && isReference(node, parent)) reads.push(isPureRead(node, parent, source));
    for (const child of children(node)) visit(child, node);
  };
  visit(program, null);
  return reads.length > 0 && reads.every(Boolean);
}

const isPureSpecifier = (program, specifier, source) => (specifier.type === 'ImportSpecifier'
  ? isPureMember(source, specifier.imported.name || specifier.imported.value)
  : readsPureOnly(program, specifier.local.name, source));

const isPurePattern = (program, id, source) => {
  if (id.type === 'Identifier') return readsPureOnly(program, id.name, source);
  return id.type === 'ObjectPattern' && id.properties.every((p) => p.type === 'Property' && isPureMember(source, p.key.name));
};

function isPureImport(program, node) {
  const source = node.source.value;
  return Boolean(pureMembersOf(source)) && node.specifiers.length > 0 && node.specifiers.every((s) => isPureSpecifier(program, s, source));
}

// The module load `node` makes that takes pure members alone, or null.
function pureLoadAt(program, node) {
  if (node.type === 'ImportDeclaration') return isPureImport(program, node) ? node : null;
  if (node.type === 'VariableDeclarator') {
    const source = node.init && moduleSource(node.init);
    return pureMembersOf(source) && isPurePattern(program, node.id, source) ? node.init : null;
  }
  return node.type === 'MemberExpression' && isPureMember(moduleSource(node.object), node.property.name) ? node.object : null;
}

// Every `import` / `require(..)` of `program` that takes pure members alone: no effect, though its module has effects.
function pureLoads(program) {
  const found = new Set();
  walk(program, (node) => {
    const load = pureLoadAt(program, node);
    if (load) found.add(load);
  });
  return found;
}

module.exports = {
  children, nodesIn, walk, dotted, isFunction, effectOf, effectOfModule, memberRoot, moduleSource, effectAt, decisionsAt, declarationOf, loadStatements,
  isReference, isBareCall, boundAt, importedCall, patternNames, isPureMember, isPureRead, pureLoads,
};
