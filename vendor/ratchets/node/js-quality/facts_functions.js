// THE FUNCTIONS (the `mixed` rule's inputs, model.Function): every named function -- a declaration, a function bound
// to a name, a method, a property's function -- qualified by the classes and functions holding it; an anonymous
// callback is folded into the function holding it (one at the top level into `(anonymous)`). Each: the effects its own
// body touches (a name bound by an import of `child_process` / `fs` / `http` counts as that effect where it is used),
// the local modules its own calls go through (resolved against `known`, the files measured), the functions of its own
// module it calls (the `mixed` rule follows them), its cyclomatic complexity; and the module's imports and global calls.
'use strict';

const path = require('node:path');
const {
  children, dotted, isFunction, effectOfModule, moduleSource, effectAt, decisionsAt, loadStatements, isBareCall, boundAt,
} = require('./facts_syntax');
const { dispatchOf } = require('./facts_dispatch');

const Extensions = ['', '.ts', '.js', '.mjs', '.cjs', '.tsx', '/index.ts', '/index.js'];

function resolveLocal(file, source, known) {
  if (typeof source !== 'string' || !source.startsWith('.')) return null;
  const base = path.posix.normalize(path.posix.join(path.posix.dirname(file), source.replace(/\.js$/, '')));
  const withJs = path.posix.normalize(path.posix.join(path.posix.dirname(file), source));
  for (const candidate of [withJs, ...Extensions.map((e) => base + e)]) if (known.has(candidate)) return candidate;
  return null;
}

function importedName(specifier) {
  if (specifier.type === 'ImportSpecifier') return specifier.imported.name || specifier.imported.value;
  return specifier.type === 'ImportDefaultSpecifier' ? 'default' : null;
}

// each binding: [local name, the name it imports (null: the whole module, read by its members)]
const specifierPair = (specifier) => [specifier.local.name, importedName(specifier)];

const isNamedProperty = (p) => p.value && p.value.type === 'Identifier' && p.key && p.key.type === 'Identifier';

function patternPairs(id) {
  if (id.type === 'Identifier') return [[id.name, null]];
  return id.type === 'ObjectPattern' ? id.properties.filter(isNamedProperty).map((p) => [p.value.name, p.key.name]) : [];
}

// [local name, binding] of each pair imported from `source`: { effect } for an effectful node module, { module } for a measured one.
function bindingEntries(file, known, pairs, source) {
  const effect = effectOfModule(source);
  const local = resolveLocal(file, source, known);
  if (!effect && !local) return [];
  return pairs.map(([name, imported]) => [name, effect ? { effect } : { module: local, imported }]);
}

function bindingsIn(file, known, statement) {
  if (statement.type === 'ImportDeclaration') return bindingEntries(file, known, statement.specifiers.map(specifierPair), statement.source.value);
  if (statement.type !== 'VariableDeclaration') return [];
  return statement.declarations.filter((d) => d.init && moduleSource(d.init))
    .flatMap((d) => bindingEntries(file, known, patternPairs(d.id), moduleSource(d.init)));
}

// local name -> { effect } for a binding of an effectful node module, { module } for one of a measured local module
const importBindings = (file, program, known) => new Map(program.body.flatMap((statement) => bindingsIn(file, known, statement)));

const ownName = (node) => (node.id && node.id.type === 'Identifier' ? node.id.name : null);

function keyLabel(key) {
  if (key.type === 'Identifier') return key.name;
  return key.type === 'Literal' ? String(key.value) : null;
}

const memberName = (node, parent) => (parent.value === node && !parent.computed ? keyLabel(parent.key) : null);

// parent type -> the name it gives a function it holds
const NamedBy = new Map([
  ['VariableDeclarator', (node, parent) => (parent.init === node && parent.id.type === 'Identifier' ? parent.id.name : null)],
  ['MethodDefinition', memberName], ['Property', memberName], ['PropertyDefinition', memberName],
  ['AssignmentExpression', (node, parent) => (parent.right === node ? dotted(parent.left) : null)],
]);

function nameOf(node, parent) {
  const own = ownName(node);
  if (own) return own;
  const named = parent && NamedBy.get(parent.type);
  return named ? named(node, parent) : null;
}

// THE GLOBAL CALLS: pages load the shared adapters (network.js, clock.js, ...) as classic scripts, so what one defines at its
// top level is a global every other script calls by its bare name. A bare call of a name nothing in scope declares may be one
// (design_lint.py knows which names the adapters define: the facts only say where a free name is called). A name a function
// declares -- a parameter, a variable, a nested function, a class, a caught error -- or the file's own top level declares
// shadows it.
function patternNames(id, out) {
  if (!id) return out;
  if (id.type === 'Identifier') out.add(id.name);
  else if (id.type === 'ObjectPattern') id.properties.forEach((p) => patternNames(p.type === 'RestElement' ? p.argument : p.value, out));
  else if (id.type === 'ArrayPattern') id.elements.forEach((e) => patternNames(e, out));
  else if (id.type === 'RestElement') patternNames(id.argument, out);
  else if (id.type === 'AssignmentPattern') patternNames(id.left, out);
  return out;
}

// The names a function (or the program) declares itself: not those of the functions nested in it, but their own names.
function declaredIn(scope) {
  const out = new Set();
  if (isFunction(scope)) {
    scope.params.forEach((p) => patternNames(p, out));
    if (scope.id && scope.type === 'FunctionExpression') out.add(scope.id.name);
  }
  const visit = (node) => {
    if (node.type === 'VariableDeclaration') node.declarations.forEach((d) => patternNames(d.id, out));
    else if (node.type === 'ClassDeclaration' && node.id) out.add(node.id.name);
    else if (node.type === 'CatchClause') patternNames(node.param, out);
    for (const child of children(node)) {
      if (!isFunction(child)) visit(child);
      else if (child.type === 'FunctionDeclaration' && child.id) out.add(child.id.name);
    }
  };
  // a body-less function (a TypeScript overload signature, an abstract or declared method) declares nothing
  if (scope.type === 'Program' || scope.body) visit(scope.type === 'Program' ? scope : scope.body);
  return out;
}

const freeIn = (scopes, bindings, name) => !bindings.has(name) && !scopes.some((s) => s.has(name));

// The top-level function names of a CLASSIC script (no import or export): what a page's other scripts call as globals.
function classicGlobals(program) {
  if (program.body.some((s) => /^(Import|Export)/.test(s.type))) return [];
  return program.body.filter((s) => s.type === 'FunctionDeclaration' && s.id).map((s) => s.id.name);
}

// How often each free name is called as the module loads (outside any function but an immediately called one): design_lint.py
// counts those of the adapters' globals as import-io.
function globalCallsAtLoad(program, bindings) {
  const found = {};
  const visit = (node, parent, scopes) => {
    let inner = scopes;
    if (isFunction(node)) {
      const iife = parent && parent.type === 'CallExpression' && parent.callee === node;
      if (!iife) return;
      inner = [...scopes, declaredIn(node)];
    }
    if (isBareCall(node, parent) && freeIn(inner, bindings, node.name)) found[node.name] = (found[node.name] || 0) + 1;
    for (const child of children(node)) visit(child, node, inner);
  };
  const top = [declaredIn(program)];
  for (const statement of loadStatements(program)) visit(statement, null, top);
  return found;
}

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

const newRecord = (name, line) => ({
  name, line, effects: {}, calls: new Set(), importCalls: new Set(), globalCalls: new Set(), local: [], cyclomatic: 1, dispatch: [],
});

function recordIn(records, name, line) {
  if (!records.has(name)) records.set(name, newRecord(name, line));
  return records.get(name);
}

const isThisMethodCall = (callee) => callee.type === 'MemberExpression' && !callee.computed
  && callee.object.type === 'ThisExpression' && callee.property.type === 'Identifier';

// a call that may name a function of this module, as the qualified names it may resolve to, nearest first: a bare
// `f()` the functions nested in its enclosing ones, then the module's; `this.m()` its class's method
function localCandidates(node, fns, cls, bindings) {
  if (node.type !== 'CallExpression') return null;
  const callee = node.callee;
  if (callee.type === 'Identifier' && !bindings.has(callee.name)) return [...fns.map((f) => `${f}.${callee.name}`).reverse(), callee.name];
  return isThisMethodCall(callee) && cls ? [`${cls}.${callee.property.name}`] : null;
}

// A visit's position (a FRAME): `scope` the names holding the node, `here` the record of the function holding it (null at the
// top level), `fns` the qualified function names holding it, `cls` its class, `scopes` the names each scope around it declares.
// The frame a function node opens.
function enterFunction(node, parent, frame, { bindings, records }) {
  const scopes = [...frame.scopes, declaredIn(node)];
  const name = nameOf(node, parent);
  if (!name) return { ...frame, scopes, here: frame.here || recordIn(records, '(anonymous)', node.loc.start.line) };
  const scope = [...frame.scope, name];
  const named = scope.join('.');
  const first = !records.has(named);
  const here = recordIn(records, named, node.loc.start.line);
  // a name written twice is no one function: no dispatch to claim
  here.dispatch = first ? dispatchOf(node, bindings, (free) => freeIn(scopes, bindings, free)) : [];
  return { scope, here, fns: [...frame.fns, named], cls: frame.cls, scopes };
}

function enterClass(node, frame) {
  const scope = [...frame.scope, node.id.name];
  return { ...frame, scope, cls: scope.join('.') };
}

function frameFor(node, parent, frame, context) {
  if (isFunction(node)) return enterFunction(node, parent, frame, context);
  return /^Class(Declaration|Expression)$/.test(node.type) && node.id ? enterClass(node, frame) : frame;
}

const effectIn = (node, parent, bound) => (node.type === 'ImportDeclaration' ? null : effectAt(node, parent)) || (bound && bound.effect) || null;

function recordCalls(node, parent, frame, bindings) {
  const { here } = frame;
  const imported = importedCall(node, parent, bindings);
  if (imported) here.importCalls.add(imported);
  if (isBareCall(node, parent) && freeIn(frame.scopes, bindings, node.name)) here.globalCalls.add(node.name);
  const local = localCandidates(node, frame.fns, frame.cls, bindings);
  if (local) here.local.push(local);
}

function recordNode(node, parent, frame, bindings) {
  const { here } = frame;
  const bound = boundAt(node, parent, bindings);
  const effect = effectIn(node, parent, bound);
  if (effect) here.effects[effect] = (here.effects[effect] || 0) + 1;
  if (bound && bound.module) here.calls.add(bound.module);
  recordCalls(node, parent, frame, bindings);
  here.cyclomatic += decisionsAt(node);
}

function visitFunctions(node, parent, frame, context) {
  const inner = frameFor(node, parent, frame, context);
  if (inner.here) recordNode(node, parent, inner, context.bindings);
  for (const child of children(node)) visitFunctions(child, node, inner, context);
}

const sorted = (set) => [...set].sort();

const resolvedLocals = (record, records) => sorted(new Set(record.local.map((options) => options.find((o) => records.has(o))).filter(Boolean)));

const recordFacts = (r, records) => ({
  name: r.name, line: r.line, effects: r.effects, calls: sorted(r.calls), importCalls: sorted(r.importCalls), globalCalls: sorted(r.globalCalls),
  localCalls: resolvedLocals(r, records), cyclomatic: r.cyclomatic, dispatch: r.dispatch,
});

function functionFacts(file, program, known) {
  const records = new Map();
  const context = { bindings: importBindings(file, program, known), records };
  visitFunctions(program, null, { scope: [], here: null, fns: [], cls: null, scopes: [declaredIn(program)] }, context);
  return [...records.values()].map((r) => recordFacts(r, records));
}

// `object.member` read: the member's name, for a whole-module binding read by its members.
const memberRead = (node, parent) => (parent && parent.type === 'MemberExpression' && parent.object === node && !parent.computed ? parent.property.name : null);

// [module, name] of one identifier read through an import of a measured local module, or null.
function referenceOf(node, parent, bindings) {
  const bound = boundAt(node, parent, bindings);
  if (!bound || !bound.module) return null;
  const name = bound.imported || memberRead(node, parent);
  return name ? [bound.module, name] : null;
}

// [module, name] of every name read through an import of a measured local module (a whole module's by its members):
// the split credit's evidence (splits.py).
function moduleReferences(file, program, known) {
  const bindings = importBindings(file, program, known);
  const found = new Set();
  const visit = (node, parent) => {
    const reference = referenceOf(node, parent, bindings);
    if (reference) found.add(JSON.stringify(reference));
    for (const child of children(node)) visit(child, node);
  };
  visit(program, null);
  return [...found].sort().map((pair) => JSON.parse(pair));
}

module.exports = { importBindings, classicGlobals, globalCallsAtLoad, functionFacts, moduleReferences };
