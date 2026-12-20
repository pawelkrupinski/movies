// THE JS/TS EXTRACTOR of the general rule core (scripts/design-rules/, model.py's `Module`): each file's names, the
// effects it touches, the effects run when it is loaded, the module-level state its functions write, its stateful
// and abstract types -- read from the parsers ESLint itself uses (espree for JS, typescript-estree for TS). The
// RULES are not here: design_check.py and js_quality_report.py read these facts, as they read Python's and Scala's.
'use strict';

const path = require('node:path');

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
const AtImport = new Set(['clock', 'process', 'env', 'network', 'storage', 'random', 'files']);
const Mutators = new Set(['push', 'pop', 'shift', 'unshift', 'splice', 'set', 'add', 'delete', 'clear', 'sort', 'reverse', 'fill']);
const Containers = new Set(['ObjectExpression', 'ArrayExpression', 'NewExpression']);
const Skipped = new Set(['parent', 'loc', 'range', 'tokens', 'comments']);
const isFunction = (node) => /Function/.test(node.type) && node.type !== 'TSDeclareFunction';

function children(node) {
  const out = [];
  for (const [key, value] of Object.entries(node)) {
    if (Skipped.has(key) || !value || typeof value !== 'object') continue;
    for (const child of Array.isArray(value) ? value : [value]) if (child && typeof child.type === 'string') out.push(child);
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

// The effect one node is (null for most): a chain's top, `new Date()`, an import of an effectful node module.
function effectAt(node, parent) {
  const source = moduleSource(node);
  if (typeof source === 'string') return EffectModules.get(source.replace(/^node:/, '')) || null;
  if (node.type === 'NewExpression' && node.callee.type === 'Identifier' && node.callee.name === 'Date' && node.arguments.length === 0) return 'clock';
  if (node.type !== 'MemberExpression' && node.type !== 'Identifier') return null;
  if (parent && parent.type === 'MemberExpression' && parent.object === node) return null;
  if (parent && parent.type === 'MemberExpression' && parent.property === node) return null;
  if (parent && /Property|MethodDefinition/.test(parent.type) && parent.key === node) return null;
  const name = dotted(node);
  return name ? effectOf(name) : null;
}

function countEffects(root, { intoFunctions }) {
  const counts = {};
  const visit = (node, parent) => {
    const kind = effectAt(node, parent);
    if (kind) counts[kind] = (counts[kind] || 0) + 1;
    const isIife = parent && parent.type === 'CallExpression' && parent.callee === node;
    if (isFunction(node) && !intoFunctions && !isIife) return;
    for (const child of children(node)) visit(child, node);
  };
  visit(root, null);
  return counts;
}

const Definitions = /^(FunctionDeclaration|ClassDeclaration|ImportDeclaration|TSInterfaceDeclaration|TSTypeAliasDeclaration)$/;

function importIo(program) {
  let count = 0;
  for (const statement of program.body) {
    const inner = /^Export/.test(statement.type) && statement.declaration ? statement.declaration : statement;
    if (Definitions.test(inner.type)) continue;
    const counts = countEffects(inner, { intoFunctions: false });
    for (const [kind, n] of Object.entries(counts)) if (AtImport.has(kind)) count += n;
  }
  return count;
}

const declarationOf = (statement) => (/^Export/.test(statement.type) && statement.declaration ? statement.declaration : statement);

// Module-level names a function may write: every `let` / `var`, and every `const` bound to a container.
function moduleBindings(program) {
  const rebindable = new Set();
  const containers = new Set();
  for (const statement of program.body.map(declarationOf)) {
    if (statement.type !== 'VariableDeclaration') continue;
    for (const d of statement.declarations) {
      if (d.id.type !== 'Identifier') continue;
      if (statement.kind !== 'const') rebindable.add(d.id.name);
      else if (d.init && Containers.has(d.init.type)) containers.add(d.id.name);
    }
  }
  return { rebindable, containers };
}

const rootName = (node) => {
  let at = node;
  while (at.type === 'MemberExpression') at = at.object;
  return at.type === 'Identifier' ? at.name : null;
};

// The name one node inside a function writes, if it is a module binding.
function writtenName(node, { rebindable, containers }) {
  const target = node.type === 'AssignmentExpression' ? node.left : node.type === 'UpdateExpression' ? node.argument : null;
  if (target && target.type === 'Identifier') return rebindable.has(target.name) ? target.name : null;
  if (target && target.type === 'MemberExpression') {
    const name = rootName(target);
    return rebindable.has(name) || containers.has(name) ? name : null;
  }
  const isMutatorCall = node.type === 'CallExpression' && node.callee.type === 'MemberExpression'
    && !node.callee.computed && Mutators.has(node.callee.property.name);
  if (!isMutatorCall) return null;
  const name = rootName(node.callee.object);
  return rebindable.has(name) || containers.has(name) ? name : null;
}

function moduleState(program) {
  const bindings = moduleBindings(program);
  const written = new Set();
  for (const statement of program.body) {
    walk(statement, (node) => {
      if (!isFunction(node)) return true;
      if (node.body) walk(node.body, (inner) => { const name = writtenName(inner, bindings); if (name) written.add(name); });
      return false;
    });
  }
  return [...written].sort();
}

const writesThis = (fn) => {
  let found = false;
  walk(fn, (node) => {
    if (node.type === 'AssignmentExpression' && node.left.type === 'MemberExpression' && node.left.object.type === 'ThisExpression') found = true;
  });
  return found;
};

function classFacts(node) {
  const methods = node.body.body.filter((m) => m.type === 'MethodDefinition' && m.kind !== 'constructor');
  const publicDefs = methods.filter((m) => m.key.type === 'Identifier' && !m.key.name.startsWith('_')).length;
  const stateful = methods.some((m) => writesThis(m.value));
  return { name: node.id ? node.id.name : 'default', publicDefs, stateful, abstract: Boolean(node.abstract), line: node.loc.start.line };
}

const exportsOnlyTypes = (program) => {
  const exported = program.body.filter((s) => /^Export(Named|Default)Declaration$/.test(s.type) && s.declaration);
  return exported.length > 0 && exported.every((s) => /^TS(InterfaceDeclaration|TypeAliasDeclaration)$/.test(s.declaration.type));
};

const isFunctionBinding = (d) => d.id.type === 'Identifier' && d.init && /Function/.test(d.init.type);

function names(file, program) {
  const out = [{ kind: 'module', name: path.basename(file).replace(/\.[^.]+$/, ''), publicDefs: 0, line: 1 }];
  const classes = [];
  for (const statement of program.body.map(declarationOf)) {
    if (statement.type === 'ClassDeclaration' && statement.id) classes.push(classFacts(statement));
    else if (statement.type === 'FunctionDeclaration' && statement.id) out.push({ kind: 'function', name: statement.id.name, publicDefs: 0, line: statement.loc.start.line });
    else if (statement.type === 'VariableDeclaration') {
      for (const d of statement.declarations.filter(isFunctionBinding)) out.push({ kind: 'function', name: d.id.name, publicDefs: 0, line: d.loc.start.line });
    }
  }
  out.push(...classes.map((c) => ({ kind: 'type', name: c.name, publicDefs: c.publicDefs, line: c.line })));
  return { names: out, classes };
}

// THE FUNCTIONS (the `mixed` rule's inputs, model.Function): every named function -- a declaration, a function bound
// to a name, a method, a property's function -- qualified by the classes and functions holding it; an anonymous
// callback is folded into the function holding it (one at the top level into `(anonymous)`). Each: the effects its own
// body touches (a name bound by an import of `child_process` / `fs` / `http` counts as that effect where it is used),
// the local modules its own calls go through (resolved against `known`, the files measured), the functions of its own
// module it calls (the `mixed` rule follows them), its cyclomatic complexity.
const Branches = /^(IfStatement|ConditionalExpression|ForStatement|ForInStatement|ForOfStatement|WhileStatement|DoWhileStatement|CatchClause)$/;

function decisionsAt(node) {
  if (Branches.test(node.type)) return 1;
  if (node.type === 'SwitchCase') return node.test ? 1 : 0;
  return node.type === 'LogicalExpression' ? 1 : 0;
}

const Extensions = ['', '.ts', '.js', '.mjs', '.cjs', '.tsx', '/index.ts', '/index.js'];

function resolveLocal(file, source, known) {
  if (typeof source !== 'string' || !source.startsWith('.')) return null;
  const base = path.posix.normalize(path.posix.join(path.posix.dirname(file), source.replace(/\.js$/, '')));
  const withJs = path.posix.normalize(path.posix.join(path.posix.dirname(file), source));
  for (const candidate of [withJs, ...Extensions.map((e) => base + e)]) if (known.has(candidate)) return candidate;
  return null;
}

// local name -> { effect } for a binding of an effectful node module, { module } for one of a measured local module
function importBindings(file, program, known) {
  const out = new Map();
  // each binding: [local name, the name it imports (null: the whole module, read by its members)]
  const bind = (pairs, source) => {
    const effect = typeof source === 'string' ? EffectModules.get(source.replace(/^node:/, '')) : null;
    const local = resolveLocal(file, source, known);
    for (const [name, imported] of pairs) if (effect || local) out.set(name, effect ? { effect } : { module: local, imported });
  };
  const specifier = (sp) => [sp.local.name, sp.type === 'ImportSpecifier' ? (sp.imported.name || sp.imported.value)
    : sp.type === 'ImportDefaultSpecifier' ? 'default' : null];
  const patternPairs = (id) => (id.type === 'Identifier' ? [[id.name, null]]
    : id.type === 'ObjectPattern' ? id.properties.filter((p) => p.value && p.value.type === 'Identifier' && p.key && p.key.type === 'Identifier')
      .map((p) => [p.value.name, p.key.name]) : []);
  for (const statement of program.body) {
    if (statement.type === 'ImportDeclaration') bind(statement.specifiers.map(specifier), statement.source.value);
    if (statement.type !== 'VariableDeclaration') continue;
    for (const d of statement.declarations) if (d.init && moduleSource(d.init)) bind(patternPairs(d.id), moduleSource(d.init));
  }
  return out;
}

function nameOf(node, parent) {
  if (node.id && node.id.type === 'Identifier') return node.id.name;
  if (!parent) return null;
  if (parent.type === 'VariableDeclarator' && parent.init === node && parent.id.type === 'Identifier') return parent.id.name;
  if (/^(MethodDefinition|Property|PropertyDefinition)$/.test(parent.type) && parent.value === node && !parent.computed) {
    return parent.key.type === 'Identifier' ? parent.key.name : parent.key.type === 'Literal' ? String(parent.key.value) : null;
  }
  if (parent.type === 'AssignmentExpression' && parent.right === node) return dotted(parent.left);
  return null;
}

// An identifier read as a name: no property key, member name, import specifier or TypeScript type.
const isReference = (node, parent) => !parent || !(
  (parent.type === 'MemberExpression' && parent.property === node && !parent.computed)
  || (/Property|MethodDefinition/.test(parent.type) && parent.key === node && !parent.computed)
  || /^Import/.test(parent.type) || /^TS/.test(parent.type));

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

const isBareCall = (node, parent) => node.type === 'Identifier' && parent && parent.type === 'CallExpression' && parent.callee === node;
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
  for (const statement of program.body) {
    const inner = /^Export/.test(statement.type) && statement.declaration ? statement.declaration : statement;
    if (!Definitions.test(inner.type)) visit(inner, null, top);
  }
  return found;
}

// THE DISPATCH HEADS (CLAUDE.md, "Side effects live at the leaves", item 6; the Scala measure's ratchets.quality.ThinDispatch, the
// owner's rule of 2026-12-04): the top-level `if` / `switch` statements of a named function that dispatch on a DECIDED value
// -- a call over values that is no effect itself (its root a measured local module's binding, or a local name), a const
// bound to one, a member of one, its negation -- with no `else if` and every arm STRAIGHT: values and calls over values, a
// const naming one, one after another (a template literal only formats). Each head carries the call's module (`local:<name>`
// for a function of its own module: the lint asks whether that one has an effect), the branches it adds, each arm's effect candidates and those since the previous head (`effect:<kind>`, or a
// measured module a call goes through): the lint tells an adapter's and drops the head's branches from the count.
function plainValue(e) {
  if (!e) return true;
  switch (e.type) {
    case 'Literal': case 'Identifier': case 'ThisExpression': return true;
    case 'TemplateLiteral': return !e.expressions.some((x) => containsDecision(x) || containsFunction(x));
    case 'MemberExpression': return plainValue(e.object) && (!e.computed || plainValue(e.property));
    case 'CallExpression': case 'NewExpression': return plainValue(e.callee) && e.arguments.every(plainValue);
    case 'AwaitExpression': case 'SpreadElement': return plainValue(e.argument);
    case 'TSAsExpression': case 'TSNonNullExpression': return plainValue(e.expression);
    case 'ArrayExpression': return e.elements.every(plainValue);
    case 'ObjectExpression': return e.properties.every((p) => (p.type === 'Property' ? !p.computed && plainValue(p.value) : plainValue(p)));
    default: return false;
  }
}

const containsFunction = (node) => isFunction(node) || children(node).some(containsFunction);

function containsDecision(node) {
  return decisionsAt(node) > 0 || node.type === 'IfStatement' || node.type === 'SwitchStatement' || children(node).some(containsDecision);
}

function straight(statement) {
  if (!statement) return true;
  switch (statement.type) {
    case 'BlockStatement': return statement.body.every(straight);
    case 'ExpressionStatement': return plainValue(statement.expression);
    case 'ReturnStatement': case 'ThrowStatement': return plainValue(statement.argument);
    case 'BreakStatement': case 'EmptyStatement': return true;
    case 'VariableDeclaration': return statement.declarations.every((d) => d.id.type === 'Identifier' && plainValue(d.init));
    default: return false;
  }
}

function dispatchOf(fn, bindings, free) {
  const consts = new Map();
  const candidates = (nodes) => {
    const out = [];
    const walk = (node, parent) => {
      const kind = effectAt(node, parent);
      const bound = node.type === 'Identifier' && isReference(node, parent) ? bindings.get(node.name) : null;
      if (kind || (bound && bound.effect)) out.push(`effect:${kind || bound.effect}`);
      else if (bound && bound.module) out.push(bound.module);
      else if (isBareCall(node, parent) && free(node.name)) out.push(`global:${node.name}`);
      for (const child of children(node)) walk(child, node);
    };
    for (const node of nodes) walk(node, null);
    return out;
  };
  const decided = (e, depth) => {
    if (!e || depth > 6) return null;
    if (e.type === 'CallExpression') {
      let root = e.callee;
      while (root.type === 'MemberExpression') root = root.object;
      if (root.type !== 'Identifier' || !plainValue(e) || effectAt(e.callee, e)) return null;
      const bound = bindings.get(root.name);
      const local = e.callee.type === 'MemberExpression' ? e.callee.property.name : root.name;
      const global = !bound && e.callee === root && free(root.name);
      return bound && bound.effect ? null : { call: e, module: (bound && bound.module) || `${global ? 'global' : 'local'}:${local}` };
    }
    if (e.type === 'MemberExpression' || e.type === 'TSNonNullExpression') return decided(e.object || e.expression, depth + 1);
    if (e.type === 'Identifier') return consts.has(e.name) ? decided(consts.get(e.name), depth + 1) : null;
    if (e.type === 'UnaryExpression' && e.operator === '!') return decided(e.argument, depth + 1);
    if (e.type === 'AwaitExpression') return decided(e.argument, depth + 1);
    return null;
  };
  const headOf = (statement) => {
    if (statement.type === 'IfStatement') {
      const on = decided(statement.test, 0);
      const arms = [statement.consequent, statement.alternate].filter(Boolean);
      return on && arms.every(straight) ? { on, branches: 1, arms: arms.map((a) => candidates([a])) } : null;
    }
    if (statement.type !== 'SwitchStatement') return null;
    const on = decided(statement.discriminant, 0);
    const plainCases = statement.cases.every((c) => plainValue(c.test) && c.consequent.every(straight));
    return on && plainCases
      ? { on, branches: statement.cases.filter((c) => c.test).length, arms: statement.cases.map((c) => candidates(c.consequent)) }
      : null;
  };
  const heads = [];
  let since = [];
  for (const statement of fn.body && fn.body.type === 'BlockStatement' ? fn.body.body : []) {
    if (statement.type === 'VariableDeclaration') {
      for (const d of statement.declarations) if (d.id.type === 'Identifier' && d.init) consts.set(d.id.name, d.init);
    }
    const head = headOf(statement);
    if (head) {
      heads.push({ call: head.on.module, branches: head.branches, arms: head.arms, before: candidates([...since, head.on.call]) });
      since = [];
    } else since.push(statement);
  }
  return heads;
}

// THE IMPORTED CALLS: `<module>#<name>` of a call of a measured local module's function -- a named import or destructured
// require called (`save()`), or a whole module's member (`store.save()`) -- so design_lint.py follows the call into the
// function it names, as it follows a same-file call.
function importedCall(node, parent, bindings) {
  if (!parent || parent.type !== 'CallExpression' || parent.callee !== node) return null;
  if (node.type === 'Identifier') {
    const bound = bindings.get(node.name);
    return bound && bound.module && bound.imported && bound.imported !== 'default' ? `${bound.module}#${bound.imported}` : null;
  }
  if (node.type !== 'MemberExpression' || node.computed || node.object.type !== 'Identifier' || node.property.type !== 'Identifier') return null;
  const whole = bindings.get(node.object.name);
  return whole && whole.module && whole.imported === null ? `${whole.module}#${node.property.name}` : null;
}

function functionFacts(file, program, known) {
  const bindings = importBindings(file, program, known);
  const records = new Map();
  const topScope = declaredIn(program);
  const recordOf = (name, line) => {
    if (!records.has(name)) records.set(name, { name, line, effects: {}, calls: new Set(), importCalls: new Set(), globalCalls: new Set(), local: [], cyclomatic: 1, dispatch: [] });
    return records.get(name);
  };
  // a call that may name a function of this module, as the qualified names it may resolve to, nearest first: a bare
  // `f()` the functions nested in its enclosing ones, then the module's; `this.m()` its class's method
  const localCandidates = (node, fns, cls) => {
    if (node.type !== 'CallExpression') return null;
    const callee = node.callee;
    if (callee.type === 'Identifier' && !bindings.has(callee.name)) return [...fns.map((f) => `${f}.${callee.name}`).reverse(), callee.name];
    const own = callee.type === 'MemberExpression' && !callee.computed && callee.object.type === 'ThisExpression' && callee.property.type === 'Identifier';
    return own && cls ? [`${cls}.${callee.property.name}`] : null;
  };
  const visit = (node, parent, scope, current, fns, cls, scopes) => {
    let here = current;
    let inner = scope;
    let innerFns = fns;
    let innerCls = cls;
    let innerScopes = scopes;
    if (isFunction(node)) {
      innerScopes = [...scopes, declaredIn(node)];
      const name = nameOf(node, parent);
      if (name) {
        inner = [...scope, name];
        const named = inner.join('.');
        const first = !records.has(named);
        here = recordOf(named, node.loc.start.line);
        innerFns = [...fns, named];
        // a name written twice is no one function: no dispatch to claim
        here.dispatch = first ? dispatchOf(node, bindings, (name) => freeIn(innerScopes, bindings, name)) : [];
      } else if (!here) here = recordOf('(anonymous)', node.loc.start.line);
    } else if (/^Class(Declaration|Expression)$/.test(node.type) && node.id) {
      inner = [...scope, node.id.name];
      innerCls = inner.join('.');
    }
    if (here) {
      const kind = node.type === 'ImportDeclaration' ? null : effectAt(node, parent);
      const bound = node.type === 'Identifier' && isReference(node, parent) ? bindings.get(node.name) : null;
      const effect = kind || (bound && bound.effect) || null;
      if (effect) here.effects[effect] = (here.effects[effect] || 0) + 1;
      if (bound && bound.module) here.calls.add(bound.module);
      const imported = importedCall(node, parent, bindings);
      if (imported) here.importCalls.add(imported);
      if (isBareCall(node, parent) && freeIn(innerScopes, bindings, node.name)) here.globalCalls.add(node.name);
      const local = localCandidates(node, fns, cls);
      if (local) here.local.push(local);
      here.cyclomatic += decisionsAt(node);
    }
    for (const child of children(node)) visit(child, node, inner, here, innerFns, innerCls, innerScopes);
  };
  visit(program, null, [], null, [], null, [topScope]);
  const resolved = (r) => [...new Set(r.local.map((options) => options.find((o) => records.has(o))).filter(Boolean))].sort();
  return [...records.values()].map((r) => ({ name: r.name, line: r.line, effects: r.effects, calls: [...r.calls].sort(), importCalls: [...r.importCalls].sort(), globalCalls: [...r.globalCalls].sort(), localCalls: resolved(r), cyclomatic: r.cyclomatic, dispatch: r.dispatch }));
}

// [module, name] of every name read through an import of a measured local module (a whole module's by its members):
// the split credit's evidence (vendor/ratchets/python/ratchets/splits.py).
function moduleReferences(file, program, known) {
  const bindings = importBindings(file, program, known);
  const found = new Set();
  const visit = (node, parent) => {
    const bound = node.type === 'Identifier' && isReference(node, parent) ? bindings.get(node.name) : null;
    if (bound && bound.module) {
      const member = parent && parent.type === 'MemberExpression' && parent.object === node && !parent.computed ? parent.property.name : null;
      const name = bound.imported || member;
      if (name) found.add(JSON.stringify([bound.module, name]));
    }
    for (const child of children(node)) visit(child, node);
  };
  visit(program, null);
  return [...found].sort().map((pair) => JSON.parse(pair));
}

// THE OPTIONAL BOOLEANS (the owner, 2026-12-05: "no optional booleans if possible ... use enums"): a TS union of `boolean`
// with `null` or `undefined`, and an optional `?: boolean` property or parameter -- a three-state value that wants a
// named enum. JS has no types to read, so only TS files hold any.
const absent = new Set(['TSNullKeyword', 'TSUndefinedKeyword']);
const isBooleanType = (annotation) => Boolean(annotation) && annotation.typeAnnotation && annotation.typeAnnotation.type === 'TSBooleanKeyword';

function optionalBooleans(program) {
  let count = 0;
  walk(program, (node) => {
    if (node.type === 'TSUnionType') {
      const kinds = node.types.map((t) => t.type);
      if (kinds.includes('TSBooleanKeyword') && kinds.some((k) => absent.has(k))) count += 1;
    } else if (node.optional && /^(TSPropertySignature|PropertyDefinition|Identifier)$/.test(node.type) && isBooleanType(node.typeAnnotation)) count += 1;
  });
  return count;
}

// A file's facts, the shape model.Module reads.
function factsOf(file, program, known = new Set()) {
  const { names: found, classes } = names(file, program);
  return {
    path: file,
    names: found,
    effects: countEffects(program, { intoFunctions: true }),
    importIo: importIo(program),
    globals: classicGlobals(program),
    globalCallsAtLoad: globalCallsAtLoad(program, importBindings(file, program, known)),
    optionalBooleans: optionalBooleans(program),
    state: moduleState(program),
    statefulTypes: classes.filter((c) => c.stateful).map((c) => c.name),
    abstractTypes: classes.filter((c) => c.abstract).length + (exportsOnlyTypes(program) ? 1 : 0),
    functions: functionFacts(file, program, known),
    references: moduleReferences(file, program, known),
  };
}

// `extra` the parsers' further options (`{ tokens: true }`: family-facts.js reads the tokens too).
function parse(file, text, parsers, extra = {}) {
  if (/\.(ts|mts|cts|tsx)$/.test(file)) return parsers.typescript.parse(text, { loc: true, jsx: file.endsWith('x'), ...extra });
  const options = { ecmaVersion: 'latest', loc: true, ecmaFeatures: { jsx: file.endsWith('x') }, ...extra };
  try {
    return parsers.espree.parse(text, { ...options, sourceType: 'module' });
  } catch {
    return parsers.espree.parse(text, { ...options, sourceType: 'script' });
  }
}

// Every file's facts (a file that does not parse is left out, and said in `unparsed`).
function measureFacts(files, texts) {
  const parsers = { espree: require('espree'), typescript: require('@typescript-eslint/typescript-estree') };
  const facts = [];
  const unparsed = [];
  const known = new Set(files);
  for (const file of files) {
    try {
      facts.push(factsOf(file, parse(file, texts.get(file), parsers), known));
    } catch (error) {
      unparsed.push({ file, why: String(error.message || error).split('\n')[0] });
    }
  }
  return { facts, unparsed };
}

module.exports = { measureFacts, factsOf, effectOf, parse, walk, children, dotted };
