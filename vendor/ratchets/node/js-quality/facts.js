// THE JS/TS EXTRACTOR of the design gate (model.py's `Module`): each file's names, the
// effects it touches, the effects run when it is loaded, the module-level state its functions write, its stateful
// and abstract types -- read from the parsers ESLint itself uses (espree for JS, typescript-estree for TS). The
// RULES are not here: design_check.py reads these facts, as they read Python's and Scala's. The syntax reads are
// facts_syntax.js, the functions' facts facts_functions.js, the dispatch heads facts_dispatch.js.
'use strict';

const path = require('node:path');
const {
  children, nodesIn, walk, dotted, effectOf, effectOfModule, memberRoot, moduleSource, effectAt, isFunction, declarationOf, loadStatements,
  patternNames,
} = require('./facts_syntax');
const { importBindings, classicGlobals, globalCallsAtLoad, functionFacts, moduleReferences } = require('./facts_functions');
const { scriptProgram } = require('./svelte_parse');

const AtImport = new Set(['clock', 'process', 'env', 'network', 'storage', 'random', 'files']);
const Mutators = new Set(['push', 'pop', 'shift', 'unshift', 'splice', 'set', 'add', 'delete', 'clear', 'sort', 'reverse', 'fill']);
const Containers = new Set(['ObjectExpression', 'ArrayExpression', 'NewExpression']);

function countEffects(root, { intoFunctions, effectIn = effectAt }) {
  const counts = {};
  const visit = (node, parent) => {
    const kind = effectIn(node, parent);
    if (kind) counts[kind] = (counts[kind] || 0) + 1;
    const isIife = parent && parent.type === 'CallExpression' && parent.callee === node;
    if (isFunction(node) && !intoFunctions && !isIife) return;
    for (const child of children(node)) visit(child, node);
  };
  visit(root, null);
  return counts;
}

// local name -> the effect a call through it runs: a binding of an effectful node module, or of a member of a required one
// (`const fsp = require('fs').promises`)
function effectNames(program, bindings) {
  const found = new Map([...bindings].filter(([, bound]) => bound.effect).map(([name, bound]) => [name, bound.effect]));
  for (const d of program.body.filter((s) => s.type === 'VariableDeclaration').flatMap((s) => s.declarations)) {
    const effect = d.init && effectOfModule(moduleSource(memberRoot(d.init)));
    if (effect) patternNames(d.id).forEach((name) => found.set(name, effect));
  }
  return found;
}

// The effect a node runs as its module loads: loading a module is none (`require(..)` as `import`); calling one is.
function effectAtLoad(node, parent, names) {
  if (typeof moduleSource(node) === 'string') return null;
  if (node.type !== 'CallExpression') return effectAt(node, parent);
  const root = memberRoot(node.callee);
  return root.type === 'Identifier' ? names.get(root.name) || null : effectOfModule(moduleSource(root));
}

// How often each effect kind a module's load runs (outside its definitions) is touched, those of `AtImport` summed.
function importIo(program, bindings) {
  const names = effectNames(program, bindings);
  const effectIn = (node, parent) => effectAtLoad(node, parent, names);
  const counts = loadStatements(program).flatMap((statement) => Object.entries(countEffects(statement, { intoFunctions: false, effectIn })));
  return counts.filter(([kind]) => AtImport.has(kind)).reduce((sum, [, n]) => sum + n, 0);
}


// Module-level names a function may write: every `let` / `var`, and every `const` bound to a container.
function moduleBindings(program) {
  const declarators = program.body.map(declarationOf).filter((s) => s.type === 'VariableDeclaration')
    .flatMap((s) => s.declarations.filter((d) => d.id.type === 'Identifier').map((d) => ({ name: d.id.name, kind: s.kind, init: d.init })));
  const namesOf = (keep) => new Set(declarators.filter(keep).map((d) => d.name));
  return {
    rebindable: namesOf((d) => d.kind !== 'const'),
    containers: namesOf((d) => d.kind === 'const' && d.init && Containers.has(d.init.type)),
  };
}

const rootName = (node) => {
  let at = node;
  while (at.type === 'MemberExpression') at = at.object;
  return at.type === 'Identifier' ? at.name : null;
};

const writeTarget = (node) => {
  if (node.type === 'AssignmentExpression') return node.left;
  return node.type === 'UpdateExpression' ? node.argument : null;
};

const isMutatorCall = (node) => node.type === 'CallExpression' && node.callee.type === 'MemberExpression'
  && !node.callee.computed && Mutators.has(node.callee.property.name);

// The root name a write through `target` (an assignment's or update's), or a mutator call on a member, reaches; null when none.
function writtenRoot(node, target) {
  if (target) return target.type === 'MemberExpression' ? rootName(target) : null;
  return isMutatorCall(node) ? rootName(node.callee.object) : null;
}

// The name one node inside a function writes, if it is a module binding.
function writtenName(node, { rebindable, containers }) {
  const target = writeTarget(node);
  if (target && target.type === 'Identifier') return rebindable.has(target.name) ? target.name : null;
  const root = writtenRoot(node, target);
  return root !== null && (rebindable.has(root) || containers.has(root)) ? root : null;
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

// THE OPTIONAL BOOLEANS (no optional booleans if possible: use enums): a TS union of `boolean`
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
  const bindings = importBindings(file, program, known);
  return {
    path: file,
    names: found,
    effects: countEffects(program, { intoFunctions: true }),
    importIo: importIo(program, bindings),
    // a Svelte script is a module: it declares no page global
    globals: file.endsWith('.svelte') ? [] : classicGlobals(program),
    globalCallsAtLoad: globalCallsAtLoad(program, bindings),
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
  } catch (asModule) {
    try {
      return parsers.espree.parse(text, { ...options, sourceType: 'script' });
    } catch (asScript) {
      // neither reading holds: a module's own error is lost in the script's ("'import' may appear only ..."), so both are said
      if (asScript.message === asModule.message) throw asScript;
      throw new Error(`${asModule.message} (read as a script: ${asScript.message})`, { cause: asModule });
    }
  }
}

// What the facts are read from: a script or module whole, a .svelte file's `<script>` blocks.
const programOf = (file, text, parsers) => (file.endsWith('.svelte') ? scriptProgram(text) : parse(file, text, parsers));

// `read` over each file with the ESLint parsers; a file that does not parse is left out, and said in `unparsed`.
function parsedEach(files, read) {
  const parsers = { espree: require('espree'), typescript: require('@typescript-eslint/typescript-estree') };
  const results = [];
  const unparsed = [];
  for (const file of files) {
    try {
      results.push(read(file, parsers));
    } catch (error) {
      unparsed.push({ file, why: String(error.message || error).split('\n')[0] });
    }
  }
  return { results, unparsed };
}

// Every file's facts.
function measureFacts(files, texts) {
  const known = new Set(files);
  const { results, unparsed } = parsedEach(files, (file, parsers) => factsOf(file, programOf(file, texts.get(file), parsers), known));
  return { facts: results, unparsed };
}

module.exports = { measureFacts, parsedEach, factsOf, effectOf, parse, walk, children, nodesIn, dotted };
