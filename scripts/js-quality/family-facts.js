// THE JS/TS EXTRACTOR of the family measure (scripts/lib/family_measure/families.py; CLAUDE.md, "A family of implementations is
// reviewed as one"): every interface, class and interface-typed object literal of the files asked, with what the measure reads
// -- its parents and wrapped types as written, its abstract members, its helpers' tokens, its LOGIC lines -- and each file's
// tokens, read with facts.js's parsers. The RULES are not here: families.py reads these facts as it reads Python's.
//
//   node family-facts.js --root DIR --out FILE.json FILE...
//
// An ABSTRACTION is an `interface` declaring a method (a method signature, or a property typed as a function: an interface of
// data alone is a value's shape, no family) or an `abstract class`. A MEMBER reaches it by `implements` / `extends`, or is an
// object literal typed as it -- `const x: Source = { ... }`, `{ ... } satisfies Source`, `{ ... } as Source`, or the object a
// function declared to return `Source` returns: TS's anonymous instance, as Scala's `new T { ... }`.
'use strict';

const fs = require('node:fs');
const path = require('node:path');
const { parse, walk, children, dotted } = require('../../vendor/ratchets/node/js-quality/facts');

// LOGIC: a branch, a loop, or a computation (a binary or logical operator, a compound assignment, a negation)
const Branches = new Set(['IfStatement', 'ConditionalExpression', 'SwitchStatement', 'SwitchCase', 'TryStatement', 'CatchClause',
  'ForStatement', 'ForInStatement', 'ForOfStatement', 'WhileStatement', 'DoWhileStatement', 'LogicalExpression', 'BinaryExpression']);
const TypeKeys = new Set(['typeAnnotation', 'returnType', 'typeParameters', 'typeArguments', 'superTypeArguments', 'superTypeParameters']);
const isLogic = (node) => Branches.has(node.type) || (node.type === 'AssignmentExpression' && node.operator !== '=')
  || (node.type === 'UnaryExpression' && node.operator === '!');
const isFunctionValue = (node) => node && /FunctionExpression$/.test(node.type);

function logicLines(node) {
  const lines = new Set();
  const visit = (at) => {
    if (isLogic(at)) lines.add(at.loc.start.line);
    for (const [key, value] of Object.entries(at)) {
      if (TypeKeys.has(key) || key === 'parent' || !value || typeof value !== 'object') continue;
      for (const child of Array.isArray(value) ? value : [value]) if (child && typeof child.type === 'string' && child.loc) visit(child);
    }
  };
  visit(node);
  return [...lines].sort((a, b) => a - b);
}

const keyName = (key) => (key && (key.name || (typeof key.value === 'string' ? key.value : null))) || '';
const written = (expression) => (expression && (dotted(expression) || (expression.typeName && dotted(expression.typeName)))) || '';

function typeNames(annotation) {
  const out = [];
  if (annotation) walk(annotation, (node) => { if (node.type === 'TSTypeReference') out.push(dotted(node.typeName) || ''); });
  return out.filter(Boolean);
}

function tokensIn(tokens, start, end) {
  return tokens.filter((t) => t.loc.start.line >= start && t.loc.end.line <= end).map((t) => t.value);
}

function helper(name, node, tokens) {
  const body = node.body || node;
  return { name, line: node.loc.start.line, end: node.loc.end.line, tokens: tokensIn(tokens, body.loc.start.line, body.loc.end.line) };
}

function interfaceType(node) {
  const members = node.body.body;
  const isMethod = (m) => m.type === 'TSMethodSignature'
    || (m.type === 'TSPropertySignature' && m.typeAnnotation && m.typeAnnotation.typeAnnotation.type === 'TSFunctionType');
  return { name: node.id.name, abstract: true, written: (node.extends || []).map((e) => written(e.expression)).filter(Boolean),
    abstractMembers: members.filter(isMethod).length, declared: members.map((m) => keyName(m.key)).filter(Boolean),
    wraps: [], helpers: [], defs: 0, logicLines: [] };
}

function constructorWraps(member) {
  const params = member.value.params || [];
  return params.flatMap((p) => typeNames((p.parameter || p).typeAnnotation));
}

function classType(node, tokens) {
  const members = node.body.body;
  const methods = members.filter((m) => (m.type === 'MethodDefinition' && m.kind === 'method')
    || (m.type === 'PropertyDefinition' && isFunctionValue(m.value)));
  const ctor = members.find((m) => m.type === 'MethodDefinition' && m.kind === 'constructor');
  const fields = members.filter((m) => m.type === 'PropertyDefinition' && !isFunctionValue(m.value));
  return { name: node.id ? node.id.name : '', abstract: Boolean(node.abstract),
    written: [written(node.superClass), ...(node.implements || []).map((i) => written(i.expression))].filter(Boolean),
    abstractMembers: members.filter((m) => /^TSAbstract/.test(m.type)).length,
    declared: members.map((m) => keyName(m.key)).filter(Boolean),
    wraps: [...(ctor ? constructorWraps(ctor) : []), ...fields.flatMap((f) => typeNames(f.typeAnnotation))],
    helpers: methods.filter((m) => !m.override).map((m) => helper(keyName(m.key), m.value, tokens)),
    defs: methods.length, logicLines: logicLines(node.body) };
}

function literalType(object, typeName, tokens) {
  const functions = object.properties.filter((p) => p.type === 'Property' && isFunctionValue(p.value));
  return { name: '', abstract: false, written: [typeName], abstractMembers: 0,
    declared: object.properties.map((p) => keyName(p.key)).filter(Boolean), wraps: [],
    helpers: functions.map((p) => helper(keyName(p.key), p.value, tokens)), defs: functions.length, logicLines: logicLines(object) };
}

const referenced = (annotation) => (annotation && annotation.type === 'TSTypeReference' ? dotted(annotation.typeName) || '' : '');

// The interface an object literal is typed as, where it is written: '' when untyped.
function literalTyping(node, parent, returning) {
  if (parent.type === 'VariableDeclarator' && parent.init === node && parent.id.typeAnnotation) return referenced(parent.id.typeAnnotation.typeAnnotation);
  if ((parent.type === 'TSSatisfiesExpression' || parent.type === 'TSAsExpression') && parent.expression === node) return referenced(parent.typeAnnotation);
  if (parent.type === 'ReturnStatement' || (/ArrowFunctionExpression/.test(parent.type) && parent.body === node)) return returning;
  return '';
}

function typesOf(file, program) {
  const tokens = program.tokens || [];
  const found = [];
  const add = (node, facts) => found.push({ ...facts, start: node.loc.start.line, end: node.loc.end.line });
  const visit = (node, parent, returning) => {
    if (node.type === 'TSInterfaceDeclaration') add(node, interfaceType(node));
    else if (/^Class(Declaration|Expression)$/.test(node.type)) add(node, classType(node, tokens));
    else if (node.type === 'ObjectExpression' && parent) {
      const typed = literalTyping(node, parent, returning);
      if (typed) add(node, literalType(node, typed, tokens));
    }
    const inner = /Function/.test(node.type) ? referenced(node.returnType && node.returnType.typeAnnotation) : returning;
    for (const child of children(node)) visit(child, node, inner);
  };
  visit(program, null, '');
  return { tokens: found.length ? tokens.map((t) => [t.value, t.loc.start.line]) : [], types: found };
}

function main(argv) {
  const at = (flag) => argv[argv.indexOf(flag) + 1];
  const root = at('--root');
  const out = at('--out');
  const files = argv.filter((word, i) => !word.startsWith('--') && !['--root', '--out'].includes(argv[i - 1]));
  const parsers = { espree: require('espree'), typescript: require('@typescript-eslint/typescript-estree') };
  const read = {};
  for (const file of files) {
    try {
      read[file] = typesOf(file, parse(file, fs.readFileSync(path.join(root, file), 'utf8'), parsers, { tokens: true }));
    } catch (error) {
      process.stderr.write(`family-facts: ${file}: not read (${String(error.message || error).split('\n')[0]})\n`);
    }
  }
  fs.writeFileSync(out, JSON.stringify(read));
}

if (require.main === module) main(process.argv.slice(2));

module.exports = { typesOf, logicLines };
