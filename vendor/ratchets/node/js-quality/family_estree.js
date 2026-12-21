// THE ESTREE READER of the family measure (family_facts.js's `estree` dialect): every interface, class and interface-typed
// object literal of a JS/TS file, read with facts.js's parsers (espree, typescript-estree), with what ratchets/families.py
// reads -- its parents and wrapped types as written, its abstract members, its helpers' tokens, its LOGIC lines -- and the
// file's tokens. The RULES are not here: family_js.py reads these facts as family_python.py reads Python's.
//
// An ABSTRACTION is an `interface` declaring a method (a method signature, or a property typed as a function: an interface of
// data alone is a value's shape, no family) or an `abstract class`. A MEMBER reaches it by `implements` / `extends`, or is an
// object literal typed as it -- `const x: Source = { ... }`, `{ ... } satisfies Source`, `{ ... } as Source`, or the object a
// function declared to return `Source` returns: TS's anonymous instance, as Scala's `new T { ... }`.
'use strict';

const { walk, children, dotted } = require('./facts');

// LOGIC: a branch, a loop, or a computation (a binary or logical operator, a compound assignment, a negation)
const Branches = new Set(['IfStatement', 'ConditionalExpression', 'SwitchStatement', 'SwitchCase', 'TryStatement', 'CatchClause',
  'ForStatement', 'ForInStatement', 'ForOfStatement', 'WhileStatement', 'DoWhileStatement', 'LogicalExpression', 'BinaryExpression']);
const TypeKeys = new Set(['typeAnnotation', 'returnType', 'typeParameters', 'typeArguments', 'superTypeArguments', 'superTypeParameters']);
const isLogic = (node) => Branches.has(node.type) || (node.type === 'AssignmentExpression' && node.operator !== '=')
  || (node.type === 'UnaryExpression' && node.operator === '!');
const isFunctionValue = (node) => node && /FunctionExpression$/.test(node.type);

const isLocatedNode = (value) => Boolean(value) && typeof value.type === 'string' && Boolean(value.loc);

// The nodes under `at`, TypeScript's type annotations left out.
function valueChildren(at) {
  const out = [];
  for (const [key, value] of Object.entries(at)) {
    if (TypeKeys.has(key) || key === 'parent' || !value || typeof value !== 'object') continue;
    out.push(...(Array.isArray(value) ? value : [value]).filter(isLocatedNode));
  }
  return out;
}

function logicLines(node) {
  const lines = new Set();
  const visit = (at) => {
    if (isLogic(at)) lines.add(at.loc.start.line);
    valueChildren(at).forEach(visit);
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

// The type facts one node declares (an interface, a class, an interface-typed object literal), or null.
function typeFactsOf(node, parent, returning, tokens) {
  if (node.type === 'TSInterfaceDeclaration') return interfaceType(node);
  if (/^Class(Declaration|Expression)$/.test(node.type)) return classType(node, tokens);
  if (node.type !== 'ObjectExpression' || !parent) return null;
  const typed = literalTyping(node, parent, returning);
  return typed ? literalType(node, typed, tokens) : null;
}

function typesOf(file, program) {
  const tokens = program.tokens || [];
  const found = [];
  const visit = (node, parent, returning) => {
    const facts = typeFactsOf(node, parent, returning, tokens);
    if (facts) found.push({ ...facts, start: node.loc.start.line, end: node.loc.end.line });
    const inner = /Function/.test(node.type) ? referenced(node.returnType && node.returnType.typeAnnotation) : returning;
    for (const child of children(node)) visit(child, node, inner);
  };
  visit(program, null, '');
  return { tokens: found.length ? tokens.map((t) => [t.value, t.loc.start.line]) : [], types: found };
}

module.exports = { typesOf, logicLines };
