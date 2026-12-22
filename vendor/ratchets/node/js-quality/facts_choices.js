// THE CHOICES (model.Choice; the owner, 2026-12-22): the decisions the `mixed` rule reads by their operands' effects.
//   value         `c ? a : b`, `a && b`, `a || b`, `a ?? b`: no decision when no operand reaches an effect
//   loop          `for (const x of xs) f(x)` (or `for ... in`): a body of ONE call on the loop variable; no decision when the
//                 value it runs over reaches no effect
//   higher-order  `.map` / `.forEach` (a loop), `.filter` / `.find` / `.some` / `.every` (a loop and its condition): counted, as
//                 the loop they stand for, when their function reaches an effect (`.map(f)` / `.forEach(f)` with a function of
//                 ONE call on its parameter is the single-call loop: judged by the value it runs over)
// Each carries its effect candidates: `effect:<kind>`, a measured module a name is bound to, `call:<module>#<name>` (a measured
// module's function called: design_lint.py asks whether it reaches an effect), `global:<name>` (a free bare call) or
// `local:<name>` (a call of the file's own functions, `this.m()`).
'use strict';

const {
  children, isFunction, effectAt, isBareCall, boundAt, importedCall, patternNames,
} = require('./facts_syntax');
const { plainValue } = require('./facts_dispatch');

const HigherOrder = new Map([['map', 1], ['forEach', 1], ['filter', 2], ['find', 2], ['some', 2], ['every', 2]]);
const SingleCallHigherOrder = new Set(['map', 'forEach']);

const isCallee = (node, parent) => Boolean(parent) && parent.type === 'CallExpression' && parent.callee === node;
const isThisMember = (node) => node.type === 'MemberExpression' && !node.computed && node.object.type === 'ThisExpression'
  && node.property.type === 'Identifier';

function bareCandidate(node, context) {
  return context.free(node.name) ? `global:${node.name}` : `local:${node.name}`;
}

// What one node adds as a name or member read: an effect, a measured module it is bound to.
function readCandidates(node, parent, bound) {
  const effect = effectAt(node, parent) || (bound && bound.effect);
  return [...(effect ? [`effect:${effect}`] : []), ...(bound && bound.module ? [bound.module] : [])];
}

// What one node adds as a call's callee: a measured module's function called, a free or local call, `this.m()`.
function callCandidates(node, parent, bound, context) {
  const imported = importedCall(node, parent, context.bindings);
  const out = imported ? [`call:${imported}`] : [];
  if (!bound && isBareCall(node, parent)) out.push(bareCandidate(node, context));
  if (isCallee(node, parent) && isThisMember(node)) out.push(`local:${node.property.name}`);
  return out;
}

const candidatesAt = (node, parent, context) => {
  const bound = boundAt(node, parent, context.bindings);
  return [...readCandidates(node, parent, bound), ...callCandidates(node, parent, bound, context)];
};

function candidatesIn(nodes, context) {
  const out = [];
  const walkNode = (node, parent) => {
    out.push(...candidatesAt(node, parent, context));
    for (const child of children(node)) walkNode(child, node);
  };
  nodes.forEach((node) => walkNode(node, null));
  return out;
}

// A function handed over by its name or member, read as the call the higher-order method makes of it.
function referenceCandidates(reference, context) {
  const call = { type: 'CallExpression', callee: reference, arguments: [] };
  const receiver = reference.type === 'MemberExpression' ? candidatesIn([reference.object], context) : [];
  return [...candidatesAt(reference, call, context), ...receiver];
}

function functionCandidates(fn, context) {
  if (isFunction(fn)) return candidatesIn([fn.body], context);
  return fn.type === 'Identifier' || fn.type === 'MemberExpression' ? referenceCandidates(fn, context) : candidatesIn([fn], context);
}


function rootedAt(node, names) {
  let root = node;
  while (root.type === 'MemberExpression') root = root.object;
  return root.type === 'Identifier' && names.has(root.name);
}

// Whether `expression` is ONE call over values (awaited or not) on one of `names`: an argument, or the call's receiver.
function callOn(expression, names) {
  const call = expression && expression.type === 'AwaitExpression' ? expression.argument : expression;
  if (!call || call.type !== 'CallExpression' || !plainValue(call)) return false;
  const receiver = call.callee.type === 'MemberExpression' ? [call.callee.object] : [];
  return [...call.arguments, ...receiver].some((a) => rootedAt(a, names));
}

// A statement (or a block of one) that is one call on `names`.
function oneCallOn(statement, names) {
  const only = statement.type === 'BlockStatement' && statement.body.length === 1 ? statement.body[0] : statement;
  return only.type === 'ExpressionStatement' && callOn(only.expression, names);
}

function loopNames(left) {
  return left.type === 'VariableDeclaration' ? patternNames(left.declarations[0].id) : patternNames(left);
}

const isSingleCallLoop = (node) => /^For(Of|In)Statement$/.test(node.type) && oneCallOn(node.body, loopNames(node.left));

function singleCallFunction(fn) {
  if (fn.type === 'Identifier' || fn.type === 'MemberExpression') return true;
  if (!isFunction(fn)) return false;
  const names = new Set(fn.params.flatMap((p) => [...patternNames(p)]));
  return fn.body.type === 'BlockStatement' ? oneCallOn(fn.body, names) : callOn(fn.body, names);
}

function higherOrderName(node) {
  const callee = node.callee;
  const named = callee && callee.type === 'MemberExpression' && !callee.computed && callee.property.type === 'Identifier';
  return named && HigherOrder.has(callee.property.name) && node.arguments.length > 0 ? callee.property.name : null;
}

function higherOrderChoice(node, context) {
  const name = higherOrderName(node);
  if (!name) return null;
  const fn = node.arguments[0];
  if (SingleCallHigherOrder.has(name) && singleCallFunction(fn)) {
    return { kind: 'higher-order', branches: 1, candidates: candidatesIn([node.callee.object], context) };
  }
  return { kind: 'higher-order', branches: HigherOrder.get(name), candidates: functionCandidates(fn, context) };
}

// The choice one node is, or null. `context`: the file's import bindings and `free(name)`, whether a bare name is declared in no
// scope around it.
function choiceAt(node, context) {
  if (node.type === 'ConditionalExpression' || node.type === 'LogicalExpression') {
    return { kind: 'value', branches: 1, candidates: candidatesIn([node], context) };
  }
  if (isSingleCallLoop(node)) return { kind: 'loop', branches: 1, candidates: candidatesIn([node.right], context) };
  return node.type === 'CallExpression' ? higherOrderChoice(node, context) : null;
}

module.exports = { choiceAt };
