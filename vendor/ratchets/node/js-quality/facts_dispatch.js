// THE DISPATCH HEADS (the JVM measure's quality.ThinDispatch): the top-level `if` / `switch` statements of a named function that
// dispatch on a DECIDED value -- a call over values that is no effect itself (its root a measured local module's binding, or a
// local name), a const bound to one, a member of one, its negation -- with no `else if` and every arm STRAIGHT: values and calls
// over values, a const naming one, one after another (a template literal only formats). Each head carries the call's module
// (`local:<name>` for a function of its own module: the lint asks whether that one has an effect), the branches it adds, each
// arm's effect candidates and those since the previous head (`effect:<kind>`, or a measured module a call goes through): the
// lint tells an adapter's and drops the head's branches from the count.
'use strict';

const { children, isFunction, effectAt, decisionsAt, isBareCall, boundAt } = require('./facts_syntax');

const containsFunction = (node) => isFunction(node) || children(node).some(containsFunction);

function containsDecision(node) {
  return decisionsAt(node) > 0 || node.type === 'IfStatement' || node.type === 'SwitchStatement' || children(node).some(containsDecision);
}

const AlwaysPlain = new Set(['Literal', 'Identifier', 'ThisExpression']);
const plainCall = (e) => plainValue(e.callee) && e.arguments.every(plainValue);
const plainArgument = (e) => plainValue(e.argument);
const plainExpression = (e) => plainValue(e.expression);
const plainProperty = (p) => (p.type === 'Property' ? !p.computed && plainValue(p.value) : plainValue(p));
// node type -> whether a node of it is a plain value (values and calls over values), given `plainValue` of its parts
const PlainRules = new Map([
  ['TemplateLiteral', (e) => !e.expressions.some((x) => containsDecision(x) || containsFunction(x))],
  ['MemberExpression', (e) => plainValue(e.object) && (!e.computed || plainValue(e.property))],
  ['CallExpression', plainCall], ['NewExpression', plainCall],
  ['AwaitExpression', plainArgument], ['SpreadElement', plainArgument],
  ['TSAsExpression', plainExpression], ['TSNonNullExpression', plainExpression],
  ['ArrayExpression', (e) => e.elements.every(plainValue)],
  ['ObjectExpression', (e) => e.properties.every(plainProperty)],
]);

function plainValue(e) {
  if (!e || AlwaysPlain.has(e.type)) return true;
  const rule = PlainRules.get(e.type);
  return rule ? rule(e) : false;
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

// What one node adds to a head's candidates: `effect:<kind>`, a measured module a call goes through, `global:<name>`, or null.
function candidateOf(node, parent, { bindings, free }) {
  const bound = boundAt(node, parent, bindings);
  const effect = effectAt(node, parent) || (bound && bound.effect);
  if (effect) return `effect:${effect}`;
  if (bound && bound.module) return bound.module;
  return isBareCall(node, parent) && free(node.name) ? `global:${node.name}` : null;
}

function candidatesIn(nodes, context) {
  const out = [];
  const walkNode = (node, parent) => {
    const found = candidateOf(node, parent, context);
    if (found) out.push(found);
    for (const child of children(node)) walkNode(child, node);
  };
  nodes.forEach((node) => walkNode(node, null));
  return out;
}

function calleeRoot(callee) {
  let root = callee;
  while (root.type === 'MemberExpression') root = root.object;
  return root;
}

const localName = (call, root) => (call.callee.type === 'MemberExpression' ? call.callee.property.name : root.name);

// The module a decided call goes through: its import's, else `global:<name>` (a free bare call) or `local:<name>`.
function moduleOf(call, root, bound, { free }) {
  if (bound && bound.module) return bound.module;
  const isGlobal = !bound && call.callee === root && free(root.name);
  return `${isGlobal ? 'global' : 'local'}:${localName(call, root)}`;
}

function decidedCall(call, context) {
  const root = calleeRoot(call.callee);
  if (root.type !== 'Identifier' || !plainValue(call) || effectAt(call.callee, call)) return null;
  const bound = context.bindings.get(root.name);
  return bound && bound.effect ? null : { call, module: moduleOf(call, root, bound, context) };
}

// The expression a decided value looks through (a member's object, a non-null's, an await's or a negation's operand), or null.
function operand(e) {
  if (e.type === 'MemberExpression') return e.object;
  if (e.type === 'TSNonNullExpression') return e.expression;
  return e.type === 'AwaitExpression' || (e.type === 'UnaryExpression' && e.operator === '!') ? e.argument : null;
}

function decided(e, depth, context) {
  if (!e || depth > 6) return null;
  if (e.type === 'CallExpression') return decidedCall(e, context);
  if (e.type === 'Identifier') return context.consts.has(e.name) ? decided(context.consts.get(e.name), depth + 1, context) : null;
  const inner = operand(e);
  return inner ? decided(inner, depth + 1, context) : null;
}

function ifHead(statement, context) {
  const on = decided(statement.test, 0, context);
  const arms = [statement.consequent, statement.alternate].filter(Boolean);
  return on && arms.every(straight) ? { on, branches: 1, arms: arms.map((arm) => candidatesIn([arm], context)) } : null;
}

function switchHead(statement, context) {
  const on = decided(statement.discriminant, 0, context);
  const plainCases = statement.cases.every((c) => plainValue(c.test) && c.consequent.every(straight));
  return on && plainCases
    ? { on, branches: statement.cases.filter((c) => c.test).length, arms: statement.cases.map((c) => candidatesIn(c.consequent, context)) }
    : null;
}

function headOf(statement, context) {
  if (statement.type === 'IfStatement') return ifHead(statement, context);
  return statement.type === 'SwitchStatement' ? switchHead(statement, context) : null;
}

const bodyOf = (fn) => (fn.body && fn.body.type === 'BlockStatement' ? fn.body.body : []);

function recordConsts(statement, consts) {
  for (const d of statement.declarations) if (d.id.type === 'Identifier' && d.init) consts.set(d.id.name, d.init);
}

// `bindings` the file's import bindings, `free(name)` whether a bare name is declared in no scope around the function.
function dispatchOf(fn, bindings, free) {
  const context = { bindings, free, consts: new Map() };
  const heads = [];
  let since = [];
  for (const statement of bodyOf(fn)) {
    if (statement.type === 'VariableDeclaration') recordConsts(statement, context.consts);
    const head = headOf(statement, context);
    if (head) {
      heads.push({ call: head.on.module, branches: head.branches, arms: head.arms, before: candidatesIn([...since, head.on.call], context) });
      since = [];
    } else since.push(statement);
  }
  return heads;
}

module.exports = { dispatchOf, plainValue };
