// THE FLAG, DURATION AND DEFAULT RULES for JS/TS (node/js-quality/source_rules.js runs them), each limit 0:
//   boolean-parameter  per function `<file>:<Class.method|name>`: its parameters typed `boolean` or defaulting to `true`/`false`.
//                      Only what another module can reach: not a `private` / `#` / `override` method, not a function nested in
//                      another, and in a module (a file with `import` / `export`) not an unexported function. A destructured
//                      props object is data, not a parameter.
//   default-boolean    a boolean parameter with a default, in any function.
//   magic-duration     a number written as a duration -- a `setTimeout` / `setInterval` / `sleep` / `AbortSignal.timeout`
//                      argument, or the value of a property, default or assignment named for a time (`timeoutMs`, `delay`,
//                      `ttlSeconds`) -- other than a `const` naming it. A `setTimeout(f, 0)` yields, it waits for nothing.
'use strict';

const isFunctionNode = (node) => /^(FunctionDeclaration|FunctionExpression|ArrowFunctionExpression)$/.test(node.type);

const isBooleanType = (type) => {
  if (!type) return false;
  if (type.type === 'TSTypeAnnotation') return isBooleanType(type.typeAnnotation);
  if (type.type === 'TSBooleanKeyword') return true;
  if (type.type !== 'TSUnionType') return false;
  const present = type.types.filter((t) => t.type !== 'TSNullKeyword' && t.type !== 'TSUndefinedKeyword');
  return present.length > 0 && present.every(isBooleanType);
};

const booleanLiteral = (node) => Boolean(node) && node.type === 'Literal' && typeof node.value === 'boolean';

// What a parameter says of being a Boolean, and of having a default.
function flagOf(parameter) {
  const inner = parameter.type === 'TSParameterProperty' ? parameter.parameter : parameter;
  if (inner.type !== 'AssignmentPattern') return { boolean: isBooleanType(inner.typeAnnotation), defaulted: false };
  return { boolean: booleanLiteral(inner.right) || isBooleanType(inner.left.typeAnnotation), defaulted: true };
}

const nameOf = (node) => (node && (node.name || (typeof node.value === 'string' ? node.value : ''))) || '';

const isModule = (program) => program.body.some((s) => /^(Import|Export)/.test(s.type));

// The top-level names a module exports by name: `export { a }`, `export default a`.
function exportedNames(program) {
  const names = new Set();
  for (const s of program.body) {
    if (s.type === 'ExportDefaultDeclaration' && s.declaration.type === 'Identifier') names.add(s.declaration.name);
    for (const specifier of (s.type === 'ExportNamedDeclaration' && s.specifiers) || []) names.add(nameOf(specifier.local));
  }
  return names;
}

const isHidden = (method) => method.accessibility === 'private' || method.override === true || method.key.type === 'PrivateIdentifier';

const isReachable = (name, ancestors) => {
  const program = ancestors[0];
  if (ancestors.some((a) => /^Export(Named|Default)Declaration$/.test(a.type))) return true;
  return !isModule(program) || exportedNames(program).has(name);
};

// A class member's name, `<Class>.<member>`.
function memberName(member, ancestors) {
  const owner = [...ancestors].reverse().find((a) => /^Class(Declaration|Expression)$/.test(a.type));
  return isHidden(member) ? null : `${owner && owner.id ? owner.id.name : 'class'}.${nameOf(member.key)}`;
}

// A top-level function's own name, or the constant's it is assigned to.
const functionName = (node, parent) => (node.id && node.id.name) || (parent.type === 'VariableDeclarator' ? nameOf(parent.id) : '');

// The declared function a node is, by its name: a class member or a top-level function; null for any other.
function declared(node, ancestors) {
  const parent = ancestors[ancestors.length - 1];
  if (!isFunctionNode(node) || !parent || ancestors.some(isFunctionNode)) return null;
  if (/^(MethodDefinition|PropertyDefinition)$/.test(parent.type)) return memberName(parent, ancestors);
  const name = functionName(node, parent);
  return name && isReachable(name, ancestors) ? name : null;
}

function booleanParameters(node, ancestors, file) {
  const name = declared(node, ancestors);
  if (!name) return null;
  const flags = node.params.filter((p) => flagOf(p).boolean);
  return flags.map(() => ({ what: 'boolean parameter', key: `${file}:${name}` }));
}

function booleanDefaults(node) {
  if (!isFunctionNode(node)) return null;
  return node.params.filter((p) => { const f = flagOf(p); return f.boolean && f.defaulted; }).map(() => ({ what: 'boolean default' }));
}

const TimeName = /(Ms|Millis|Milliseconds|Seconds|Secs|Minutes|Hours|Timeout|Interval|Delay|Ttl|TTL|Duration|MaxAge|_MS|_SECONDS)$|^(ms|timeout|interval|delay|ttl|duration|maxAge|staleTime|gcTime)$/;
const Sleepers = /^(sleep|delay|wait|timeout)$/;
const Timers = new Set(['setTimeout', 'setInterval']);

// A number written out, products and sums of numbers included (`24 * 60 * 60`).
function writtenNumber(node) {
  if (!node) return false;
  if (node.type === 'Literal') return typeof node.value === 'number' && node.value !== 0;
  return node.type === 'BinaryExpression' && writtenNumber(node.left) && writtenNumber(node.right);
}

const calleeName = (callee) => (callee.type === 'MemberExpression' ? nameOf(callee.property) : nameOf(callee));

// The argument of a call that says how long.
function timeArgument(call) {
  const name = calleeName(call.callee);
  if (Timers.has(name)) return call.arguments[1];
  const isAbort = call.callee.type === 'MemberExpression' && name === 'timeout';
  return isAbort || Sleepers.test(name) ? call.arguments[0] : null;
}

// The (name, value) a node gives a value under.
function named(node) {
  if (node.type === 'Property' || node.type === 'PropertyDefinition') return [nameOf(node.key), node.value];
  if (node.type === 'AssignmentPattern') return [nameOf(node.left), node.right];
  if (node.type !== 'AssignmentExpression') return null;
  return [node.left.type === 'MemberExpression' ? nameOf(node.left.property) : nameOf(node.left), node.right];
}

function magicDuration(node) {
  if (node.type === 'CallExpression') return writtenNumber(timeArgument(node)) ? [{ what: 'duration' }] : null;
  const found = named(node);
  return found && TimeName.test(found[0]) && writtenNumber(found[1]) ? [{ what: `duration ${found[0]}` }] : null;
}

const FlagRules = [
  ['boolean-parameter', booleanParameters],
  ['default-boolean', booleanDefaults],
  ['magic-duration', magicDuration],
];

module.exports = { FlagRules, calleeName, isFunctionNode };
