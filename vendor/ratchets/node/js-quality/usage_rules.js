// THE SUPPRESSION, LOOP-QUERY AND HAND-JSON RULES for JS/TS (node/js-quality/source_rules.js runs them), each a count per file
// (limit 0):
//   suppress-warnings  an `eslint-disable*`, `@ts-ignore`, `@ts-expect-error`, `@ts-nocheck` or `svelte-ignore` comment: in JS
//                      a suppression is a comment.
//   loop-query         an `await` inside a loop's body, or inside the callback of `map`, `forEach`, `flatMap`, `filter`,
//                      `reduce`, `some` or `every`: one round trip per element (a `for await`'s own
//                      iteration is no such await). Not a pacing `sleep` / `delay`.
//   hand-json          what `JSON.parse(...)` or a response's `.json()` yields, used undecoded: not handed straight to a
//                      decoder (`x.parse`, `decode...`, `parse...`, `validate...`, `from...`, `assert...`, `to...`), nor held in a
//                      name every use of which is. One held as `unknown` -- or handed to a `.then` callback that takes it as
//                      `unknown` -- is no reading of it: TypeScript makes its user check.
'use strict';

const { walk } = require('./facts');
const { calleeName, isFunctionNode } = require('./flag_rules');

const Suppression = /(?:\/\/|\/\*|<!--)[ \t]*(eslint-disable(?:-next-line|-line)?|@ts-ignore|@ts-expect-error|@ts-nocheck|svelte-ignore)\b/g;

const suppressions = (file, text) => [...text.matchAll(Suppression)]
  .map((m) => ({ file, kind: 'suppress-warnings', line: text.slice(0, m.index).split('\n').length, what: m[1] }));

const Loop = /^(For|ForIn|ForOf|While|DoWhile)Statement$/;
const Visitors = new Set(['map', 'forEach', 'flatMap', 'filter', 'reduce', 'some', 'every']);
const Pacing = /^(sleep|delay|wait|pause)$/;

const isVisit = (callback, call) => call && call.type === 'CallExpression' && call.arguments[0] === callback
  && call.callee.type === 'MemberExpression' && Visitors.has(call.callee.property.name);

// Whether `node` runs once per element: in a loop's body or a visitor's callback, up to the function holding it.
function repeated(node, ancestors) {
  let child = node;
  for (let i = ancestors.length - 1; i >= 0; i -= 1) {
    const parent = ancestors[i];
    if (Loop.test(parent.type) && parent.body === child) return true;
    if (isFunctionNode(parent)) return isVisit(parent, ancestors[i - 1]);
    child = parent;
  }
  return false;
}

const isPacing = (argument) => (argument.type === 'CallExpression' && Pacing.test(calleeName(argument.callee)))
  || (argument.type === 'NewExpression' && argument.callee.name === 'Promise');

const loopQuery = (node, ancestors) => (node.type === 'AwaitExpression' && !isPacing(node.argument) && repeated(node, ancestors)
  ? [{ what: 'await in a loop' }] : null);

const Decoder = /^(parse|safeParse|parseAsync|decode|validate|assert|from|to)([A-Z_]\w*)?$|(Schema|Decoder)$/;

const isRead = (node) => {
  if (node.type !== 'CallExpression' || node.callee.type !== 'MemberExpression') return false;
  const { object, property } = node.callee;
  if (object.name === 'JSON' && property.name === 'parse') return true;
  return property.name === 'json' && node.arguments.length === 0;
};

const isDecoderArgument = (node, parent) => Boolean(parent) && parent.type === 'CallExpression' && parent.arguments.includes(node)
  && !isRead(parent) && Decoder.test(calleeName(parent.callee));

// Every use of `name` under `scope` handed to a decoder (and at least one).
function decodedByName(name, scope) {
  const uses = [];
  const visit = (node, parent) => {
    if (node.type === 'Identifier' && node.name === name && parent && parent.type !== 'VariableDeclarator') uses.push([node, parent]);
    walk(node, (child) => { if (child === node) return true; visit(child, node); return false; });
  };
  visit(scope, null);
  return uses.length > 0 && uses.every(([node, parent]) => isDecoderArgument(node, parent));
}

const isUnknown = (type) => Boolean(type) && (type.type === 'TSUnknownKeyword' || (type.type === 'TSTypeAnnotation' && isUnknown(type.typeAnnotation)));

const heldUnknown = (value, parent) => (parent && parent.type === 'VariableDeclarator' && isUnknown(parent.id.typeAnnotation))
  || isUnknown(value.typeAnnotation);

const isThenOf = (member, read) => member?.type === 'MemberExpression' && member.object === read && member.property.name === 'then';

// `read.then((value: unknown) => ...)`: `member` is the `read.then`, `call` its call.
function thenUnknown(read, member, call) {
  if (!isThenOf(member, read) || call?.callee !== member) return false;
  const [callback] = call.arguments;
  return Boolean(callback) && isFunctionNode(callback) && isUnknown(callback.params[0]?.typeAnnotation);
}

// Whether the read's `value` goes somewhere that has to check it.
const isChecked = (value, parent, call) => heldUnknown(value, parent) || isDecoderArgument(value, parent) || thenUnknown(value, parent, call);

function handJson(node, ancestors) {
  if (!isRead(node)) return null;
  let value = node;
  let at = ancestors.length - 1;
  while (at >= 0 && /^(AwaitExpression|TSAsExpression|TSTypeAssertion|TSNonNullExpression)$/.test(ancestors[at].type)) value = ancestors[at--];
  const parent = ancestors[at];
  if (isChecked(value, parent, ancestors[at - 1])) return null;
  const scope = [...ancestors].reverse().find((a) => a.type === 'BlockStatement' || a.type === 'Program');
  const held = parent && parent.type === 'VariableDeclarator' && parent.id.type === 'Identifier' && decodedByName(parent.id.name, scope);
  return held ? null : [{ what: 'JSON used undecoded' }];
}

const UsageRules = [
  ['loop-query', loopQuery],
  ['hand-json', handJson],
];

module.exports = { UsageRules, suppressions };
