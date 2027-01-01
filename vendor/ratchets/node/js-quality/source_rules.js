// THE JS/TS SOURCE RULES, each limit 0, read from the parsers facts.js uses (flag_rules.js and usage_rules.js hold the
// others), each a count per file:
//   swallowed-error  a `catch` clause, or a `.catch(handler)`, that neither uses the caught error, rethrows, logs, nor yields a
//                    named failure (a name or a text saying fail, error, invalid, ...; `ok: false`). A comment excuses nothing.
//   partial-call     TS `x!` and `x as T` / `<T>x` (not `as const`, not a widening `as unknown`); a chain of casts counts once.
//   string-id        TS: a parameter or a field named for an entity's id (`walletId`, `txIds`) typed a bare `string` / `number` or
//                    a collection of one. Not a field of a wire, row or configuration shape (by its type's name or its file).
'use strict';

const { parse, parsedEach, walk } = require('./facts');
const { svelteTree } = require('./svelte_parse');
const { FlagRules } = require('./flag_rules');
const { UsageRules, suppressions } = require('./usage_rules');

const Failure = /fail|error|invalid|unavailable|unreadable|refused|broken|rejected|problem|incomplete|denied|unsupported|offline|unreachable|unchecked|unknown|could not|couldn't|cannot|can't/i;
const LogMethods = /^(log|warn|error|info|debug|trace|report|captureException|captureMessage|recordError)$/;

const isLog = (node) => node.type === 'CallExpression' && node.callee.type === 'MemberExpression'
  && LogMethods.test(node.callee.property.name || '');

const isNotOk = (node) => node.type === 'Property' && node.key.type === 'Identifier' && /^(ok|success)$/.test(node.key.name)
  && node.value.type === 'Literal' && node.value.value === false;

// The text a node names something with: an identifier's name, a string's or a template's text.
function namedText(node) {
  if (node.type === 'Identifier' || node.type === 'JSXIdentifier') return node.name;
  if (node.type === 'Literal') return typeof node.value === 'string' ? node.value : '';
  return node.type === 'TemplateElement' ? node.value.raw : '';
}

const boundNames = (pattern) => {
  const names = new Set();
  if (pattern) walk(pattern, (node) => { if (node.type === 'Identifier') names.add(node.name); });
  return names;
};

// Whether a handler's body makes the error seen.
function handles(body, error) {
  let seen = false;
  walk(body, (node) => {
    seen = seen || node.type === 'ThrowStatement' || isLog(node) || isNotOk(node)
      || (node.type === 'Identifier' && error.has(node.name)) || Failure.test(namedText(node));
    return !seen;
  });
  return seen;
}

const isFunctionNode = (node) => node.type === 'ArrowFunctionExpression' || node.type === 'FunctionExpression';

// `.catch(handler)`: a function handler is judged by its body; `noop` and `undefined` drop the error; any other reference is handed it.
function silentHandler(node) {
  const callee = node.callee;
  if (callee.type !== 'MemberExpression' || callee.computed || callee.property.name !== 'catch' || node.arguments.length !== 1) return false;
  const [handler] = node.arguments;
  if (isFunctionNode(handler)) return !handles(handler.body, new Set(handler.params.flatMap((p) => [...boundNames(p)])));
  return handler.type === 'Identifier' && /^(noop|undefined)$/i.test(handler.name);
}

function swallowed(node) {
  if (node.type === 'CatchClause') return handles(node.body, boundNames(node.param)) ? null : 'catch drops the error';
  return node.type === 'CallExpression' && silentHandler(node) ? '.catch() drops the error' : null;
}

const isCast = (node) => node.type === 'TSAsExpression' || node.type === 'TSTypeAssertion' || node.type === 'TSNonNullExpression';

const isSafeCast = (node) => {
  const type = node.typeAnnotation;
  if (!type) return false;
  if (type.type === 'TSUnknownKeyword') return true;
  return type.type === 'TSTypeReference' && type.typeName.name === 'const';
};

// A cast directly under a cast is the same unchecked step: the outer one counts.
function partial(node, parent) {
  if (!isCast(node) || isSafeCast(node) || (parent && isCast(parent) && !isSafeCast(parent))) return null;
  return node.type === 'TSNonNullExpression' ? 'x!' : 'as cast';
}

const IdName = /^[a-z][A-Za-z0-9]*[a-z0-9]Ids?$/;
const NotEntity = /^(instance|test|element|dom|html|input|label|description|title|timeout|interval|timer|frame|animationFrame)Ids?$/;
const ShapeName = /(Row|Record|Config|Settings|Configuration|View|Request|Response|Dto|DTO|Wire|Payload|Body|Json|JSON)$/;
const WirePath = /(^|\/)(api|wire|dto|contracts?|generated)\/|\.(dto|wire|generated|contract)\.[cm]?tsx?$/;
const Bare = new Set(['TSStringKeyword', 'TSNumberKeyword', 'TSBigIntKeyword']);
const Collections = new Set(['Array', 'ReadonlyArray', 'Set', 'ReadonlySet']);
const Absent = new Set(['TSNullKeyword', 'TSUndefinedKeyword']);

const isBareUnion = (types) => {
  const present = types.filter((t) => !Absent.has(t.type));
  return present.length > 0 && present.every(isBare);
};

const isBareCollection = (type) => {
  const args = type.typeArguments || type.typeParameters;
  return type.type === 'TSTypeReference' && Collections.has(type.typeName.name) && Boolean(args) && isBare(args.params[0]);
};

function isBare(type) {
  if (!type) return false;
  if (Bare.has(type.type)) return true;
  if (type.type === 'TSArrayType') return isBare(type.elementType);
  if (type.type === 'TSTypeOperator') return isBare(type.typeAnnotation);
  return type.type === 'TSUnionType' ? isBareUnion(type.types) : isBareCollection(type);
}

const ParameterWrappers = new Set(['TSParameterProperty', 'RestElement']);

const isParameter = (node, parent) => ParameterWrappers.has(parent.type)
  || (parent.params || parent.parameters || []).includes(node)
  || (parent.type === 'AssignmentPattern' && parent.left === node);

// The name and declared type of a field or a parameter a node declares, if it declares one.
function declaration(node, parent) {
  if (node.type === 'TSPropertySignature' || node.type === 'PropertyDefinition') {
    return { name: node.key.name, type: node.typeAnnotation, field: true };
  }
  if (node.type !== 'Identifier' || !node.typeAnnotation || !parent) return null;
  return isParameter(node, parent) ? { name: node.name, type: node.typeAnnotation, field: false } : null;
}

// The name of the type, class or alias holding a node ('' for an inline literal type nothing names).
function holderName(ancestors) {
  const holder = [...ancestors].reverse().find((a) => /^(TSInterfaceDeclaration|TSTypeAliasDeclaration|ClassDeclaration)$/.test(a.type));
  return holder && holder.id ? holder.id.name : '';
}

function stringId(node, ancestors, file) {
  const found = declaration(node, ancestors[ancestors.length - 1]);
  if (!found || !found.type || typeof found.name !== 'string') return null;
  if (!IdName.test(found.name) || NotEntity.test(found.name) || !isBare(found.type.typeAnnotation)) return null;
  if (found.field && (WirePath.test(file) || ShapeName.test(holderName(ancestors)))) return null;
  return `${found.name}: bare id`;
}

const Rules = [
  ['swallowed-error', (node) => swallowed(node)],
  ['partial-call', (node, ancestors) => partial(node, ancestors[ancestors.length - 1])],
  ['string-id', stringId],
  ...FlagRules,
  ...UsageRules,
];
const SourceKinds = [...Rules.map(([kind]) => kind), 'suppress-warnings'];

// What a rule found at one node: a single finding's text, or a list of findings (each maybe keyed below the file).
const listed = (found) => (typeof found === 'string' ? [{ what: found }] : found || []);

const childrenOf = (node) => {
  const out = [];
  walk(node, (child) => {
    if (child === node) return true;
    out.push(child);
    return false;
  });
  return out;
};

// Every finding of one tree.
function findingsIn(file, tree) {
  const found = [];
  const ancestors = [];
  const visit = (node) => {
    for (const [kind, rule] of Rules) {
      for (const each of listed(rule(node, ancestors, file))) found.push({ file, kind, line: node.loc.start.line, ...each });
    }
    ancestors.push(node);
    for (const child of childrenOf(node)) visit(child);
    ancestors.pop();
  };
  visit(tree);
  return found;
}

// Every finding of `files`, and the files that did not parse.
function sourceFindings(files, texts) {
  const treeOf = (file, parsers) => (file.endsWith('.svelte') ? svelteTree(texts.get(file)) : parse(file, texts.get(file), parsers));
  const { results, unparsed } = parsedEach(files, (file, parsers) => findingsIn(file, treeOf(file, parsers)));
  return { findings: [...results.flat(), ...files.flatMap((file) => suppressions(file, texts.get(file)))], unparsed };
}

module.exports = { sourceFindings, SourceKinds };
