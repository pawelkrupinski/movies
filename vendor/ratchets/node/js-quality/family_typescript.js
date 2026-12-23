// THE TYPESCRIPT READER of the family measure (family_facts.js's `typescript` dialect): each interface, object type, class and
// typed object literal of a JS/TS/Svelte source, with what ratchets/families.py reads of it, parsed by the pinned
// `typescript` (a .svelte file's <script> blocks, lines kept). Its own rules, read before the measure sees them:
//
//   abstract   an interface or an object type (`type X = { ... }`), an `abstract class`, or a class with a method that only
//              throws (`throw new Error("not implemented")`): JS has no other spelling
//   abstract members  an interface's or object type's members (methods and properties alike, as Scala counts an abstract
//              `val`), an abstract class's `abstract` ones; a data shape implemented by plain object literals is a registry
//   parents    a class's `extends` / `implements`, an interface's `extends`, an object type's intersected names
//   anonymous  an object literal written as a type: `const x: T = {...}`, `{...} satisfies T`, `{...} as T`, returned from a
//              function declaring `: T` (or `: Promise<T>`); its id is `<path>:<line>`, any other `<path>:<Scope.Name>`
//   wrapped    the types a member may hold: a class's constructor parameters, an interface's members' types, an object
//              literal's enclosing function's parameters
//   helpers    its methods (and function-valued properties), each with its body's tokens; a constructor is none
//   logic      the lines holding LOGIC: a branch (if, ternary, switch and its cases, try/catch), a loop, or a computation (a
//              binary operator other than `=` and `,`, a `!`, a compound assignment)
//
// Resolving is here too (`resolved`): a written name means the one type of that simple name, else the one in the writing type's
// file, else the one its file imports from a relative module; none when ambiguous or unknown. A member WRAPS a type by name,
// as this reader always read it: every type of the wrapped name.
'use strict';

const path = require('node:path');
const ts = require('./pinned_typescript');
const { scriptsOf } = require('./clones');

const { SyntaxKind } = ts;
const Loops = new Set([SyntaxKind.ForStatement, SyntaxKind.ForInStatement, SyntaxKind.ForOfStatement, SyntaxKind.WhileStatement,
  SyntaxKind.DoStatement]);
const Branches = new Set([SyntaxKind.IfStatement, SyntaxKind.ConditionalExpression, SyntaxKind.SwitchStatement, SyntaxKind.CaseClause,
  SyntaxKind.DefaultClause, SyntaxKind.TryStatement, SyntaxKind.CatchClause]);
const DataOperators = new Set([SyntaxKind.EqualsToken, SyntaxKind.CommaToken]);

const lineOf = (source, position) => source.getLineAndCharacterOfPosition(position).line + 1;

// Whether a node holds logic, by its structure alone.
function isLogic(node) {
  if (Branches.has(node.kind) || Loops.has(node.kind)) return true;
  if (ts.isBinaryExpression(node)) return !DataOperators.has(node.operatorToken.kind);
  return ts.isPrefixUnaryExpression(node) && node.operator === SyntaxKind.ExclamationToken;
}

function logicLines(source, node) {
  const lines = new Set();
  const visit = (at) => {
    if (isLogic(at)) lines.add(lineOf(source, at.getStart(source)));
    ts.forEachChild(at, visit);
  };
  visit(node);
  return [...lines].sort((a, b) => a - b);
}

// A type reference's name as written, its arguments dropped (`Sender`, `ns.Sender`); a `Promise<T>` is T's.
function referenced(type) {
  if (!type || !ts.isTypeReferenceNode(type)) return null;
  const name = type.typeName.getText();
  if (name === 'Promise' && type.typeArguments && type.typeArguments.length === 1) return referenced(type.typeArguments[0]);
  return name;
}

const heritageName = (expression) => expression.expression.getText();

// The tokens of a text, comments and whitespace left out.
function textTokens(text) {
  const scanner = ts.createScanner(ts.ScriptTarget.Latest, true, ts.LanguageVariant.Standard, text);
  const out = [];
  for (let kind = scanner.scan(); kind !== SyntaxKind.EndOfFileToken; kind = scanner.scan()) out.push(scanner.getTokenText());
  return out;
}

// A source's tokens as the clone measure reads them: text, line, and the columns each starts and ends at.
function sourceTokens(source) {
  const scanner = ts.createScanner(ts.ScriptTarget.Latest, true, ts.LanguageVariant.Standard, source.text);
  const out = [];
  for (let kind = scanner.scan(); kind !== SyntaxKind.EndOfFileToken; kind = scanner.scan()) {
    const start = source.getLineAndCharacterOfPosition(scanner.getTokenStart());
    out.push([scanner.getTokenText(), start.line + 1]);
  }
  return out;
}

const isFunctionValued = (node) => node.initializer && (ts.isArrowFunction(node.initializer) || ts.isFunctionExpression(node.initializer));

function bodyOf(member) {
  if (ts.isMethodDeclaration(member)) return member.body;
  return (ts.isPropertyAssignment(member) || ts.isPropertyDeclaration(member)) && isFunctionValued(member) ? member.initializer.body : null;
}

// A member's methods and function-valued properties (no constructor), each with its body's tokens.
function helpersOf(source, members) {
  return members.filter((m) => bodyOf(m) && m.name).map((m) => ({
    name: m.name.getText(source),
    line: lineOf(source, m.getStart(source)),
    end: lineOf(source, m.getEnd()),
    tokens: textTokens(bodyOf(m).getText(source)),
  }));
}

const throwsOnly = (method) => method.body && method.body.statements.length === 1 && ts.isThrowStatement(method.body.statements[0]);
const isAbstractMember = (m) => ts.getCombinedModifierFlags(m) & ts.ModifierFlags.Abstract || (ts.isMethodDeclaration(m) && throwsOnly(m));
const declaredNames = (source, members) => members.filter((m) => m.name).map((m) => m.name.getText(source));

function constructorTypes(node) {
  const ctor = node.members.find(ts.isConstructorDeclaration);
  return ctor ? ctor.parameters.map((p) => referenced(p.type)).filter(Boolean) : [];
}

// The parameter types of the function an object literal is returned from (a factory wrapping another instance).
function enclosingParameterTypes(node) {
  for (let up = node.parent; up; up = up.parent) {
    if (ts.isFunctionLike(up)) return (up.parameters || []).map((p) => referenced(p.type)).filter(Boolean);
  }
  return [];
}

// The type an object literal is written as, or null: its declaration's, `satisfies` / `as`, or its function's return.
function writtenType(node) {
  let at = node;
  while (ts.isParenthesizedExpression(at.parent)) at = at.parent;
  const parent = at.parent;
  if (ts.isVariableDeclaration(parent) && parent.initializer === at) return referenced(parent.type);
  if (ts.isSatisfiesExpression(parent) || ts.isAsExpression(parent)) return referenced(parent.type);
  if (ts.isArrowFunction(parent) && parent.body === at) return referenced(parent.type);
  return ts.isReturnStatement(parent) ? returnedType(parent) : null;
}

// The type of the function a `return` statement is in, or null.
function returnedType(statement) {
  for (let up = statement.parent; up; up = up.parent) if (ts.isFunctionLike(up)) return referenced(up.type);
  return null;
}

function typeDef(context, node, fields) {
  const { source, scope, file } = context;
  const name = fields.name || '';
  const start = lineOf(source, node.getStart(source));
  return { id: `${file}:${name ? [...scope, name].join('.') : start}`, path: file, name, start, end: lineOf(source, node.getEnd()), open: true,
    imports: context.imports, logicLines: logicLines(source, node), defs: fields.helpers.length, ...fields };
}

function classDef(context, node) {
  const { source } = context;
  const abstractMembers = node.members.filter(isAbstractMember).length;
  const isAbstract = Boolean(ts.getCombinedModifierFlags(node) & ts.ModifierFlags.Abstract) || abstractMembers > 0;
  return typeDef(context, node, { name: node.name ? node.name.getText(source) : '', abstract: isAbstract, abstractMembers,
    written: (node.heritageClauses || []).flatMap((c) => c.types.map(heritageName)), wraps: constructorTypes(node),
    declared: declaredNames(source, node.members), helpers: helpersOf(source, node.members) });
}

function interfaceDef(context, node, members, written) {
  const { source } = context;
  return typeDef(context, node, { name: node.name.getText(source), abstract: true, abstractMembers: members.length, written,
    wraps: members.map((m) => referenced(m.type)).filter(Boolean), declared: declaredNames(source, members), helpers: [] });
}

function objectDef(context, node, typeName) {
  const { source } = context;
  return typeDef(context, node, { name: '', abstract: false, abstractMembers: 0, written: [typeName],
    wraps: enclosingParameterTypes(node), declared: declaredNames(source, node.properties), helpers: helpersOf(source, node.properties) });
}

// A `type X = { ... }` or `type X = A & { ... }`: its object members and the names it intersects.
function aliasParts(node) {
  const parts = ts.isIntersectionTypeNode(node.type) ? node.type.types : [node.type];
  const literals = parts.filter(ts.isTypeLiteralNode);
  return literals.length ? { members: literals.flatMap((l) => l.members), written: parts.map(referenced).filter(Boolean) } : null;
}

function definitionOf(context, node) {
  if (ts.isClassDeclaration(node) || ts.isClassExpression(node)) return classDef(context, node);
  if (ts.isInterfaceDeclaration(node)) {
    return interfaceDef(context, node, node.members, (node.heritageClauses || []).flatMap((c) => c.types.map(heritageName)));
  }
  if (ts.isTypeAliasDeclaration(node)) {
    const parts = aliasParts(node);
    return parts && interfaceDef(context, node, parts.members, parts.written);
  }
  if (!ts.isObjectLiteralExpression(node)) return null;
  const typeName = writtenType(node);
  return typeName && objectDef(context, node, typeName);
}

// What a module imports by name: local name -> the module specifier and name it comes from.
function importsOf(source) {
  const out = {};
  for (const statement of source.statements) {
    const bindings = ts.isImportDeclaration(statement) && statement.importClause && statement.importClause.namedBindings;
    if (!bindings || !ts.isNamedImports(bindings)) continue;
    for (const element of bindings.elements) {
      out[element.name.text] = { from: statement.moduleSpecifier.text, name: (element.propertyName || element.name).text };
    }
  }
  return out;
}

const scriptKind = (file) => (/\.(ts|mts|cts|svelte)$/.test(file) ? ts.ScriptKind.TS : ts.ScriptKind.JS);

// Every type definition of one source (a .svelte file's script blocks), at any depth, and its tokens.
function typesOf(file, text) {
  const code = file.endsWith('.svelte') ? scriptsOf(text).text : text;
  const source = ts.createSourceFile(file, code, ts.ScriptTarget.Latest, true, scriptKind(file));
  const types = [];
  const imports = importsOf(source);
  const visit = (node, scope) => {
    const def = definitionOf({ source, file, scope, imports }, node);
    if (def) types.push(def);
    const inner = def && def.name ? [...scope, def.name] : scope;
    ts.forEachChild(node, (child) => visit(child, inner));
  };
  visit(source, []);
  return { types, tokens: sourceTokens(source) };
}

// The module a relative specifier names, extension dropped (`./transport.js` from `a/b.ts` is `a/transport`).
const moduleOf = (file) => file.replace(/\.(d\.ts|ts|mts|cts|js|mjs|cjs|svelte)$/, '').replace(/\/index$/, '');

const simpleName = (written) => written.split('.').pop();

class Resolver {
  constructor(types) {
    this.bySimpleName = new Map();
    for (const t of types.filter((type) => type.name)) this.bySimpleName.set(t.name, [...(this.bySimpleName.get(t.name) || []), t]);
  }

  candidates(written) {
    return this.bySimpleName.get(simpleName(written)) || [];
  }

  // Where a written name resolves: the one type of that simple name; else the one in `from`'s own file; else the one its file
  // imports from a relative module; null when ambiguous or unknown.
  resolve(written, from) {
    const candidates = this.candidates(written);
    if (candidates.length <= 1) return candidates[0] || null;
    const local = candidates.filter((c) => c.path === from.path);
    if (local.length === 1) return local[0];
    const imported = from.imports[simpleName(written)];
    if (!imported || !imported.from.startsWith('.')) return null;
    const target = moduleOf(path.posix.join(path.posix.dirname(from.path), imported.from));
    const found = candidates.filter((c) => c.name === imported.name && moduleOf(c.path) === target);
    return found.length === 1 ? found[0] : null;
  }
}

// The types with their `parents` (the ids they resolve to, themselves left out) and `wrapped` (every type of a wrapped name).
function resolved(types) {
  const resolver = new Resolver(types);
  return types.map((t) => ({
    ...t,
    parents: t.written.map((w) => resolver.resolve(w, t)).filter((p) => p && p !== t).map((p) => p.id),
    wrapped: t.wraps.flatMap((w) => resolver.candidates(w).map((c) => c.id)),
  }));
}

module.exports = { typesOf, resolved, logicLines, isLogic };
