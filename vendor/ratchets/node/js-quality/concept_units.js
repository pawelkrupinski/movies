// THE JS/TS FRONT END of the concept measure (python/ratchets/concept_units.py documents a unit and its normalised shape):
// every function of a JS/TS/Svelte source (declarations, methods, accessors, constructors, function expressions, arrows),
// parsed by the pinned `typescript` (a .svelte file's <script> blocks, lines kept), as JSON
// `[{file, name, start, end, shape, lines, bound, literals, statements, logic}]`. As the Python front end reads it:
//
//   bound      every name a function binds (parameters, variable / catch / function-declaration names, destructured ones
//              included) is a placeholder `$0`, `$1`, ... by first appearance; free names and member names stay as written
//   literals   their kind: `<str>` (a template's text parts too), `<num>`, `<bool>`, `<null>`; `literals` their texts
//   left out   types (annotations, type arguments, `as` targets, interfaces), decorators, the function's own name
//   canonical  the two operands of a lone `===` / `!==` / `==` / `!=`, ordered by their shape with every bound name one placeholder
//   logic      a decision, a loop or a computation (a binary operator other than `=` / `,`, a `!`, an element access)
//
//   node concept_units.js --root DIR --out FILE.json FILE...     exit 2 when a file could not be read
'use strict';

const fs = require('node:fs');
const path = require('node:path');
const ts = require('./pinned_typescript');
const { argumentsOf } = require('./arguments');
const { scriptsOf } = require('./clones');
const { isLogic: isFamilyLogic } = require('./family_typescript');

const { SyntaxKind } = ts;
const Symmetric = new Set([SyntaxKind.EqualsEqualsEqualsToken, SyntaxKind.ExclamationEqualsEqualsToken, SyntaxKind.EqualsEqualsToken,
  SyntaxKind.ExclamationEqualsToken]);
const Literals = new Map([[SyntaxKind.StringLiteral, '<str>'], [SyntaxKind.NoSubstitutionTemplateLiteral, '<str>'],
  [SyntaxKind.TemplateHead, '<str>'], [SyntaxKind.TemplateMiddle, '<str>'], [SyntaxKind.TemplateTail, '<str>'],
  [SyntaxKind.RegularExpressionLiteral, '<str>'], [SyntaxKind.NumericLiteral, '<num>'], [SyntaxKind.BigIntLiteral, '<num>'],
  [SyntaxKind.TrueKeyword, '<bool>'], [SyntaxKind.FalseKeyword, '<bool>'], [SyntaxKind.NullKeyword, '<null>']]);

const lineOf = (source, position) => source.getLineAndCharacterOfPosition(position).line + 1;
const isFunction = (node) => ts.isFunctionDeclaration(node) || ts.isMethodDeclaration(node) || ts.isFunctionExpression(node)
  || ts.isArrowFunction(node) || ts.isConstructorDeclaration(node) || ts.isGetAccessorDeclaration(node) || ts.isSetAccessorDeclaration(node);
const isTypeOnly = (node) => ts.isTypeNode(node) || ts.isTypeParameterDeclaration(node) || ts.isInterfaceDeclaration(node)
  || ts.isTypeAliasDeclaration(node) || ts.isDecorator(node) || ts.isModifier(node);
const isMember = (node, parent) => parent && parent.name === node && (ts.isPropertyAccessExpression(parent)
  || ts.isPropertyAssignment(parent) || ts.isMethodDeclaration(parent) || ts.isPropertyDeclaration(parent));

function bindingNames(name, into) {
  if (!name) return;
  if (ts.isIdentifier(name)) into.add(name.text);
  else for (const element of name.elements || []) if (!ts.isOmittedExpression(element)) bindingNames(element.name, into);
}

// The names a function binds anywhere in it.
function boundNames(fn) {
  const found = new Set();
  const visit = (node) => {
    if (ts.isParameter(node) || ts.isVariableDeclaration(node) || ts.isBindingElement(node)) bindingNames(node.name, found);
    else if ((ts.isFunctionDeclaration(node) || ts.isClassDeclaration(node)) && node.name) found.add(node.name.text);
    else if (ts.isCatchClause(node) && node.variableDeclaration) bindingNames(node.variableDeclaration.name, found);
    ts.forEachChild(node, visit);
  };
  for (const parameter of fn.parameters) bindingNames(parameter.name, found);
  visit(fn.body);
  return found;
}

class Shaper {
  constructor(source, bound) {
    this.source = source;
    this.bound = bound;
    this.order = [];
    this.literals = [];
  }

  name(text) {
    if (!this.bound.has(text)) return text;
    if (!this.order.includes(text)) this.order.push(text);
    return `$${this.order.indexOf(text)}`;
  }

  leaf(node) {
    if (Literals.has(node.kind)) {
      this.literals.push(node.text === undefined ? node.getText(this.source) : node.text);
      return Literals.get(node.kind);
    }
    if (!ts.isIdentifier(node) && !ts.isPrivateIdentifier(node)) return null;
    return isMember(node, node.parent) ? `.${node.text}` : this.name(node.text);
  }

  anonymous(node) {
    const tokens = [];
    new Shaper(this.source, this.bound).walk(node, tokens);
    return tokens.map(([token]) => (token.startsWith('$') ? '$' : token)).join(' ');
  }

  children(node) {
    if (ts.isBinaryExpression(node) && Symmetric.has(node.operatorToken.kind)) {
      const [left, right] = [node.left, node.right].map((side) => [this.anonymous(side), side]).sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
      return [left[1], node.operatorToken, right[1]];
    }
    const out = [];
    ts.forEachChild(node, (child) => { if (!isTypeOnly(child)) out.push(child); });
    return out;
  }

  walk(node, into) {
    const line = lineOf(this.source, node.getStart(this.source));
    const leaf = this.leaf(node);
    if (leaf !== null) {
      into.push([leaf, line]);
      return;
    }
    into.push([SyntaxKind[node.kind], line]);
    for (const child of this.children(node)) this.walk(child, into);
  }
}

// The family reader's logic (a branch, a loop, a computation), and an element access: a lookup is a computation here, as the
// Python front end counts a subscript.
const isLogic = (node) => isFamilyLogic(node) || ts.isElementAccessExpression(node);

// The statements of a body (an arrow's expression body is one) and whether it holds logic.
function counts(body) {
  let statements = ts.isBlock(body) ? 0 : 1;
  let logic = false;
  const visit = (node) => {
    if (/Statement$/.test(SyntaxKind[node.kind]) && !ts.isBlock(node)) statements += 1;
    if (isLogic(node)) logic = true;
    ts.forEachChild(node, visit);
  };
  visit(body);
  return { statements, logic };
}

// The variable or property a function expression is assigned to, else none.
function assignedName(fn) {
  const parent = fn.parent;
  const holder = parent && (ts.isVariableDeclaration(parent) || ts.isPropertyAssignment(parent) || ts.isPropertyDeclaration(parent));
  return holder && ts.isIdentifier(parent.name) ? parent.name.text : null;
}

const hasOwnName = (fn) => fn.name && (ts.isIdentifier(fn.name) || ts.isPrivateIdentifier(fn.name) || ts.isStringLiteral(fn.name));

// A function's own name: its declared one, the variable or property an expression is assigned to, else `<anonymous>@<line>`.
function ownName(fn, source) {
  if (ts.isConstructorDeclaration(fn)) return 'constructor';
  if (hasOwnName(fn)) return fn.name.text;
  return assignedName(fn) || `<anonymous>@${lineOf(source, fn.getStart(source))}`;
}

function unitOf(file, source, fn, qualified) {
  const shaper = new Shaper(source, boundNames(fn));
  for (const parameter of fn.parameters) bindingNames(parameter.name, { add: (name) => shaper.name(name) });
  const tokens = [];
  for (const parameter of fn.parameters) if (parameter.initializer) shaper.walk(parameter.initializer, tokens);
  const body = ts.isBlock(fn.body) ? fn.body.statements : [fn.body];
  for (const statement of body) shaper.walk(statement, tokens);
  return {
    file, name: qualified, start: lineOf(source, fn.getStart(source)), end: lineOf(source, fn.getEnd()),
    shape: tokens.map(([token]) => token), lines: tokens.map(([, line]) => line),
    bound: shaper.order, literals: shaper.literals, ...counts(fn.body),
  };
}

function sourceOf(file, text) {
  const read = file.endsWith('.svelte') ? scriptsOf(text) : { text, extension: path.extname(file).slice(1) };
  const kind = /tsx$/.test(read.extension) ? ts.ScriptKind.TSX : /jsx$/.test(read.extension) ? ts.ScriptKind.JSX
    : /^[cm]?ts$/.test(read.extension) ? ts.ScriptKind.TS : ts.ScriptKind.JS;
  return ts.createSourceFile(file, read.text, ts.ScriptTarget.Latest, true, kind);
}

// Every function of one source, qualified by its classes and holders.
function unitsOf(file, text) {
  const source = sourceOf(file, text);
  // a source that does not parse is not measured: the units read from its recovered tree would hide what it holds
  const [broken] = source.parseDiagnostics;
  if (broken) throw new Error(`line ${lineOf(source, broken.start)}: ${ts.flattenDiagnosticMessageText(broken.messageText, '\n')}`);
  const found = [];
  const visit = (node, prefix) => {
    if (isFunction(node) && node.body) {
      const qualified = prefix + ownName(node, source);
      found.push(unitOf(file, source, node, qualified));
      ts.forEachChild(node, (child) => visit(child, `${qualified}.`));
    } else if (ts.isClassLike(node)) {
      ts.forEachChild(node, (child) => visit(child, `${prefix}${node.name ? node.name.text : 'class'}.`));
    } else {
      ts.forEachChild(node, (child) => visit(child, prefix));
    }
  };
  visit(source, '');
  return found;
}

function main(argv) {
  const { at, files } = argumentsOf(argv, ['--root', '--out']);
  const root = at('--root');
  const units = [];
  for (const file of files) {
    try {
      units.push(...unitsOf(file, fs.readFileSync(path.join(root, file), 'utf8')));
    } catch (error) {
      process.stderr.write(`concept_units: ${file}: not read (${error.message})\n`);
      process.exitCode = 2;
    }
  }
  fs.writeFileSync(at('--out'), JSON.stringify(units));
}

if (require.main === module) main(process.argv.slice(2));

module.exports = { unitsOf };
