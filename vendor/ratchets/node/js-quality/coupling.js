// MODULE COUPLING: a module (one file) stands for the Scala class, its directory for the package.
//
// Two graphs, by how an area's files reach each other:
//  - IMPORTS (ES modules, CommonJS, TypeScript, Svelte): dependency-cruiser resolves every `import` / `require` / `export
//    ... from`; an edge is a resolved local file (packages from node_modules and node's core modules are not
//    counted); a scoped areas file's .svelte files compile through the pinned `svelte` and its `alias` rows map a
//    workspace import (`@scope/pkg/...`) that only node_modules would resolve;
//  - GLOBALS (classic browser scripts sharing one global scope): no imports exist, so each
//    file's `/* global a, b */` lines are its import list (ESLint's no-undef / no-redeclare keep them true) and a
//    name is resolved to the file that offers it -- its `/* exported ... */` line, or a top-level `function` of that
//    name. A name no file offers comes from the templates (`_sharedJsConfig`, the inline page scripts) and is counted
//    apart.
// Fan-out counts every module a module uses: JS has no data/collaborator split to read (the Scala fan-out counts
// collaborators only). Abstractness: a TypeScript module that exports only types and interfaces is abstract; plain
// JS has none, so a JS directory's distance is |I - 1|.
// A directory isolated from every other (Ca + Ce = 0) has no distance.
'use strict';

const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { execFileSync } = require('node:child_process');
const { object, list, text } = require('./decode');

// Strongly connected components of size > 1 (or a self-loop), by Tarjan's algorithm.
function cycles(nodes, edges) {
  let index = 0;
  const indices = new Map();
  const low = new Map();
  const onStack = new Set();
  const stack = [];
  const found = [];
  const visit = (node) => {
    indices.set(node, index);
    low.set(node, index);
    index += 1;
    stack.push(node);
    onStack.add(node);
    for (const next of edges.get(node) || []) {
      if (!indices.has(next)) {
        visit(next);
        low.set(node, Math.min(low.get(node), low.get(next)));
      } else if (onStack.has(next)) {
        low.set(node, Math.min(low.get(node), indices.get(next)));
      }
    }
    if (low.get(node) !== indices.get(node)) return;
    const component = [];
    let member;
    do {
      member = stack.pop();
      onStack.delete(member);
      component.push(member);
    } while (member !== node);
    if (component.length > 1 || (edges.get(node) || new Set()).has(node)) found.push(component.sort());
  };
  for (const node of nodes) if (!indices.has(node)) visit(node);
  return found;
}

const ResolvedExtensions = ['', '.ts', '.js', '.svelte', '.mjs', '.cjs', '/index.ts', '/index.js'];

// The measured file a dependency names: dependency-cruiser's resolution, or an alias's (`prefix` -> `directory`, resolved as a
// bundler does: the path itself, with an extension, or its index module).
function targetOf(dependency, aliases, wanted) {
  if (wanted.has(dependency.resolved)) return dependency.resolved;
  for (const { prefix, directory } of aliases) {
    if (dependency.module === prefix || dependency.module.startsWith(`${prefix}/`)) {
      const mapped = path.posix.join(directory, dependency.module.slice(prefix.length));
      const found = ResolvedExtensions.map((extension) => mapped + extension).find((candidate) => wanted.has(candidate));
      if (found) return found;
    }
  }
  return null;
}

// The npm package an import names (`@scope/name/deep` -> `@scope/name`), or null for a relative or absolute path.
const packageOf = (specifier) => (/^[./]/.test(specifier) ? null : specifier.split('/').slice(0, specifier.startsWith('@') ? 2 : 1).join('/'));

// An asset (`./logo.png?inline`, `./app.css`) is the bundler's, no module.
const isAsset = (specifier) => {
  const extension = path.extname(specifier.replace(/\?.*$/, ''));
  return extension !== '' && !/^\.(js|mjs|cjs|ts|mts|cts|jsx|tsx|svelte)$/.test(extension);
};

// An import no measured file answers and no package or node module explains: a missing alias row, or a broken path. The graph
// would silently lose that edge, so the report refuses it.
const isUnexplained = (dependency, packages) =>
  !dependency.coreModule && !isAsset(dependency.module) && !dependency.module.startsWith('node:') && !packages.has(packageOf(dependency.module));

function runDepcruise(cwd, files, depcruise) {
  try {
    return execFileSync(depcruise, [
      '--no-config', '--output-type', 'json', '--ts-pre-compilation-deps',
      '--do-not-follow', 'node_modules', '--exclude', 'node_modules', ...files,
    ], { cwd, maxBuffer: 256 * 1024 * 1024, stdio: ['ignore', 'pipe', 'pipe'] }).toString();
  } catch (error) {
    const why = String(error.stderr || '').trim().split('\n').filter((line) => line.trim()).slice(-4);
    throw new Error(`dependency-cruiser could not read the imports: ${why.join(' ')}`, { cause: error });
  }
}

const StyleBlock = /<style\b[^>]*>[\s\S]*?<\/style>/g;

// A copy of `files` under `scratch`, each .svelte file's style blocks blanked (line numbers kept): the svelte compiler fails on
// `lang="scss"`, and styles import no module.
function copyWithoutStyles(files, texts, scratch) {
  for (const file of files) {
    const text = texts.get(file);
    const copy = file.endsWith('.svelte') ? text.replace(StyleBlock, (block) => block.replace(/[^\n]/g, '')) : text;
    fs.mkdirSync(path.join(scratch, path.dirname(file)), { recursive: true });
    fs.writeFileSync(path.join(scratch, file), copy);
  }
}

// dependency-cruiser's JSON for the measured `files`, read where they are (`root`), or, given `texts`, from a scratch copy with
// the .svelte style blocks blanked.
function cruise(root, files, texts, depcruise) {
  if (!texts) return runDepcruise(root, files, depcruise);
  const scratch = fs.mkdtempSync(path.join(os.tmpdir(), 'js-quality-imports-'));
  try {
    copyWithoutStyles(files, texts, scratch);
    return runDepcruise(scratch, files, depcruise);
  } finally {
    fs.rmSync(scratch, { recursive: true, force: true });
  }
}

// dependency-cruiser's JSON: its modules, what recordDependency reads of each checked.
function decodeCruise(value) {
  return list(object(value, 'dependency-cruiser output').modules, 'dependency-cruiser modules').map((entry, n) => {
    const what = `dependency-cruiser modules[${n}]`;
    const module = object(entry, what);
    text(module.source, `${what}.source`);
    list(module.dependencies, `${what}.dependencies`).forEach((dependency, m) => text(object(dependency, `${what}.dependencies[${m}]`).module, `${what}.dependencies[${m}].module`));
    return module;
  });
}

// Every measured file's edges to the measured files it imports, and the imports nothing explains (`file: specifier`; only when
// `scoped.packages` names the npm packages the repository depends on). `scoped` ({ texts, aliases, packages }) is the scoped areas
// file's way: the .svelte files compile (styles blanked), a workspace import resolved only through node_modules is mapped by the
// `alias` rows, and an unexplained import is reported. Without it (`undefined`) the imports are read as dependency-cruiser resolves them.
function importEdges(root, files, depcruise, scoped) {
  const edges = new Map(files.map((file) => [file, new Set()]));
  const unexplained = [];
  if (files.length === 0) return { edges, unexplained };
  const output = cruise(root, files, scoped && scoped.texts, depcruise);
  const context = { edges, unexplained, aliases: aliasesOf(scoped), wanted: new Set(files), scoped };
  for (const module of decodeCruise(JSON.parse(output)).filter((entry) => context.wanted.has(entry.source))) {
    for (const dependency of module.dependencies) recordDependency(module.source, dependency, context);
  }
  return { edges, unexplained };
}

const aliasesOf = (scoped) => (scoped && scoped.aliases) || [];

// One import of `source`: an edge to the measured file it names, or (in a scoped run) an import nothing explains.
function recordDependency(source, dependency, { edges, unexplained, aliases, wanted, scoped }) {
  const target = targetOf(dependency, aliases, wanted);
  if (target && target !== source) edges.get(source).add(target);
  else if (!target && scoped && isUnexplained(dependency, scoped.packages)) unexplained.push(`${source}: ${dependency.module}`);
}

const namesIn = (text, kind) => {
  const names = [];
  for (const match of text.matchAll(new RegExp(String.raw`/\*\s*${kind}\s+([\s\S]*?)\*/`, 'g'))) {
    names.push(...match[1].split(/[\s,]+/).map((name) => name.split(':')[0]).filter(Boolean));
  }
  return names;
};

// name -> the first file of `providers` offering it (its `/* exported ... */` line, or a top-level `function` of that name).
function providersByName(providers, texts) {
  const offeredBy = new Map();
  for (const file of providers) {
    const text = texts.get(file);
    const offered = [...namesIn(text, 'exported'), ...[...text.matchAll(/^function\s+(\w+)/gm)].map((match) => match[1])];
    for (const name of offered) if (!offeredBy.has(name)) offeredBy.set(name, file);
  }
  return offeredBy;
}

// The files a file's `/* global ... */` names come from, and the names no file offers (the templates').
function globalUse(file, offeredBy, texts) {
  const used = new Set();
  const fromTemplates = new Set();
  for (const name of namesIn(texts.get(file), 'global')) {
    const provider = offeredBy.get(name);
    if (provider && provider !== file) used.add(provider);
    else if (!provider) fromTemplates.add(name);
  }
  return { used, fromTemplates };
}

// The globals graph of `files`, each name read resolved against what every file in `providers` offers.
function globalEdges(files, providers, texts) {
  const offeredBy = providersByName(providers, texts);
  const edges = new Map();
  const templateNames = new Map();
  for (const file of files) {
    const { used, fromTemplates } = globalUse(file, offeredBy, texts);
    edges.set(file, used);
    templateNames.set(file, fromTemplates.size);
  }
  return { edges, templateNames };
}

const exportsOnlyTypes = (text) => {
  const exports = text.match(/^\s*export\s+(?:declare\s+)?(\w+)/gm) || [];
  return exports.length > 0 && exports.every((line) => /export\s+(?:declare\s+)?(type|interface)\b/.test(line));
};

// The measured files of each directory.
function groupByDirectory(files) {
  const byDir = new Map();
  for (const file of files) byDir.set(path.dirname(file), [...(byDir.get(path.dirname(file)) || []), file]);
  return byDir;
}

// A directory's afferent (Ca) and efferent (Ce) module counts, over every edge as a [from, to] pair.
function reach(members, pairs) {
  const inside = new Set(members);
  const efferent = new Set(pairs.filter(([from, to]) => inside.has(from) && !inside.has(to)).map(([, to]) => to));
  const afferent = new Set(pairs.filter(([from, to]) => !inside.has(from) && inside.has(to)).map(([from]) => from));
  return { ca: afferent.size, ce: efferent.size };
}

function packageMetrics(dir, members, pairs, texts) {
  const { ca, ce } = reach(members, pairs);
  // A directory no other uses and that uses none (Ca + Ce = 0) has no instability: its distance is not measured.
  const instability = ca + ce === 0 ? null : ce / (ca + ce);
  const abstractness = members.filter((file) => /\.(ts|mts|cts)$/.test(file) && exportsOnlyTypes(texts.get(file))).length / members.length;
  const distance = instability === null ? null : Math.abs(abstractness + instability - 1);
  return { dir, modules: members.length, ca, ce, instability, abstractness, distance };
}

// Each directory's Ca, Ce, I, A and D (Martin's metrics, a module counted for a class), for the modules in `edges`.
function packages(edges, texts) {
  const pairs = [...edges].flatMap(([from, targets]) => [...targets].map((to) => [from, to]));
  return [...groupByDirectory(edges.keys())].map(([dir, members]) => packageMetrics(dir, members, pairs, texts));
}

function packageEdges(edges) {
  const result = new Map();
  for (const [from, targets] of edges) {
    for (const to of targets) {
      const [a, b] = [path.dirname(from), path.dirname(to)];
      if (a === b) continue;
      if (!result.has(a)) result.set(a, new Set());
      result.get(a).add(b);
    }
  }
  return result;
}

// The coupling of one area: its modules' fan-out, the module cycles, the directory cycles and the directories' metrics.
function measureCoupling(edges, texts, templateNames = new Map()) {
  const modules = [...edges.keys()].map((file) => ({ file, fanOut: edges.get(file).size, fromTemplates: templateNames.get(file) || 0 }));
  const directoryEdges = packageEdges(edges);
  const directories = new Set([...edges.keys()].map((file) => path.dirname(file)));
  return {
    modules,
    moduleCycles: cycles([...edges.keys()], edges),
    packageCycles: cycles([...directories], directoryEdges),
    packages: packages(edges, texts),
  };
}

module.exports = { cycles, importEdges, globalEdges, measureCoupling, decodeCruise };
