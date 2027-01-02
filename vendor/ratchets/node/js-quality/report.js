// THE JS/TS QUALITY REPORT: the JVM quality and coupling measures taken over a checkout's JavaScript and TypeScript, per
// AREA. Every area is reported; the gate (python3 -m ratchets.js_quality) hands in the production ones. Run it through
// that gate, which installs the pinned tools first and hands in the limits.
//
//   node report.js --root DIR --limits FILE [--areas FILE | --area NAME[:KIND]=PATH[,PATH...] ...] [--production-only] --out DIR
//
// --limits is a JSON file: cognitive, cyclomatic, innerDefs, lines, fileLines, fanOut, distance, distanceMinModules (the design
// rules' limits). An areas file is `name<TAB>kind<TAB>path path ...`, `#` comments, in one of two dialects:
//   - kind `globals` (classic browser scripts) or `imports` (ES modules, CommonJS, TypeScript): each area is its own coupling
//     graph and every area is held;
//   - SCOPED: kind `production` (held) or `report` (measured, never held), one coupling graph over every file, .svelte files
//     measured (their `<script>` blocks and markup handlers; svelte-eslint-parser, the pinned `svelte` for the imports), a path
//     `!glob` leaving out what it matches (fnmatch: `*` crosses `/`), `alias<TAB>import prefix<TAB>path` rows for an import
//     only a bundler resolves, `fanout` and `distance` rows in over-limit.tsv, coverage.tsv, and a refusal (exit 2) of an area
//     path holding no source file, a file not scanned or an import nothing explains.
// --production-only leaves the `report` areas out (as the gate runs it: only the held rows are judged).
//
// Writes report.md (the markdown), functions.tsv (every function's measures), findings.tsv (each source rule's finding), coupling.tsv (every module's fan-out,
// every directory's metrics) and over-limit.tsv (`kind<TAB>key<TAB>value`: the limits, then one row for each item over a limit -- the
// rows js_quality.py holds to its baseline) into --out.
'use strict';

const fs = require('node:fs');
const path = require('node:path');
const { execFileSync } = require('node:child_process');
const { measureFunctions } = require('./functions');
const { findClones, MinTokens } = require('./clones');
const { importEdges, globalEdges, measureCoupling } = require('./coupling');
const { measureFacts } = require('./facts');
const { sourceFindings, SourceKinds } = require('./source_rules');
const { object, text } = require('./decode');

// The limits are the design rules': the gate writes them into the file --limits names.
const LimitNames = ['cognitive', 'cyclomatic', 'innerDefs', 'lines', 'fileLines', 'fanOut', 'distance', 'distanceMinModules'];
function decodeLimits(value, file) {
  const limits = object(value, file);
  for (const name of LimitNames) if (typeof limits[name] !== 'number') throw new Error(`${file}: no limit ${name}`);
  if (typeof limits.parameters !== 'number') throw new Error(`${file}: no limit parameters`);
  return limits;
}
const readLimits = (file) => decodeLimits(JSON.parse(fs.readFileSync(file, 'utf8')), file);
let Limits = null;
const Extensions = /\.(js|mjs|cjs|ts|mts|cts|jsx|tsx)$/;
const ScopedExtensions = /\.(js|mjs|cjs|ts|mts|cts|jsx|tsx|svelte)$/;
const ScopedKinds = ['production', 'report'];
const Excluded = /(^|\/)(node_modules|dist|build|coverage)\/|\.min\.js$|\.d\.ts$/;
// the pinned tools, installed outside the checkout by js_quality.py (JS_QUALITY_NODE_MODULES)
const bin = (name) => path.join(process.env.JS_QUALITY_NODE_MODULES || path.join(__dirname, 'node_modules'), '.bin', name);

// flag -> how it reads its value into the options (every flag but --production-only takes the next argument)
const ValueFlags = new Map([
  ['--root', (options, value) => { options.root = fs.realpathSync(path.resolve(value)); }],
  ['--out', (options, value) => { options.out = path.resolve(value); }],
  ['--limits', (options, value) => { options.limits = value; }],
  ['--areas', (options, value) => { options.areasFile = value; }],
  ['--area', (options, value) => { options.areas.push(parseArea(value)); }],
]);

function parseArgs(argv) {
  const options = { areas: [], productionOnly: false };
  for (let i = 0; i < argv.length; i += 1) {
    if (argv[i] === '--production-only') {
      options.productionOnly = true;
      continue;
    }
    const read = ValueFlags.get(argv[i]);
    if (!read) throw new Error(`unknown argument ${argv[i]}`);
    read(options, argv[i + 1]);
    i += 1;
  }
  if (!options.root || !options.out || !options.limits) throw new Error('--root, --out and --limits are required');
  return options;
}

// `name[:KIND]=path,path`: an area, its files those under the paths, read as globals (classic scripts) or imports, or, in the
// scoped dialect, held (`production`) or reported (`report`).
function parseArea(spec) {
  const match = /^([\w.-]+)(?::(globals|imports|production|report))?=(.+)$/.exec(spec);
  if (!match) throw new Error(`--area ${spec}: expected NAME[:KIND]=PATH[,PATH...]`);
  return { name: match[1], kind: match[2] || 'imports', paths: match[3].split(',') };
}

// The areas file: `name<TAB>kind<TAB>path path ...` and `alias<TAB>module-prefix<TAB>directory` rows, `#` comments. The scoped
// dialect is the one whose kinds are production and report; an areas file is one dialect, never both.
function readAreasFile(file) {
  const rows = fs.readFileSync(file, 'utf8').split('\n')
    .filter((line) => line.trim() && !line.startsWith('#'))
    .map((line) => line.split('\t').map((cell) => cell.trim()));
  for (const row of rows) if (row.length !== 3) throw new Error(`${file}: not three tab-separated cells: ${row.join(' | ')}`);
  const areas = rows.filter(([name]) => name !== 'alias').map(([name, kind, paths]) => ({ name, kind, paths: paths.split(/\s+/) }));
  const aliases = rows.filter(([name]) => name === 'alias').map(([, prefix, directory]) => ({ prefix, directory }));
  return checkedDialect(file, { areas, aliases });
}

const isScoped = (areas) => areas.some((area) => ScopedKinds.includes(area.kind));

function checkedDialect(source, { areas, aliases }) {
  const scoped = isScoped(areas);
  for (const area of areas) {
    if (scoped && !ScopedKinds.includes(area.kind)) throw new Error(`${source}: area ${area.name}: kind must be production or report in a scoped areas file, not ${area.kind}`);
    if (!scoped && !['globals', 'imports'].includes(area.kind)) throw new Error(`${source}: area ${area.name}: kind must be globals or imports, not ${area.kind}`);
  }
  if (aliases.length && !scoped) throw new Error(`${source}: alias rows belong to a scoped areas file (kinds production and report)`);
  return { areas, aliases, scoped };
}

function walk(root, relative) {
  const full = path.join(root, relative);
  if (!fs.existsSync(full)) return [];
  if (!fs.statSync(full).isDirectory()) return [relative];
  return fs.readdirSync(full).flatMap((entry) => walk(root, path.join(relative, entry)));
}

// A `!glob`'s matcher, as Python's fnmatch reads it (js_quality.py): `*` any run of characters, `/` included (so `*.test.*` is
// every test file at any depth), `?` one character.
const globMatcher = (glob) => new RegExp(`^${glob.split('').map((c) => (c === '*' ? '.*' : c === '?' ? '.' : c.replace(/[.+^${}()|[\]\\]/g, '\\$&'))).join('')}$`);

// The source files under `paths`: what git tracks there, or every file when `root` is no git checkout, less those a `!glob`
// path matches. A checkout git cannot read is no such case: it throws, or untracked files would be measured as the tree.
function sourcesUnder(root, paths, extensions) {
  const includes = paths.filter((entry) => !entry.startsWith('!'));
  const excludes = paths.filter((entry) => entry.startsWith('!')).map((entry) => globMatcher(entry.slice(1)));
  let files;
  try {
    files = execFileSync('git', ['-C', root, 'ls-files', '--', ...includes], { stdio: ['ignore', 'pipe', 'pipe'], env: { ...process.env, LC_ALL: 'C' } })
      .toString().split('\n').filter(Boolean);
  } catch (error) {
    if (!/not a git repository/.test(String(error.stderr))) throw error;
    files = includes.flatMap((relative) => walk(root, relative));
  }
  return files.filter((file) => extensions.test(file) && !Excluded.test(file) && !excludes.some((exclude) => exclude.test(file))).sort();
}

// Distance is held only for a directory of 8+ modules (as for a Scala package of 8+ types) that is coupled at all.
const isDistanceMeasured = (row) => row.modules >= Limits.distanceMinModules && row.distance !== null;

const lineCount = (text) => text.split('\n').length - (text.endsWith('\n') ? 1 : 0);

const typeOf = (file) => path.extname(file).slice(1);

// Per area and file type: the files present, scanned by ESLint, and not parsed; and the area paths holding no source file (a
// wrong path, not a clean one).
function coverageOf(areas, areaOf, scanned, unparsed) {
  const notParsed = new Set(unparsed.map((u) => u.file));
  const rows = new Map();
  for (const [file, area] of areaOf) {
    const key = `${area}\t${typeOf(file)}`;
    const row = rows.get(key) || { area, type: typeOf(file), present: 0, scanned: 0, unparsed: 0 };
    row.present += 1;
    if (scanned.has(file)) row.scanned += 1;
    if (notParsed.has(file)) row.unparsed += 1;
    rows.set(key, row);
  }
  const empty = areas.flatMap((area) => area.paths
    .filter((entry) => !entry.startsWith('!'))
    .filter((entry) => ![...areaOf.keys()].some((file) => file === entry || file.startsWith(`${entry}/`)))
    .map((entry) => ({ area: area.name, path: entry })));
  return { rows: [...rows.values()].sort((a, b) => a.area.localeCompare(b.area) || a.type.localeCompare(b.type)), empty };
}

// The package names a package.json states: its own, when it has one, and its dependencies' of every kind.
function decodeManifest(value, file) {
  const manifest = object(value, file);
  const own = manifest.name ? [text(manifest.name, `${file}: name`)] : [];
  const fields = ['dependencies', 'devDependencies', 'peerDependencies', 'optionalDependencies'];
  return [...own, ...fields.flatMap((field) => Object.keys(object(manifest[field] || {}, `${file}: ${field}`)))];
}

// Every npm package a tracked package.json names (its own name, its dependencies of every kind): an import of one is a
// package's, not a measured module's.
function dependedPackages(root) {
  const manifests = execFileSync('git', ['-C', root, 'ls-files', '--', 'package.json', '*/package.json']).toString().split('\n').filter(Boolean);
  const names = new Set();
  for (const manifest of manifests) {
    for (const name of decodeManifest(JSON.parse(fs.readFileSync(path.join(root, manifest), 'utf8')), manifest)) names.add(name);
  }
  return names;
}

const trackedCount = (root, entry) => execFileSync('git', ['-C', root, 'ls-files', '--', entry]).toString().split('\n').filter(Boolean).length;

function overLimit(area, functions, files, clones, coupling) {
  const fns = functions.filter((row) => row.area === area);
  const packages = coupling.packages.filter(isDistanceMeasured);
  return {
    files: files.length,
    lines: files.reduce((sum, file) => sum + file.lines, 0),
    functions: fns.length,
    cognitive: fns.filter((row) => row.cognitive > Limits.cognitive).length,
    cyclomatic: fns.filter((row) => row.cyclomatic > Limits.cyclomatic).length,
    innerDefs: fns.filter((row) => row.innerDefs > Limits.innerDefs).length,
    parameters: fns.filter((row) => row.parameters > Limits.parameters).length,
    lines50: fns.filter((row) => row.lines > Limits.lines).length,
    fileLines: files.filter((file) => file.lines > Limits.fileLines).length,
    clones: clones.filter((group) => group.areas.includes(area)).length,
    fanOut: coupling.modules.filter((row) => row.fanOut > Limits.fanOut).length,
    moduleCycles: coupling.moduleCycles.length,
    packageCycles: coupling.packageCycles.length,
    distance: `${packages.filter((row) => row.distance > Limits.distance).length}/${packages.length}`,
  };
}

const fixed = (value) => (value === null ? 'n/a' : value.toFixed(2));

const table = (header, rows) => [`| ${header.join(' | ')} |`, `|${header.map(() => '---').join('|')}|`, ...rows.map((row) => `| ${row.join(' | ')} |`)];

function worst(title, rows, limit, cells) {
  const over = rows.filter((row) => row.value > limit).length;
  const top = [...rows].sort((a, b) => b.value - a.value).slice(0, 10);
  if (top.length === 0) return [`### ${title}`, '', 'none', ''];
  return [`### ${title} (${over} over ${limit})`, '', ...table(cells.header, top.map(cells.row)), ''];
}

function markdown(areas, functions, files, clones, couplings, coverage) {
  const header = ['area', 'files', 'lines', 'functions', `cognitive > ${Limits.cognitive}`, `cyclomatic > ${Limits.cyclomatic}`,
    `inner defs > ${Limits.innerDefs}`, `function > ${Limits.lines} lines`, `parameters > ${Limits.parameters}`, `file > ${Limits.fileLines} lines`,
    `clone groups (${MinTokens}+ tokens)`, `fan-out > ${Limits.fanOut}`, 'module cycles', 'directory cycles',
    `D > ${Limits.distance} (dirs of ${Limits.distanceMinModules}+)`];
  const summaryRows = areas.map((area) => {
    const s = overLimit(area.name, functions, files.filter((file) => file.area === area.name), clones, couplings.find((c) => c.area === area.name).coupling);
    return [`${area.name} (${area.kind})`, s.files, s.lines, s.functions, s.cognitive, s.cyclomatic, s.innerDefs, s.lines50, s.parameters,
      s.fileLines, s.clones, s.fanOut, s.moduleCycles, s.packageCycles, s.distance];
  });
  const fn = (field) => ({
    header: ['function', 'area', field],
    row: (row) => [`\`${row.file}:${row.line}\` ${row.name}`, row.area, row.value],
  });
  const byField = (field) => functions.map((row) => ({ ...row, value: row[field] }));
  const modules = couplings.flatMap(({ area, coupling }) => coupling.modules.map((row) => ({ ...row, area, value: row.fanOut })));
  const dirs = couplings.flatMap(({ area, coupling }) => coupling.packages
    .filter(isDistanceMeasured).map((row) => ({ ...row, area, value: row.distance })));
  const cycleLines = couplings.flatMap(({ area, coupling }) => [
    ...coupling.moduleCycles.map((members) => `- ${area}, modules: ${members.map((m) => `\`${m}\``).join(' ↔ ')}`),
    ...coupling.packageCycles.map((members) => `- ${area}, directories: ${members.map((m) => `\`${m}\``).join(' ↔ ')}`),
  ]);
  return [
    '# JS/TS quality report', '',
    ...table(header, summaryRows), '',
    'Each function is measured by itself (a callback is a function of its own; Scala folds lambdas into their method).',
    'Fan-out counts every local module used (no data/collaborator split); a directory stands for a package.', '',
    ...(coverage ? ['## Coverage', '', ...table(['area', 'type', 'present', 'scanned', 'not parsed'],
      coverage.rows.map((row) => [row.area, row.type, row.present, row.scanned, row.unparsed])), ''] : []),
    '## Worst 10', '',
    ...worst('Cognitive complexity', byField('cognitive'), Limits.cognitive, fn('cognitive')),
    ...worst('Cyclomatic complexity', byField('cyclomatic'), Limits.cyclomatic, fn('cyclomatic')),
    ...worst('Inner defs', byField('innerDefs'), Limits.innerDefs, fn('inner defs')),
    ...worst('Function length', byField('lines'), Limits.lines, fn('lines')),
    ...worst('Parameters', byField('parameters'), Limits.parameters, fn('parameters')),
    ...worst('File length', files.map((file) => ({ ...file, value: file.lines })), Limits.fileLines,
      { header: ['file', 'area', 'lines'], row: (row) => [`\`${row.file}\``, row.area, row.value] }),
    ...worst('Clone groups', clones.map((group) => ({ ...group, value: group.tokens })), MinTokens - 1,
      { header: ['tokens', 'lines', 'copies'], row: (row) => [row.tokens, row.lines, row.copies.map((c) => `\`${c.file}:${c.start}-${c.end}\``).join(' ')] }),
    ...worst('Fan-out', modules, Limits.fanOut,
      { header: ['module', 'area', 'fan-out', 'template globals'], row: (row) => [`\`${row.file}\``, row.area, row.value, row.fromTemplates] }),
    ...worst(`Distance (directories of ${Limits.distanceMinModules}+ modules)`, dirs, Limits.distance,
      { header: ['directory', 'area', 'modules', 'Ca', 'Ce', 'I', 'A', 'D'],
        row: (row) => [`\`${row.dir}\``, row.area, row.modules, row.ca, row.ce, row.instability.toFixed(2), row.abstractness.toFixed(2), row.distance.toFixed(2)] }),
    '### Cycles', '', ...(cycleLines.length ? cycleLines : ['none']), '',
  ].join('\n');
}

// The ratchet's limits (js_quality.py reads them from the rows, as the JVM ratchets do).
// The scoped dialect holds fan-out and distance here too (the design gate's rules hold them for the other).
const limitRows = (scoped) => [['cognitive', Limits.cognitive], ['cyclomatic', Limits.cyclomatic], ['inner-defs', Limits.innerDefs],
  ['parameters', Limits.parameters], ...SourceKinds.map((kind) => [kind, 0]), ['method-lines', Limits.lines], ['file-lines', Limits.fileLines], ['copies', 0], ['clone-tokens', MinTokens],
  ...(scoped ? [['fanout', Limits.fanOut], ['distance', Limits.distance]] : []), ['cycle', 0]];

// A function's ratchet key: `<file>:<name>`, no line (an edit above it must not re-key it), `#2`, `#3`... for the later
// functions of one file sharing a name (two `anonymous` callbacks), in line order.
function functionKeys(functions) {
  const seen = new Map();
  const keys = new Map();
  for (const row of [...functions].sort((a, b) => a.file.localeCompare(b.file) || a.line - b.line)) {
    const base = `${row.file}:${row.name}`;
    const n = (seen.get(base) || 0) + 1;
    seen.set(base, n);
    keys.set(row, n === 1 ? base : `${base}#${n}`);
  }
  return keys;
}

// [kind, key, value] when `value` is past `limit`, else no row.
const exceeding = (kind, key, value, limit) => (value > limit ? [[kind, key, value]] : []);

// each function measure held: [row kind, the function row's field, the limit's name]
const FunctionMeasures = [['cognitive', 'cognitive'], ['cyclomatic', 'cyclomatic'], ['inner-defs', 'innerDefs'],
  ['parameters', 'parameters'], ['method-lines', 'lines']];

function functionRows(functions) {
  const keys = functionKeys(functions);
  return functions.flatMap((row) => FunctionMeasures.flatMap(([kind, field]) => exceeding(kind, keys.get(row), row[field], Limits[field])));
}

// a clone group's files joined (sorted, each once), the value the copies of every group spanning exactly them
function copyRows(clones) {
  const copies = new Map();
  for (const group of clones) {
    const key = [...new Set(group.copies.map((c) => c.file))].sort().join('|');
    copies.set(key, (copies.get(key) || 0) + group.copies.length);
  }
  return [...copies].map(([key, value]) => ['copies', key, value]);
}

// fan-out and distance are the design gate's (design_check.py, from modules.json): their rows live in the design
// baseline, their limits here -- unless the areas file is scoped, whose rows they are
const scopedCouplingRows = (coupling) => [
  ...coupling.modules.flatMap((row) => exceeding('fanout', row.file, row.fanOut, Limits.fanOut)),
  ...coupling.packages.filter(isDistanceMeasured).flatMap((row) => exceeding('distance', row.dir, Number(row.distance.toFixed(2)), Limits.distance)),
];

const cycleRows = (coupling) => [...coupling.moduleCycles, ...coupling.packageCycles].map((members) => ['cycle', members.join('|'), members.length]);

const couplingRows = ({ coupling }, scoped) => [...(scoped ? scopedCouplingRows(coupling) : []), ...cycleRows(coupling)];

// The rows a ratchet freezes, `kind<TAB>key<TAB>value`: the limits, then every item over one. A key naming several files
// joins them with `|`: a clone group's files, a cycle's members.
// each source rule's count under each key holding any: the file, or what the rule keys below it
function findingRows(findings) {
  const counts = new Map();
  for (const { kind, file, key = file } of findings) counts.set(`${kind}\t${key}`, (counts.get(`${kind}\t${key}`) || 0) + 1);
  return [...counts].sort(([a], [b]) => a.localeCompare(b)).map(([row, count]) => [row, count]);
}

function overLimitRows({ functions, files, clones, couplings, findings }, scoped) {
  const rows = [
    ...limitRows(scoped).map(([kind, value]) => ['limit', kind, value]),
    ...functionRows(functions),
    ...findingRows(findings),
    ...files.flatMap((file) => exceeding('file-lines', file.file, file.lines, Limits.fileLines)),
    ...copyRows(clones),
    ...couplings.flatMap((coupling) => couplingRows(coupling, scoped)),
  ];
  return rows.map((row) => row.join('\t')).join('\n') + '\n';
}

function couplingOf(area, root, areaFiles, texts, globalsProviders) {
  if (area.kind === 'globals') {
    const { edges, templateNames } = globalEdges(areaFiles, globalsProviders, texts);
    return { ...measureCoupling(edges, texts, templateNames), edges };
  }
  const { edges } = importEdges(root, areaFiles, bin('depcruise'));
  return { ...measureCoupling(edges, texts), edges };
}

// The scoped dialect's coupling attributed to each area. Production modules are measured over the production files alone, so
// the report and the gate (which loads only those) read the same production rows; report-only modules (tests) over every file,
// so a test's imports of the code it tests count. Directories' distance is measured for production directories only.
function scopedCouplings(areas, areaOf, edges, texts) {
  const production = new Set([...areaOf].filter(([, area]) => areaKind(areas, area) === 'production').map(([file]) => file));
  const productionEdges = new Map([...production].map((file) => [file, new Set([...edges.get(file)].filter((to) => production.has(to)))]));
  const whole = measureCoupling(edges, texts);
  const productionCoupling = measureCoupling(productionEdges, texts);
  const reportCycles = (cycleList) => cycleList.filter((members) => members.some((member) => !production.has(member)));
  // A directory belongs to the area of its first production module (a directory split across areas is rare).
  const directoryArea = new Map();
  for (const file of [...production].sort()) if (!directoryArea.has(path.dirname(file))) directoryArea.set(path.dirname(file), areaOf.get(file));
  return areas.map((area) => {
    const inArea = (file) => areaOf.get(file) === area.name;
    const productionArea = area.kind === 'production';
    const dirInArea = (dir) => directoryArea.get(dir) === area.name;
    const shared = {
      edges: new Map([...edges].filter(([file]) => inArea(file))),
      modules: (productionArea ? productionCoupling : whole).modules.filter((row) => inArea(row.file)),
    };
    if (productionArea) {
      return { area: area.name, coupling: {
        ...shared,
        moduleCycles: productionCoupling.moduleCycles.filter((members) => inArea(members[0])),
        packageCycles: productionCoupling.packageCycles.filter((members) => dirInArea(members[0])),
        packages: productionCoupling.packages.filter((row) => dirInArea(row.dir)),
      } };
    }
    return { area: area.name, coupling: {
      ...shared,
      moduleCycles: reportCycles(whole.moduleCycles).filter((members) => members.some(inArea)),
      packageCycles: [],
      packages: [],
    } };
  });
}

const areaKind = (areas, name) => areas.find((area) => area.name === name).kind;

// modules.json: every file's facts (facts.js), its area, and the modules it uses -- what the design gate (design_js.py's
// `design-modules js` command) reads to classify collaborators and hold the design rules.
function modulesJson(areaOf, facts, couplings) {
  const edges = new Map(couplings.flatMap(({ coupling }) => [...coupling.edges].map(([file, targets]) => [file, [...targets].sort()])));
  return JSON.stringify(facts.map((f) => ({ ...f, area: areaOf.get(f.path), imports: edges.get(f.path) || [] })), null, 1);
}

// The areas to measure and the dialect they are in: the scoped areas file's, or the legacy areas (each its own graph).
function areasOf(options) {
  if (options.areasFile) return readAreasFile(options.areasFile);
  return checkedDialect('--area', { areas: options.areas, aliases: [] });
}

// The areas to measure, their aliases and the dialect (--production-only drops the report-only areas).
function selectedAreas(options) {
  if (!options.areas.length && !options.areasFile) throw new Error('--areas or --area is required');
  const { areas: allAreas, aliases, scoped } = areasOf(options);
  return { areas: allAreas.filter((area) => !options.productionOnly || area.kind !== 'report'), aliases, scoped };
}

// Every measured file: its area (the first area whose paths hold it), its text and its line count.
function readSources(root, areas, scoped) {
  const areaOf = new Map();
  for (const area of areas) {
    for (const file of sourcesUnder(root, area.paths, scoped ? ScopedExtensions : Extensions)) if (!areaOf.has(file)) areaOf.set(file, area.name);
  }
  const all = [...areaOf.keys()];
  const texts = new Map(all.map((file) => [file, fs.readFileSync(path.join(root, file), 'utf8')]));
  const files = all.map((file) => ({ file, area: areaOf.get(file), lines: lineCount(texts.get(file)) }));
  return { areaOf, all, texts, files };
}

// Each area's coupling, and the imports nothing explains (the scoped dialect reads every area's imports as one graph).
function measureCouplings(options, { areas, aliases, scoped }, { areaOf, all, texts }) {
  if (scoped) {
    const found = importEdges(options.root, all, bin('depcruise'), { texts, aliases, packages: dependedPackages(options.root) });
    return { couplings: scopedCouplings(areas, areaOf, found.edges, texts), unexplained: found.unexplained };
  }
  const globalsProviders = all.filter((file) => areas.find((area) => area.name === areaOf.get(file)).kind === 'globals');
  const couplings = areas.map((area) => ({
    area: area.name,
    coupling: couplingOf(area, options.root, all.filter((file) => areaOf.get(file) === area.name), texts, globalsProviders),
  }));
  return { couplings, unexplained: [] };
}

const functionsTsv = (functions) => ['file\tline\tname\tarea\tcognitive\tcyclomatic\tinner-defs\tlines\tparameters',
  ...functions.map((r) => [r.file, r.line, r.name, r.area, r.cognitive, r.cyclomatic, r.innerDefs, r.lines, r.parameters].join('\t'))]
  .join('\n') + '\n';

const findingsTsv = (findings) => ['file\tline\tkind\twhat', ...findings.map((f) => [f.file, f.line, f.kind, f.what].join('\t'))].join('\n') + '\n';

const couplingTsv = (couplings) => ['kind\tarea\tkey\tvalues',
  ...couplings.flatMap(({ area, coupling }) => [
    ...coupling.modules.map((m) => `module\t${area}\t${m.file}\tfan-out=${m.fanOut} template-globals=${m.fromTemplates}`),
    ...coupling.packages.map((p) => `directory\t${area}\t${p.dir}\tmodules=${p.modules} ca=${p.ca} ce=${p.ce} I=${fixed(p.instability)} A=${fixed(p.abstractness)} D=${fixed(p.distance)}`),
  ])].join('\n') + '\n';

const coverageTsv = (coverage) => ['area\ttype\tpresent\tscanned\tunparsed',
  ...coverage.rows.map((r) => [r.area, r.type, r.present, r.scanned, r.unparsed].join('\t'))].join('\n') + '\n';

async function main() {
  const options = parseArgs(process.argv.slice(2));
  Limits = readLimits(options.limits);
  const selected = selectedAreas(options);
  const { areas, scoped } = selected;
  const sources = readSources(options.root, areas, scoped);
  const { areaOf, all, texts, files } = sources;

  const { functions, scanned, unparsed } = await measureFunctions(options.root, all, texts);
  functions.forEach((row) => { row.area = areaOf.get(row.file); });
  const clones = findClones(options.root, all, texts, bin('jscpd'))
    .map((group) => ({ ...group, areas: [...new Set(group.copies.map((copy) => areaOf.get(copy.file)))] }));
  const { couplings, unexplained } = measureCouplings(options, selected, sources);
  const coverage = scoped ? coverageOf(areas, areaOf, scanned, unparsed) : null;

  fs.mkdirSync(options.out, { recursive: true });
  let report = markdown(areas, functions, files, clones, couplings, coverage);
  if (unparsed.length) report += `\n### Not parsed\n\n${unparsed.map((u) => `- \`${u.file}\`: ${u.why}`).join('\n')}\n`;
  fs.writeFileSync(path.join(options.out, 'report.md'), report);
  // the scoped dialect holds the production areas' rows only; the legacy areas are all held
  const held = (file) => !scoped || areaKind(areas, areaOf.get(file)) === 'production';
  const measuredSources = sourceFindings(all.filter(held), texts);
  fs.writeFileSync(path.join(options.out, 'over-limit.tsv'), overLimitRows({
    functions: functions.filter((row) => held(row.file)), files: files.filter((row) => held(row.file)),
    clones: clones.filter((group) => group.copies.some((copy) => held(copy.file))),
    couplings: couplings.filter(({ area }) => !scoped || areaKind(areas, area) === 'production'), findings: measuredSources.findings,
  }, scoped));
  fs.writeFileSync(path.join(options.out, 'findings.tsv'), findingsTsv(measuredSources.findings));
  const { facts, unparsed: unread } = measureFacts(all, texts);
  unread.push(...measuredSources.unparsed);
  fs.writeFileSync(path.join(options.out, 'modules.json'), modulesJson(areaOf, facts, couplings));
  for (const u of unread) process.stderr.write(`js-quality-report: ${u.file}: not read (${u.why})\n`);
  fs.writeFileSync(path.join(options.out, 'functions.tsv'), functionsTsv(functions));
  fs.writeFileSync(path.join(options.out, 'coupling.tsv'), couplingTsv(couplings));
  if (coverage) fs.writeFileSync(path.join(options.out, 'coverage.tsv'), coverageTsv(coverage));
  process.stdout.write(report);
  // a file a measure could not read is a file it did not measure: the run refuses, never passes it by
  if (unparsed.length || unread.length || (coverage && refusals(options.root, coverage, unexplained))) process.exitCode = 2;
}

// Whether the scoped run measured less than it was given (said on stderr): an area path with no source file, a file ESLint
// skipped, an import nothing explains. A measure that silently skipped files would read as clean.
function refusals(root, coverage, unexplained) {
  const gaps = coverage.rows.filter((row) => row.scanned < row.present);
  for (const { area, path: entry } of coverage.empty) {
    process.stderr.write(`js-quality-report: area ${area}: no source file under ${entry} (a wrong path? git lists ${trackedCount(root, entry)} files there)\n`);
  }
  for (const row of gaps) process.stderr.write(`js-quality-report: area ${row.area}: ${row.scanned} of ${row.present} .${row.type} files scanned\n`);
  for (const line of unexplained) process.stderr.write(`js-quality-report: an import no file, package or alias row explains: ${line}\n`);
  return coverage.empty.length > 0 || gaps.length > 0 || unexplained.length > 0;
}

main().catch((error) => {
  process.stderr.write(`js-quality-report: ${error.stack || error}\n`);
  process.exit(2);
});
