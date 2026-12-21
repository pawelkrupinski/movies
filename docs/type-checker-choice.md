# One Python type checker for movies and agentctl: strict pyright

The owner, 2026-11-29: "switch if it's better otherwise switch the other way" -- movies (strict pyright, `pyquality`)
and agentctl (`mypy --strict`, its `types` ratchet) use ONE checker, whichever the evidence favours.

**Verdict: strict pyright**, at the library's pin (`vendor/ratchets/node/pyright`; movies' own `scripts/py-quality/package.json`, pyright 1.1.414, was its origin) and rule set
(`pyrightconfig.json`: strict; the Unknown{Variable,Argument,Member,Lambda}Type cascade and reportMissingImports are
warnings, `pyright-rules-review.md`). agentctl switches. movies is unchanged.

## How it was measured (2026-11-29)

Both checkers over both repositories at origin/main (movies e5b0497bc4, agentctl e74e950b), outside either checkout:

- pyright 1.1.414 with movies' exact config. agentctl's `lib/agentctl` (671 modules, 62,958 lines) needs
  `pythonVersion` 3.15, its runtime: at 3.9, 665 errors are only "`X | None` needs 3.10".
- mypy 2.4.1, agentctl's hash-pinned venv (`quality/tools.lock`), `--strict`. agentctl ran as a package (`-p agentctl`).
  movies' 845 `.py` tools ran with `MYPYPATH` set to pyright's `extraPaths` and `--explicit-package-bases`, in two
  batches: mypy refuses a run holding two files with the same name (`ios/` and `android/scripts/store_screenshots_test.py`).
  The target is 3.10, because mypy 2.x cannot target Python 3.9, movies' floor (macOS `/usr/bin/python3`).
- Errors were sorted into annotation (an unannotated def and what follows from it: pyright
  reportMissingParameterType / reportUnknownParameterType / reportMissingTypeArgument; mypy no-untyped-def /
  no-untyped-call / var-annotated / type-arg / no-any-return), import resolution, hygiene (unused import/variable,
  private use) and SEMANTIC (everything else). The semantic errors were compared by (file, line).

| | agentctl: pyright | agentctl: mypy | movies: pyright | movies: mypy |
|---|---|---|---|---|
| errors | 6,884 | 3,587 | 4,313 | 7,771 |
| annotation | 6,535 | 3,473 | 3,745 | 7,027 |
| import resolution | 0 | 0 | 0 (warnings) | 307 |
| hygiene | 140 | -- | 35 | -- |
| semantic, lines | 162 | 110 | 283 | 404 |
| semantic, lines only this checker flags | 88 | 55 | 82 | 252 |

The annotation counts track each other: pyright counts an unannotated parameter twice (Missing + Unknown parameter
type), mypy counts every call into an untyped function. Neither count is more correct than the other. The two checkers
differ in the semantic lines that only one of them flags.

## 80 one-checker-only semantic errors, classified

20 drawn at random (seed 7) in each direction in each repository. Each was read in its code and put in one class:
real bug (it fails at runtime), real type gap (the code works, but its types are wrong or missing), false positive
(the checker is wrong), or noise (style, or an artefact of how the checker resolves imports).

| | real bug | real type gap | false positive | noise |
|---|---|---|---|---|
| pyright-only, agentctl | 0 | 7 | 13 | 0 |
| pyright-only, movies | 0 | 8 | 12 | 0 |
| **pyright-only, total** | **0** | **15 (38%)** | **25** | **0** |
| mypy-only, agentctl | 0 | 0 | 7 | 13 |
| mypy-only, movies | 0 | 1 | 9 | 10 |
| **mypy-only, total** | **0** | **1 (3%)** | **16** | **23** |

- pyright's gaps are mostly a None nobody declared. `Slot.t0 = None` in `__init__` later gets a float
  (`checkslot.py:54`); `red_tier(t=None)` is passed on to a `float` parameter (`red.py:140`); `repo or server_repo()`
  may still be None where `-> str` is declared (`cloneheal.py:51`); a declared `dict[str, str|int|bool]` takes a float
  (`statsrecords.py:329`); a `Set` is passed where `Sequence` is declared (`identity_what_if.py:76`); an
  `Optional[...]` result is subscripted in tests. Its false positives are mostly heterogeneous dict literals inferred
  as one union of their value types (test fixtures) and loops that always run (`possibly unbound`, an implicit None
  return after a `for` that always returns).
- mypy's only gap was a `List[Tuple[str, ...]]` built with a path that may be None (`identity_what_if_attribution.py:109`).
  Its noise:
  - "does not explicitly export" (18 of 40). In agentctl these are re-imports of a standard library module through a
    sibling module (`from agentctl.timefmt import argparse`). That is a real smell but not a type error. It is worth a
    design-lint rule of its own, and it is no reason to choose mypy.
  - `Class cannot subclass X (has type Any)` (5). This and its 290 import-not-found errors come from mypy not resolving
    a script's import of its own directory, which `python3 script.py` and pyright both resolve.

  Its false positives: no narrowing through `bool(x) and x.get(...)` (3), `func-returns-value` on deliberate
  `f() or ...` and side-effect comprehensions (5), class attributes set in `setUpClass`, a `Callable` alias imported
  from a module, a `**{...}` into a dataclass `replace`, and a heterogeneous dict joined to `object`.
- No real bug either way in the sample. The one bug a checker found in this code so far was pyright's
  (`pyright-rules-review.md`: `process_group=` is 3.11+ and failed on movies' 3.9 floor). mypy 2.x could not have
  found it, because it cannot target 3.9.

## Speed, footprint, editors, the ratchet

| | pyright 1.1.414 | mypy 2.4.1 |
|---|---|---|
| agentctl `lib/agentctl` | 4.5-9.3 s every run (no cache in the CLI) | 2.4 s cold, 0.15-0.5 s warm (`--cache-dir`) |
| movies tools | 14.9 s | 7.6 s cold, 0.6 s warm |
| install | node + `npm ci` of a lock, 34 MB | hash-pinned pip venv: mypy + 5 dependencies |
| Python targets | 3.9 to 3.15 | 3.10 and up only |
| project layout | resolves a script's own directory; duplicate file names are fine | needs `MYPYPATH`, package bases, and no duplicate module names in one run |
| editors | the Pylance / VS Code engine; a language server for IntelliJ and Neovim | dmypy and plugins |
| ratchet fit | per-file error count, JSON output, exact npm pin | per-line text output, exact pip pin |

mypy is 2-3x faster, and much faster warm. It is the only point in mypy's favour, and the decision rule ranks speed
after false positives and real catches. Both checkers are pinned exactly, so both give per-file counts that stay
stable between releases. agentctl gains a node dependency, already needed on the laptop by movies' `pyquality` and
`jsquality`.

## What changed

- agentctl (its repository, `quality/`): the `types` ratchet measures `pyright-errors` per module with
  `quality/pyright/` (movies' package.json and lock, byte for byte) and `pyrightconfig.json` (movies' rules,
  `pythonVersion` 3.15). mypy and its five dependencies are gone from `quality/tools.lock`. The baseline was re-frozen
  under the new measure, with a `Typing:` trailer: 3,548 mypy errors over 486 modules became 6,884 pyright errors over
  365 modules. That is the same code under a different ruler, not new errors.
- movies: this record only.
