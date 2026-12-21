# Ratchet and exception unification

The owner asked, on 2026-12-02, to "see if you can unify all ratchets and exceptions logic". This document has four
parts: the inventory of every ratchet and every exception table, the duplication found, the target design (ONE ratchet
core and ONE exception model), and the migration plan. Stages 1-5 have landed (the table below): the exception model in
`scripts/design-rules/exemptions.py` (`Table`, `refusals`), every table on it, the ratchets on one engine, and one registry each for the tables
and the ratchets.

## 1. Inventory

### Ratchets (baseline files: rows that only fall)

All of them use the same row format, `kind<TAB>key<TAB>value`, and a kind's limit is `limit<TAB>kind<TAB>value`.

| Ratchet | Measure | Baseline | Update | Trailer(s) | Engine | Fall lock |
|---|---|---|---|---|---|---|
| Scala quality: complexity, length, duplication, mixed (+`clock-reads`) | `quality` module, `sbt effectSites` | `complexity-`, `length-`, `duplication-`, `scala-mixed-baseline.tsv` | `scripts/quality-report --update` | `Complexity:`, `Length:`, `Duplication:`, `Design:` | `scripts/ci/quality_ratchet.py`: its own `Ratchet`, violations, growth and falls; it reads rows through `parse_rows` | `refused_falls` |
| Scala coupling (fan-out, distance + ceilings, ce, cycles, layers, databag, datafanout) | `project/Coupling.scala` | `coupling-baseline.tsv` (+ `-layers`, `-fanout-refs`, `-collaborators`) | `scripts/coupling-report --update` | `Coupling:` (and split / rename / exempt forms) | `scripts/ci/coupling_ratchet.py` + `coupling_rows`, `_growth`, `_splits`, `_renames`, `_violations`: its own int rows and rules | `refused_falls` |
| Python quality (+ pyright count) | the library's `py_quality` / `py_types` (`scripts/py_quality_report.py`) | `py-quality-baseline.tsv`, `py-types-baseline.tsv` | `scripts/py-quality-report --update` | `Complexity:`, `Length:`, `Duplication:`, `Coupling:`, `Typing:` | `baseline_ratchet.Spec` (strict paths: the migrated tools) | yes (engine) |
| JS/TS quality (+ Twirl inline scripts) | `scripts/js-quality/` | `js-quality-baseline.tsv` | `scripts/js-quality-report --update` | the Scala ratchet's four | `baseline_ratchet.Spec` | yes |
| Swift, Kotlin (+ `.kts`) | `scripts/mobile-quality-report` (lizard) | `swift-`, `kotlin-quality-baseline.tsv` | `--update` | `Complexity:`, `Length:`, `Duplication:` | `baseline_ratchet.Spec` | yes |
| Nix, Terraform, Twirl markup | `scripts/config-quality-report` | `nix-`, `terraform-`, `twirl-quality-baseline.tsv` | `--update` | `Length:`, `Duplication:` | `baseline_ratchet.Spec` | yes |
| Design rules (naming, effect, state, import-io, mixed, fanout, distance, layer, dircycle, databag, datafanout) | `scripts/design-rules/` | `design-baseline.tsv` | `design_check.py update` | `Naming:`, `Design:`, `Coupling:` (+ the split credit) | `baseline_ratchet.Spec` | yes |
| Shell gate (+ workflow `run:` blocks) | `shell_measure.py`, `workflow_runs.py` | `shell-baseline.tsv` | `shell_gate.py update` | none: no trailer admits a rise | `Spec` for violations and falls; its own growth rule (the first `run-lines` freeze) | `refused_falls` |
| No-synchronized (`sync-use`, `lock-use`, `volatile-use`, `thread-new`, `thread-local`) | `nosync_measure.py` | `synchronized-baseline.tsv` | `scripts/nosync-report --update` | `Design:` (no trailer admits `sync-use`) | `Spec` + its own "no trailer" rise check | yes |
| Identity boot cost | `scripts.IdentityBootCost` | `identity-boot-cost-baseline.tsv` | `scripts/identity-boot-cost --update` | (a tolerance in percent, not a frozen row) | `scripts/identity_boot_cost.py`, its own | no (a measurement with noise) |

The trailer rule is shared by all of them: `trailers.py` (`unjustified_rises`, the final-block attribution rule, and
`print_misplaced`). So is `scripts/ratchet-diff`, which renders every baseline's rows (fell / rose / new).

### Exception tables (rows that admit something past a rule, on purpose)

| Table | Row | Why lint | Limit | Dated / owner | Trailer | Weekly listing | Reader(s) |
|---|---|---|---|---|---|---|---|
| `design-exemptions.tsv` | `kind key added why limit` | specific (`ratchets.reasons`) | yes: rise refused, fall refused until lowered, gone = strike | `added` | the kind's (`Design:`, `Naming:`, `Coupling:`) | `design_trailers.py` (as rows a `Design:` commit added) | `exemptions.py` (vendored to agentctl, which reads its own table with it) |
| `sleep-exceptions.tsv` | `sleep-use file added why uses` | specific | yes, and every measured sleep needs a row | `added` | `Design:` | from this stage on, `design_trailers.py` | `sleep_rule.py` |
| `shell-keeps.tsv` | `keep path added why` (was `path added why`) | specific | none: presence; a key within every limit is stale | `added` | none | none | `shell_gate.py` |
| `quality-data-tables.tsv` | `table path:Owner.member added why` | its own variant of the specific lint ("what the table holds") | none: presence, plus "the member must read as data" | `added` | `Length:` | none | `ratchets.quality.DataTables` (Scala) and `quality_ratchet.py` |
| `coupling-exemptions.tsv` | `kind pattern limit\|exempt owner why [added]` | specific, for `class` / `package` rows an agent adds | a number or `exempt` | `owner` (module), `added` (optional on old rows) | `Coupling:` + `Coupling: exempt <X> — <why>` | `scripts/coupling-report --new-exemptions` (weekly issue), `--exemption-slack` | `project/Coupling.scala` `Exemptions`, `coupling_exemption_history.py` |
| `scripts/design-rules/fanout-allow.tsv` | `allow path added why` | specific | none | none | none | none | `fanout_lint.py` |
| `coupling-exemptions.tsv` | `kind pattern added why limit\|exempt` (was `kind pattern limit\|exempt owner why [added]`) | specific, for `class` / `package` rows an agent adds | a number or `exempt` | `owner` (module), `added` (optional on old rows) | `Coupling:` + `Coupling: exempt <X> — <why>` | `scripts/coupling-report --new-exemptions` (weekly issue), `--exemption-slack` | `project/Coupling.scala` `Exemptions`, `coupling_exemption_history.py` |
| `scripts/design-rules/fanout-allow.tsv` | `path why` (30+ characters) | length only | none | none | none | none | `fanout_lint.py` |
| `.github/gating-checks.tsv` | `kind workflow name proven note` | none | n/a (a registry: unproven / proven) | none | none | none | `gating_checks.py` |
| `Fix-Replay: none — <why>` | a trailer, not a table | none | n/a | commit date | itself | `fix_replay_exemptions.py` | `agentctl land` |

## 2. Duplication found

1. **Three compare engines.** `baseline_ratchet` (`Spec`, `check`, `violations`, `growth`, `falls`, `refused_falls`,
   renames, the split credit) serves the Python, JS/TS, mobile, config, design, shell and nosync ratchets.
   `quality_ratchet.py` re-implements violations, growth, falls and the range check over int rows. Its `Ratchet.spec`
   already builds a `Spec`, so the difference is only the int/float reading. `coupling_ratchet.py` has its own engine
   for the same four steps, plus rules that are really coupling's own (ceilings, presence rows, layers, splits).
2. **Three "no trailer admits a rise" variants.** The shell gate (`grown`, `range_growth`), nosync (`refused_rises`)
   and each `update` refusing a rise. It is one property of a kind ("unadmittable"), written three times.
3. **Five exception parsers and five reason lints.** `exemptions.parse`, `shell_gate.parse_keeps`,
   `quality_ratchet.declared_tables`, Scala `Exemptions` and the coupling ratchet's history reader each parse their own
   columns. The lints are `ratchets.reasons.reason_problems`, `quality_ratchet.table_reason_problems` (the same
   patterns, another lead word), the keeps' 40 characters and fan-out allow's 30 characters. Three of them have an
   `ISO_DATE` regex of their own.
4. **Two staleness rules.** A limit row "within its rule now: strike" (`exemptions.limit_verdict`) and a presence row
   "within every shell limit now: strike its keep" (`shell_gate.stale_keeps`). They are the same rule.
5. **Weekly listings per table.** Coupling has `--new-exemptions`, `Design:` has `design_trailers.py`, and Fix-Replay
   has its own. The keeps and the data tables are never listed.

## 3. Target design

### One ratchet core: the library's `ratchets.baseline_ratchet` (movies' own shim of it was retired 2026-12-21)

It already is the core. What stays to fold onto it:

- **Row model:** `Rows = Dict[(kind, key), number]`, `limit` rows, `parse_rows(text, number)`. The int reading of the
  Scala ratchets is a `Spec.number` field (default `float`), not a second engine.
- **Compare:** `violations` (past its row; a new key past its kind's limit; the limit itself rising), `strict`,
  renames (`moved_from`).
- **Rise refusal:** `growth` + `trailers.unjustified_rises`, per trailer. **New `Spec.unadmitted: Tuple[kind, ...]`**:
  kinds no trailer admits (shell: all, nosync: `sync-use`). The engine refuses their rises in `check` and in `update`.
  This replaces `shell_gate.grown`, `nosync_report.refused_rises` and nosync's `update` guard.
- **Fall lock:** `falls` + `refused_falls`, unchanged.
- **Update:** `update_saying_rises`.
- **ratchet-diff rendering:** `scripts/ratchet-diff` reads every `Spec` through one registry instead of its own list
  of baselines.

### One exception model: `scripts/design-rules/exemptions.py`

One format for every table:

```
<kind><TAB><key><TAB><added YYYY-MM-DD><TAB><role>: <specific why>[<TAB><limit>]
```

A `Table` says what differs between tables:

- `path`: the table's file;
- `trailers`: the trailer → the kinds whose rows, when added or loosened, need it;
- `only_kinds`: the kinds the table may hold (by default, the trailers' kinds); a row of any other kind is refused;
- `limited`:
  - True: the fifth column is the limit. A rise past it is refused. A fall below it is refused until the limit is
    lowered. A key that is gone has its row struck.
  - False (a presence table): the row admits its key whole, and a key within its rule again makes the row stale;
- `reason`: the why lint (`specific_reason` by default, a table's own where its why leads with something else);
- `unlisted`: when set, every measured key needs a row (the sleep rule).

`refusals(table, text, measured, ranges, judged)` is the one check. It reports:
- row lint: the date, the why, and the kind;
- measured keys with no row;
- limits and staleness;
- the trailer rule.

**Why one file per table, and no shared file with a `kind` column?**
- Each ratchet already owns its table, and each pre-push check is selected by the paths it reads. One shared file
  would run every check on every exception edit.
- Parallel lanes would also conflict on one file.
- The `kind` column already carries the kind, so a later merge into fewer files stays mechanical.

**`owner`.** Only the coupling exemptions have one (the sbt module), and it is derivable from the key. The unified
format drops it: Scala derives it when it needs it. The weekly listing reads the `added` date and the commit that
added the row (git), not an owner column.

**The Scala side** gets `tools.ExceptionTable` in the build (`project/`). It reads the same five columns, and both
`Coupling.Exemptions` and `ratchets.quality.DataTables` parse through it.
- For the coupling exemptions, the limit column holds either a number or `exempt`. `exempt` means an unlimited limit:
  a third `Table` mode, `limited="optional"`, which Python's `limit_verdict` learns.
- The data tables are presence rows. Their "is data" check stays `DataTables`' own.

**The weekly listing.** Every `Table` is registered once (a `TABLES` registry in `exemptions.py`). The weekly job lists
every row added in the week from every table, with its date, commit, trailer and why. One step replaces
`--new-exemptions` and the table half of `design_trailers.py`; `Fix-Replay:` stays a trailer listing.

## 4. Migration plan

Each step is behaviour-identical. The proof for each step has two parts:
- the tables' own tests, plus a before/after run of the check over the current tree, which must accept or refuse
  exactly the same;
- for a format change, a differential run of the old code against the new over perturbed tables: every row dropped,
  each limit raised, lowered or removed, a bad date, a generic why, a foreign kind, a new measured key and a gone one.

| Stage | Step | Status |
|---|---|---|
| 1 | `exemptions.Table` + `refusals` (the one check); `trailer_problems`, `specific_reason` and `long_reason` split out. The old functions (`parse`, `row_problems`, `added_rows`, `problems`) keep their API, which agentctl's `quality/design.py` reads | **landed** |
| 1 | The design exemptions (`design_check.py`) → `refusals` | **landed** |
| 1 | The sleep rule (`sleep_rule.py`) → `refusals` (`unlisted`) | **landed** |
| 1 | The shell keeps → a `keep` kind column, a presence `Table` with `long_reason(40)` | **landed** (differential: 329/329 variants agree) |
| 1 | The weekly `Design:` listing also reads `sleep-exceptions.tsv` and `synchronized-baseline.tsv` | **landed** |
| 2 | `fanout-allow.tsv` → `allow` kind, `added` column (backfilled from `git log --diff-filter=A`), a presence `Table` with `long_reason(30)` (differential over the allow table's variants: exit codes agree) | **landed** |
| 2 | `Spec.unadmitted`: fold the shell gate's `grown` and nosync's `refused_rises` / `DESIGN_SPEC` into the engine (3 copies → 1). Dropped with it: the shell gate's one-time admission of the run blocks' first freeze (its base always holds `run-lines` now) | **landed** |
| 3 | `quality_ratchet.py` onto `Spec` / `check` (`Spec.number`, a whole number for the Scala rows); its own violations, growth, falls, range check, update and rows reading deleted (the engine's `check` and `update_saying_rises`; differential over 1360 perturbed measures and tables: exit codes agree, output identical outside the data-table row wording) | **landed** |
| 3 | `quality-data-tables.tsv` → a presence `Table` (`exemptions.data_table_reason`, the lead that says what the table holds); its date, why, kind and `Length:` trailer rules are `refusals`'. The file already had the unified columns. Its check moved out of `quality_ratchet.py` into `scripts/design-rules/data_tables.py` (the design-rules layer is over `scripts/ci`: a ci module may not import `exemptions`), run beside it by the pre-push sbt step and `scripts/quality-report`; its own shape check (four columns, a `path:member` key, no duplicate) and the measure's "read as data" verdict stay with it | **landed** |
| 3 | The Scala reader of the data tables (`ratchets.quality.DataTables`) → `ExceptionTable` | **landed** with stage 4: `project/ExceptionTable.scala`, one source compiled into the build, common's tests and the `quality` module; a row off its shape is the Python check's to say, the measure reads the rows that hold |
| 4 | `coupling-exemptions.tsv` → the unified column order (`kind pattern added why limit\|exempt`). `added` backfilled from git blame, `owner` dropped, the twelve older roots, registries and foundations given a role lead. `Coupling.Exemptions` reads it through `ExceptionTable`; its row lint, kinds and trailer rule are `refusals` (`scripts/design-rules/coupling_exemptions.py`, run beside the coupling ratchet: a ci module may not import `exemptions`); only the `Coupling: exempt <Class> — <reason>` trailer stays in `coupling_exemption_history`. No `limited="optional"` mode was needed: `exempt` reads as no number, so a row's loosening (added, a number made `exempt`, a limit raised) is the engine's, and the table is judged against no measure (stale rows stay the weekly slack list's). **Behaviour changes**: a limit lowered or `exempt` made a number needs no trailer (a fall, as in every other table), and every row (a new `foundation`/`root` row too) needs a specific why. Equivalence: 102 perturbed variants, old vs new, 71 agree and the 31 others are exactly those falls | **landed** |
| 4 | `coupling_ratchet.py`'s generic compare onto the engine: `baseline_ratchet.past_rows` (a row past its row, a new key past the limit unless credited as a move) and `fallen_rows` are the one compare that the engine's `kind_violations` / `falls`, the coupling frozen kinds, `ce` and the coupling falls all call (4 copies → 1); the cycle, layer, rank, module-edge, ceiling, split and rename rules stay in coupling's modules, not being generic | **landed** |
| 5 | One weekly listing over the registry of exception tables (`exception_tables.TABLES`, `scripts/design-rules/weekly_exceptions.py`, the workflow's one list step); `scripts/coupling-report --new-exemptions`, `coupling_ratchet.py new-exemptions`, `coupling_exemption_history.new_exemptions` / `print_added` and `scripts/ci/design_trailers.py` retired (4 listings -> 1). Equivalence over the last 7 days: all 10 coupling rows and all 445 design rows and 63 `Design:` commits of the old lists are in the new one; the new list also shows the keeps' and the fan-out allow table's rows, and a raised limit | **landed** |
| 5 | `scripts/ratchet-diff` reads the ratchet registry (`scripts/ci/ratchet_specs.py`, one `Family` per baseline: kinds, engine `Spec`, printing, move credit, zero limits): its metric list, family prefix / path-key / Scala-row / zero-limit tables and `--<family>-rows` flags (5 lists -> 1); the shell gate imports its baseline and kinds from it. Output byte-identical over 5 ranges, markdown and TSV | **landed** |
| 6 | The keeps and the fan-out allow table hold the specific why (`long_reason` retired; both tables take `specific_reason`, the default). Owner decision 2026-12-03. Six of the seven keeps and three allow rows were rewritten to lead with a role; a generic why is refused in each table (`shell_gate_test`, `fanout_lint_test`, `exemptions_test`) | **landed** |

**The plan is complete.** Stages 1-5 are landed; what stays by design: one file per exception table, the coupling
ratchet's own rules (ceilings, layers, splits) beside the engine, the Python and design-rules `Spec`s outside the diff.

## 5. How to add

**An exception table**
1. Write the file `test/resources/<name>.tsv` in the one format `kind<TAB>key<TAB>added<TAB>role: why[<TAB>limit]`.
2. In the tool that checks it, declare its `exemptions.Table` (path, trailers, `only_kinds`, `limited`, `reason`, `unlisted`)
   and run `exemptions.refusals(TABLE, text, measured, ranges)`; a CLI that only checks rows uses `table_cli.main`.
3. Register the `Table` in `scripts/design-rules/exception_tables.py` `TABLES`: the weekly report then lists its rows added
   or loosened. (A baseline a trailer admits rows of, but that is no exception table, goes in `WATCHED`.)
4. The weekly test (`weekly_exceptions_test.py`) proves a registered table is read; its own tool's test proves its rules.

**A ratchet**
1. Build its `baseline_ratchet.Spec` (title, baseline, trailers, `held`, `unadmitted`, `number`) and call `check` /
   `update_saying_rises` from its report tool.
2. Add a `Family` to `scripts/ci/ratchet_specs.py` `build()` (baseline, kinds, spec, and how its rows print and follow a move):
   `scripts/ratchet-diff` then shows it, with a `--<family>-rows` flag when a measure writes its rows
   (`ratchet_diff_cli.py` `MEASURES` names the measure; `ratchet_specs_test.py` checks the two agree).
3. Give its trailers and kinds in `test/resources/` baseline header; the fall lock needs nothing more.

Proposal for the owner (not done, as it changes behaviour): give the keeps and the fan-out allow table the specific
why (`long_reason` → `specific_reason`). Six of today's seven keeps would fail it today and need their why rewritten to lead with a role
of five words or fewer.
