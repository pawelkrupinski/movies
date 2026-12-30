---
name: agent-ops
description: How an agent works in this many-agent repository — its own worktree, the landing flow (`agentctl land`, or a `<sha>:main` push by hand), batching pushes, the red-build gate, process hygiene (agent-procs, never pkill by pattern), waiting on long runs and CI (wait-for, ci-wait), where time went (agent-time), the kept sbt server (sbt-warm, `--serve`, JVM slots), and the worker/web downtime policy. Use when starting a task, landing or pushing, waiting on anything, running sbt, killing a process, or restarting a deployment.
---

# Agent operations

The rules themselves are in `CLAUDE.md`; this skill holds the mechanics. Dated incidents behind them:
`docs/agent-workflow-history.md`.

## Worktree and landing flow

- **Work in your own worktree, never the root checkout** (`/Users/pawel/projects/movies`, branch `main`, shared,
  must end every session clean). **Lane worktrees go on the no-log volume** (the owner, 2026-12-06: the sbt `target/`
  churn of ~20 worktrees fed fseventsd; FSEvents logging and Spotlight are off on `/Volumes/kinowo-cache`), run from
  the root checkout: `git worktree add -b <branch> ../wt/movies-<name> origin/main` (from local `main` while GitHub is
  unreachable). `~/projects/wt` is a symlink to `/Volumes/kinowo-cache/worktrees` (and agentctl's `~/bin-wt` one to
  `/Volumes/kinowo-cache/bin-wt`); `scripts/worktree-new <name>` creates the links and target directories (idempotent)
  and makes the worktree, and with the volume NOT mounted falls back to the old sibling `../movies-<name>` (the fallback,
  not a refusal: a detached disk must not wedge every lane). Worktrees made before 2026-12-06 finish where they are
  (siblings, or under `.claude/worktrees/`, gitignored); never move a live one. git lists a worktree by its REAL path
  (`/Volumes/kinowo-cache/worktrees/movies-x`) while you reach it through the link: a tool comparing paths takes
  `realpath` of both sides (`worktree_place.same_place`).
  Tool calls start in the root checkout: `cd` into your worktree in **every** command.
- Enforced: `.claude/settings.json` runs agentctl's shared `~/bin/claude-hooks/root-checkout-guard` (movies' settings: `.claude/guards.tsv`; code and specs: ~/bin/AGENTCTL.md, "claude-hooks"), which denies an Edit/Write to
  any non-ignored root path and reports a Bash command that dirties the root or switches its branch;
  `scripts/hooks/pre-commit` refuses a commit in the root (`ALLOW_ROOT_COMMIT=1` for a person doing it on purpose).
  `scripts/root-checkout-check` (run by `agent-procs` and every push) warns when the root is off `main` or dirty.
- **The only ref that reaches origin is `main`.** Never push a feature branch, never open a PR (the bot PRs
  CLAUDE.md lists, the `chore/identity-capture` verdict push and `scripts/mobile-ship.sh`'s own release commit are the
  exceptions — see `CLAUDE.md`). Before typing `git push` or `gh pr create`, run `git rev-parse --abbrev-ref HEAD` and name the
  ref you push (`<sha>:main`); a push of anything but `main` violates the rule.
- **Fix ratcheted code in the area you touch** (CLAUDE.md, "Design rules"): before landing, read the pre-push `frozenrows`
  warning (or `scripts/ratchet-diff <base>..HEAD`); fix the frozen rows of the files you changed and record the falls in
  the same push, or give the reason in your report.
- **A refactor** (complexity, coupling, moves, splits; identity code too): follow the checklist "Landing a refactor"
  at the top of `docs/landing-process.md`.
- **Landing:** rebase onto main → every relevant layer green locally → `~/bin/agentctl land --until-done` from your
  worktree as your LAST step (Bash `run_in_background=true`, end your turn, report ONCE after its last line). It
  queues (or resumes its own entry), waits for the verdict and ends `DONE <sha> ... worktree removed` -- it proves
  every local commit's patch on origin/main and removes your clean worktree and branch itself, so no `git branch -D`
  by hand -- or `NOT LANDED: <why>` + `next: <command>` (do that, then run it again); exit 2 is its deadline (run it
  again), exit 3 landed but the worktree kept (say why). Table: `docs/landing-process.md`, stage 2. Deleting a
  branch you didn't create, or an unmerged one, needs the user's OK first.
  The page layers (PageTest, Playwright) and `e2e (rest)` are not landing requirements since 2026-11-17 (the owner's
  "B1"): neither the hook nor the landing check runs them; Main does, after landing, as gate rows. Run the page layer
  locally when you change UI -- cheap insurance, not a gate.
  - *By hand* (when `agentctl land` cannot run): `git fetch && git rebase origin/main`, then push the named commit
    from your own worktree: `git push origin <sha>:main`. Never `HEAD` while a rebase is stopped (a stopped rebase landed 7 commits
    at once), never `git push origin main` from the shared root (others detach it).
- **Subagents** commit on their own branch, rebase, and hand back to the agent that spawned them. A subagent lands
  only when every gate is already green locally; it never waits on CI — the lead (one landing agent) does.
  Subagents of one session share its scratchpad: each lane writes its temp output (logs, probes, fixtures in progress) under its
  own subdirectory of it (`<scratchpad>/<lane>/`), never loose in the scratchpad root, or lanes overwrite each other's files.
- **Never yield with a dirty tree you own:** commit (preferred) or `git stash push -u -m "<what + why>"`. An
  interrupted task still owes a checkpoint: a `wip: <state>` commit on your own branch or a labelled stash. Note
  `git stash` is shared by every worktree of the clone.
- **Don't strand work on a stale base:** behind main → rebase before piling on more.
- **Touch only what's yours:** dirty files you did not create are a co-agent's WIP — surface them; never
  `git add -A`, commit, stash or discard them.

## Pushing to main (when GitHub is reachable)

A push to `main` starts ~20 jobs. Since 2026-10-22 the run in flight is NEVER cancelled: it finishes and publishes,
a newer push queues behind it, and an even newer push replaces that queued run, which shows as cancelled (github.com's
one running, one pending). Until then a newer push cancelled
the run in flight, and on 2026-10-21 39 of 51 runs died that way. Still batch, because every run that does start
takes ~20 min of runners:

- Push when a coherent change is locally green, not after every commit; several commits in one push are one run.
- If the run for your previous push is under ~10 minutes old, keep committing and push once.
- Judge `main` by the newest COMPLETED run, never a superseded (skipped) one.
- Always fetch + rebase immediately before pushing. If a push's CI fails, fix forward; don't undo the push.

## The pre-push hook and the red gate

Install once per clone: `scripts/install-hooks.sh` (shared, relative `core.hooksPath=scripts/hooks`, so every
worktree runs its own copy). The full check inventory, what selects each check, and the red-gate design are in the
header of `scripts/hooks/pre-push`. Run it without pushing: `scripts/hooks/pre-push --range <base>..HEAD`.

- Checks are selected by the paths the push changes (eslint, roster drift, snapshot stamp, one warm sbt run of the
  lint specs — every repo-reading lint spec too on a change under `scripts/`, `.github/`, `.claude/`, `CLAUDE.md`,
  `build.sbt`, `project/` or test trees — dashboards, scripttests incl. the Linux leg when Docker is up, actionlint,
  shellcheck on added warnings, ios compile, judgements lint; identity-slice's old-ref compile runs on Main, after landing).
- **Red gate:** before the path checks, the hook reads the newest COMPLETED run on main of Main, Identity model
  convergence and Identity takes -- exactly those three (the owner, 2026-10-27; Identity takes, the takes rows, since
  2026-11-08; one bounded `gh run list` each; gh unreachable → warned, not blocked).
  While one is red, every pushed commit touching a production path (`*/src/main/`, `conf/`, `build.sbt`,
  `project/`, `infra/nix/`, `Dockerfile`) carries `Fixes-Red: <run id>` naming a red run. Tools-only commits
  (scripts, docs, skills, tests, fixtures, `test/resources/`, `.github/`) land without one. The Identity findings
  report (a recording's data findings, one issue per country) is not gating.
- **Check first, then push.** git opens the push's ssh connection before it runs the hook, and a connection held
  through a 20–76 min hook can die (a network blip): the hook prints "all clear" and the push dies ("closed by remote
  host", "Broken pipe", "unexpected disconnect while reading sideband packet"). So run
  `scripts/hooks/pre-push --range origin/main..HEAD` first, then `git push origin <sha>:main`: the hook reuses the stored
  pass and the connection lives seconds. A push that died after "all clear" is re-pushed as is — the same reuse. The
  hook says so itself when it ran over `PREPUSH_LONG_SECONDS` (300).
- Bypasses — always say so in your report: `PREPUSH_SKIP=redgate`, `PREPUSH_SKIP="<checks>"` (names: `redgate`,
  `lintspecs`, `linux`, `sbt`, `ios`, … — every check name in the header), `git push --no-verify` (all).

## Processes

- **Never `pkill -f` / `killall` by pattern** — other agents' processes match it. `scripts/agent-procs kill --mine`
  (SIGTERM what runs under the current worktree; `--worktree P`, `--dry-run`, `--force`).
- A call to `scripts/sbt-warm` whose server vanished mid-call ends within ~30 s (server liveness, exit 75 `STALLED ...
  its server vanished` after one retry in a fresh server), and its client is KILLed if it ignores TERM.
- `scripts/agent-procs` audits every worktree (dirty, unmerged vs main, lock owner, its processes);
  `scripts/agent-procs prune [--yes]` removes the removable ones and their merged branches.
- `scripts/agent-time [--longest N] [--agent <id> --top N]` shows where a session's subagents spent their hours
  (polls and background waits by what they waited on, idle gaps, sbt runs by shape, the pre-push hook).

## Waiting

- **Your own long run** (slice batch, local measure, sbt suite, capture): `scripts/wait-for <log> --contains <text>`
  (or `<log> <regex>`; `<log>` alone waits for any content) `[--pid P] [--timeout 2h]` with `run_in_background`,
  then act on its notification. Never a foreground `until grep; sleep` loop, and never `wait-for` / `ci-wait` /
  `agentctl wait` itself in the foreground: `~/bin/claude-hooks/foreground-wait-guard` denies one bounded to more
  than a minute (a week of 2026-11 spent 7-11 agent-hours in ~170 s foreground `wait-for` slices).
- **A subagent does not hand back before its landing verdict:** `scripts/claude-hooks/handback_guard.py` (SubagentStop) blocks the stop while an `agentctl land` change from the agent's worktree is queued, checking, checked or pushing in agentctl's state.json; wait for the verdict in the background, then hand back. It allows (saying why) a change over 3 h old, a `waiting` one (red main), and an unreadable or stale (over 10 min) state. 2026-12: 41.5 h in "bg wait: land", 28.1 h in "poll: land", lanes handing back before the verdict.
- **No unbounded loop in the background either:** `~/bin/claude-hooks/unbounded-poll-guard` denies a
  `run_in_background` (or `&`) command whose `while`/`until` loop sleeps with no bound, a sleeping `for ((;;))`, or
  `tail -f` without `--pid` -- in the command, a `bash -c` script, a heredoc it runs, or a scratchpad script it runs
  -- and prints the one-command `scripts/wait-for` fix. Bounded: a `for i in $(seq 1 N)` count, a `$SECONDS` /
  `date +%s` deadline or `-lt` counter in the loop, a `timeout N` around the shell or script, wait-for / ci-wait.
  2026-11-18: seven `until grep -q DONE log; do sleep 10; done` loops ran 22-46 h after their agents ended.
  Leftovers: `scripts/agent-procs` lists orphaned watchers (their `claude` gone, read from the process's
  CLAUDE_PID), and `kill --mine` reaps your own session's (by CLAUDE_CODE_SESSION_ID), never another's.
- **CI status, before any `gh run ...`:** `scripts/ci-status` (one line per gating workflow, newest run on main;
  `--sha <commit>`; `--run <id>` = that run's failed jobs and steps), then `~/bin/agentctl ci-why [<id>]` for the
  failure's log. ~450 hand-written `gh run list/view --json jobs/--log` calls a week (2026-11) asked exactly these.
  `gh run rerun` is denied by `scripts/claude-hooks/gh-run-guard` (a rerun is never a fix); list/view/watch are advised.
- **Owner decisions reach every session:** `scripts/claude-hooks/owner-decisions` (UserPromptSubmit) adds each
  pending agentctl owner decision -- read from its snapshot's structured `asks` (`~/.cache/agentctl/state.json`: each
  told ask of an owner-only category, with its `! ~/bin/agentctl decide ...` line), never from inbox text that may
  quote "WAITING ON YOU" -- to the prompt's context -- put it to the user verbatim at the top of your reply; once per session, again when it
  changes, after 30 min or after a compaction. It fires only when the owner sends a prompt and carries only
  decisions, so it does not replace the orchestrator's notifier, which wakes an idle session for every owner alert.
  Its SessionStart half says, after a compaction and on startup in the root checkout (the orchestrator), to start it.
- **The orchestrator's owner notifier is a background Bash call, not a Monitor:** `~/bin/agentctl inbox wait
  --since-ack --audience owner --timeout 43200` with `run_in_background=true`. It exits, and wakes you, on the first
  new owner item (or after 12 h); ack what it printed, then start it again. Never a Monitor: every Monitor expires
  after at most 30 minutes whatever its command (`--forever` included), so it was re-armed every half hour
  (2026-11-18); and never `--forever` under Bash, which notifies only when the command exits.
- **CI wait:** `scripts/ci-wait`, never a hand-written `gh run view`/`sleep` loop. `--run <id>`; `--workflow <w> --sha
  <commit>` (waits for the run to appear, then to finish); several `--workflow`s for a set; `--or-later` (a green run
  at that commit or later), `--until-green` (wait through reds), `--any-completed` (each workflow's newest verdict).
  A cancelled run is followed to the run that superseded it (`--no-follow`: exit 3). Exit 0 green, 1 red,
  2 timeout/unreadable, 3 cancelled. Run it in the background.

## sbt: `scripts/sbt-warm`

- Run sbt through `scripts/sbt-warm "<command>"`: one kept server per worktree (extras stopped on the next call;
  stopped by its keeper after 10 idle minutes, `KINOWO_SBT_WARM_IDLE_MINUTES`, never under a running command), a fresh worktree's targets seeded from the newest local main build (a cold 232 s spec
  run becomes ~50 s). Don't mix with a plain `sbt` (or a bare `sbt --client`) in the same checkout while the server
  lives: only a call through the script counts as in use. A tool that needs an sbt of its own there (`it-local.sh`:
  the it/ suites read `MONGODB_URI` from the sbt JVM's own environment) runs it as `scripts/sbt-warm --exclusive <who>
  sbt <command>`: it waits for the server's running command and holds the server's next ones until it ends, so the two
  never compile one `target/` at once. Details: `test-layers`.
- **A server gone missing?** `~/.cache/kinowo-sbt-warm/stops.log` has a line for every server and keeper sbt-warm
  stopped (when, why, which process asked) and a `vanished` line for one that ended otherwise, naming the JVM reaper's
  kill (`agentctl reap`'s `~/.cache/agentctl/reap.log`) or a crash file when one exists; each keeper's own log is `<key>.log` beside it.
  `--stop` stops the checkout's keeper with its server and returns once the keeper is gone and its JVM slot free
  (waiting up to 10 s for a keeper still starting, SIGKILL past 10 s of SIGTERM). The reaper's hog rule spares a
  server whose keeper lives.
- **Long-lived servers** (the fixture server, any `runMain` that serves until stopped):
  `scripts/sbt-warm --serve '<command>'` — it keeps the checkout's server (and so its slot) in use until stopped, so
  stop it when done.
- **One JVM, one slot:** sbt-warm, identity-slice and identity-measure-local share the machine-wide JVM slots
  (`KINOWO_JVM_SLOTS`, default 4; `scripts/jvm-gate`) and size their JVMs for 4 cores. A kept sbt server and an
  `identity-slice --serve` JVM each hold a slot for their whole life, idle or not (held by a keeper process beside
  them, `jvm_slot_keeper_start`); commands run in them take none, and each stops after 10 idle minutes. So an idle one
  of yours can queue another agent: `scripts/sbt-warm --stop` when you are done with a worktree
  (`identity-slice --stop-served` stops every agent's kept slice JVMs, not only yours). Never lower
  `KINOWO_JVM_SLOTS` to get ahead — wait for a slot.
  **Cores too (2026-11-18):** with the governor (`agentctl gov`, the Mac), the keeper's ticket is the server's memory
  only; each sbt-warm command, what-if or slice request takes a cores ticket of its own, charged its job (testUnit /
  test / what-if 4, compile 3, testOnly / slice 2, or the job's measured p75 from `agentctl gov stats`), and waits
  while the charged cores (or the load, whichever is higher) plus its own would pass the cores. A pre-commit check's
  ticket carries its hook's cores (`KINOWO_GOV_CPU_HELD`). A whole-module `testUnit` / `<module>/test` of yours the
  governor would hold goes to ci-runner's measure lane when it is free (`scripts/ci-sbt`, said in the log; its exit is
  the CI sbt step's: 0 passed, 1 failed, 2 no verdict); `scripts/sbt-warm --local` / `--ci` (or
  `KINOWO_SBT_WARM_ROUTE`) decide. `scripts/fail-before` routes its two runs the same way (`--ci` / `--local`,
  `KINOWO_FAIL_BEFORE_ROUTE`). A testOnly, a compile, a check's or a red fix's run stays local.
  A heavy job that is no JVM goes through it the same way: `scripts/gov-run [--class C] --job J [--cores N] [--mem GB]
  -- <command...>` (or the JVM gate's `gov_hold` / `gov_run` inside a script) waits for admission -- the governor's own
  wait -- and runs the command holding the ticket, which a gated child rides; off the Mac, with `KINOWO_GOVERNOR=0`, in
  a check's hook or under a parent's ticket it runs at once. `run-script-tests`, `page-tests-local`'s Playwright rows,
  `backtest-alerts-local` and the mirror's seed take theirs themselves.
  **AN AD-HOC HEAVY COMMAND TAKES A TICKET TOO, WITH ITS MEMORY** (the owner, 2026-12-06: two `python3 jfr_collapse.py` an agent
  typed, each loading a whole JFR recording, grew to 199 and 175 GB of footprint and filled the 80 GB swap, because a command that
  never asks the governor is never charged or capped): anything that may load a recording, a corpus or a dump whole -- a script
  over a `.jfr`, a heap dump or a big TSV, a notebook, a one-off Python -- runs as `scripts/gov-run --job <name> --mem <GB> --
  <command>`, the GB being what it may use. agentctl's memory guard (watchdog invariant WG, ~/bin/AGENTCTL.md) ENDS any process
  descended from an agent session that passes 24 GB of footprint (compressed and swapped pages included; the memory of its
  ticket when that is more), or that is the machine's top consumer while swap is 85% full, and tells the owner and your session.
  This is the "heavy-run" the older docs named: there is no `heavy-run` command. `identity-measure-local`,
  `identity-measure --footprint` and `identity-landing-check --local` (via sbt-warm / it-local.sh) take their slot
  themselves, so run them directly; never route around the gate.
- **The memory gate** (`KINOWO_MEMORY_GATE_GB` 20 paged AND `KINOWO_MEMORY_GATE_FREE_GB` 6 free) waits as long as
  memory is short, with a status line every `KINOWO_MEMORY_GATE_STATUS_SECONDS` (180); the slot wait goes ahead after
  `KINOWO_JVM_SLOT_MAX_WAIT` (1800 s) only while memory is fine. Escape hatch: `KINOWO_MEMORY_GATE_MAX_WAIT=<s>` goes
  ahead after that long; `KINOWO_MEMORY_GATE=0` turns the gate off. Say so in your report if you use either.

## Speed habits

- Dispatch every variant of a CI experiment at once (refit and measure dispatches each get their own lane).
- A CI speed-up counts only when a CI run proves it (a Mac is not the 2-core runner).
- Run a changed script's self-test on Linux (`scripts/run-script-tests --linux`) before landing it.
- Start local checks beside a dispatch, not after it; wait in the background, never in foreground sleep loops.
- Ratchet numbers are computed: a lane report pastes `scripts/ratchet-diff <base>..<head>` (`--measure` when a fall
  may be unrecorded), and a split of a frozen class is checked with `scripts/coupling-report --check-split <X> <piece>...`
  before committing it.

## Downtime policy

- **Workers** (`worker-pl`, `worker-uk`, `worker-de`, `worker-us`, `worker-es` Deployments on k3s) may go fully down
  without ceremony: scale to zero and back or delete the pod, watch Flux roll out, sanity-check, move on. Up to ~15
  minutes is in the "just do it" bucket — the read model keeps serving what is projected.
- **The web / read tier (`kinowo.net`, `showtimes.cc`) must not go fully down if there is any way not to.** Prefer a
  rolling deploy that keeps one pod serving; when moving or resizing a node, bring the replacement up first. A brief
  5xx window during a rolling deploy is fine, and so is a genuinely unavoidable short full outage (a host move) — keep
  it short and say out loud afterwards that the tier was fully down. No elaborate zero-downtime orchestration.
- **The accepted outage (the owner, 2026-11-18): a k3s-worker-1 reboot.** Every web pod runs on k3s-worker-1
  (monitoring-1 carries the control-plane taint), so its drain takes every country's site down for ~2 minutes;
  the owner accepted that outage and declined adding a second node to avoid it. Since fleetkit v0.6.0 (the owner,
  2026-12-30: "i want the web app to allow it") the movies profile accepts it by default: `infra/bin/rolling-reboot`
  plans k3s-worker-1 as ACCEPTED OUTAGE, no flag (`--yes --only k3s-worker-1`, or in a whole-fleet run). Never pass
  `--accept-outage`, which takes every host's outage, unless another host's is meant; say afterwards that the web
  tier was down (WebCountryDown pages for it).
- This is about lifecycle only. Destructive data ops (dropping a collection, truncating, deleting a branch you
  didn't create or one not merged) still need explicit confirmation.
- Ops entry points: Grafana <https://grafana.kinowo.net> (dashboards in
  `infra/nix/files/monitoring/grafana/dashboards/apps/`); secrets via the Touch ID vault —
  `secrets run movies <KEY> -- <command>`, never a `.env.local`.
