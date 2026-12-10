#!/usr/bin/env bash
# Purpose: A step with its own `timeout-minutes` runs as a process group this script can end
# bounded-step.sh: a step with its own `timeout-minutes` runs as a process group this script can end, so what it leaves
# running when it times out is ended before anything else reads the workspace.
#
# Why: a runner may go on to the next step when a step outlives its `timeout-minutes` while the step's processes run on
# in the job container. Convergence run #1880 (2026-10-26): a fill step's sbt went on compiling past its 5 minutes and
# raced the suite's sbt into one classes directory. scripts/ci/stop-stray-sbt.sh ends stray JVMs; this ends ANY
# process tree a timed-out step left, whatever it runs (a tunnel, a capture, xcodebuild, a python refit).
#
# In a step (the first line of its `run:`; WorkflowPlanSpec holds every step with a `timeout-minutes` to it):
#
#     . scripts/ci/bounded-step.sh
#     <the step's script, unchanged>
#
# Sourced, it first ends what an earlier bounded step left (below), then runs the step's own script file ($0, as the
# runner wrote it) again in a new process group, marked BOUNDED_STEP=<id> in its environment, and records the group
# under $RUNNER_TEMP/bounded-steps/<id>. A step that ENDS -- pass or fail -- removes its record: whatever it started in
# the background on purpose (a tunnel, mongod) is the job's from then on. Only a step still running when the
# runner gave up on it leaves a record behind.
#
#     scripts/ci/bounded-step.sh --reap      # an `if: always()` step after a bounded one, before anything that
#                                            # reads the workspace or saves a cache (post steps run after it)
#
# Ends every recorded group, and every process whose environment carries a recorded id (a daemon that left its
# group, e.g. an sbt server), TERM then KILL after 10 s; prints each one. Exit 0 whether or not there was one; 1 when
# one survived KILL.
#
# The logic is scripts/ci/bounded_step.py (Python, standard library only). THIS FILE IS ITS SHELL STUB, and has to stay shell:
# a step SOURCES it, so it can end the step's own shell with the bounded run's status. Sourced, it replaces the step's shell
# with `bounded_step.py run`, handing it the options this shell had; run as a command (`--reap`) it runs `bounded_step.py reap`.
# Inside the bounded run (BOUNDED_STEP set: the re-run of the step's own script) it does nothing, and the script goes on.

if [ "${BASH_SOURCE[0]}" = "$0" ]; then
  case "${1:-}" in
    --reap) exec python3 -I -B "$(dirname "${BASH_SOURCE[0]}")/bounded_step.py" reap ;;
    *) echo "usage: . scripts/ci/bounded-step.sh (first line of a step) | scripts/ci/bounded-step.sh --reap" >&2; exit 2 ;;
  esac
fi

if [ -z "${BOUNDED_STEP:-}" ]; then
  _bounded_flags=()
  case $- in *e*) _bounded_flags+=(--errexit) ;; esac
  if shopt -qo pipefail; then _bounded_flags+=(--pipefail); fi
  exec python3 -I -B "$(dirname "${BASH_SOURCE[0]}")/bounded_step.py" run ${_bounded_flags[@]+"${_bounded_flags[@]}"} -- "$0" "$@"
fi
