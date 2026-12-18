#!/usr/bin/env python3
"""Unit tests for agent_time.py over a small synthetic session: a tasks directory holding two subagent transcripts, a
background command's log and the session's own transcript -- each second of an agent's time in exactly one bucket.

    python3 scripts/agent_time_test.py
"""
import io
import json
import os
import sys
import tempfile
import unittest
import shutil
from contextlib import redirect_stderr, redirect_stdout

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import agent_time  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

T0 = 1_791_000_000  # an epoch second; every event below is T0 + its offset


def at(offset):
    import datetime
    return datetime.datetime.fromtimestamp(T0 + offset, datetime.timezone.utc).isoformat().replace("+00:00", "Z")


def assistant(offset, *blocks):
    return {"type": "assistant", "agentId": "x", "timestamp": at(offset), "message": {"role": "assistant", "content": list(blocks)}}


def user(offset, content):
    return {"type": "user", "agentId": "x", "timestamp": at(offset), "message": {"role": "user", "content": content}}


def use(tool_id, name, **given):
    return {"type": "tool_use", "id": tool_id, "name": name, "input": given}


def result(tool_id, text=""):
    return {"type": "tool_result", "tool_use_id": tool_id, "content": text}


def notification(task):
    return (f"<task-notification>\n<task-id>{task}</task-id>\n<status>completed</status>\n"
            f"<summary>Background command done</summary>\n</task-notification>")


LAUNCHED = "Command running in background with ID: {}. Output is being written to: /x/tasks/{}.output."

# Agent one: a prompt; 60 s of model; a measurement launched in the background (returns at once); a polling loop on its
# output, 600 s; 30 s of model; an sbt testOnly, 120 s, beside a parallel 10 s Read (counted once, as the sbt run); then
# 400 s of nothing (an idle gap); a slice launched in the background, and the agent waits 900 s for its notification;
# 20 s of model; `git push` (the pre-push hook) 50 s.
AGENT_ONE = [
    user(0, "Measure the change."),
    assistant(60, use("t1", "Bash", command="scripts/identity-measure HEAD", run_in_background=True)),
    user(61, [result("t1", LAUNCHED.format("bmeasure1", "bmeasure1"))]),
    assistant(62, use("t2", "Bash", command="until grep -q LANDABLE /x/tasks/bmeasure1.output; do sleep 30; done")),
    user(662, [result("t2", "LANDABLE")]),
    assistant(692, use("t3", "Bash", command='scripts/sbt-warm "worker/testOnly services.FooSpec"'),
              use("t4", "Read", file_path="/x/y.scala")),
    user(702, [result("t4", "...")]),
    user(812, [result("t3", "[success]")]),
    assistant(1212, use("t5", "Bash", command="scripts/identity-slice de --title x", run_in_background=True)),
    user(1213, [result("t5", LAUNCHED.format("bslice001", "bslice001"))]),
    assistant(1214, {"type": "text", "text": "Waiting for the slice."}),
    user(2114, notification("bslice001")),
    assistant(2134, use("t6", "Bash", command="git push origin HEAD:main")),
    user(2184, [result("t6", "pushed")]),
]
# Agent two waits on a convergence leg the SESSION launched (its transcript is not a subagent's): 300 s polling the log
# the launch writes, then waits on a CI run by id for 200 s.
SESSION = [
    assistant(0, use("s1", "Bash", command="bash /x/scratchpad/legs.sh pl > /x/scratchpad/legs.out 2>&1",
                     description="Run the convergence legs", run_in_background=True)),
    user(1, [result("s1", LAUNCHED.format("blegs0001", "blegs0001"))]),
]
AGENT_TWO = [
    user(0, "Wait for the legs."),
    assistant(5, use("u1", "Bash", command='until grep -q "=== pl exit" /x/scratchpad/legs.out; do sleep 30; done')),
    user(305, [result("u1", "")]),
    assistant(310, use("u2", "Bash", command="while gh run view 38735006233 --json status | grep -q progress; do sleep 20; done")),
    user(510, [result("u2", "")]),
]


class AgentTimeTest(unittest.TestCase):
    def setUp(self):
        self.root = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.root)
        session = os.path.join(self.root, "project", "s1")
        os.makedirs(os.path.join(session, "subagents"))
        self.tasks = os.path.join(self.root, "tasks")
        os.makedirs(self.tasks)
        for name, records in (("aone000000000001", AGENT_ONE), ("atwo000000000002", AGENT_TWO)):
            transcript = os.path.join(session, "subagents", f"agent-{name}.jsonl")
            with open(transcript, "w") as f:
                f.writelines(json.dumps(r) + "\n" for r in records)
            os.symlink(transcript, os.path.join(self.tasks, f"{name}.output"))  # as Claude Code links them
        with open(os.path.join(self.root, "project", "s1.jsonl"), "w") as f:
            f.writelines(json.dumps(r) + "\n" for r in SESSION)
        with open(os.path.join(self.tasks, "bmeasure1.output"), "w") as f:
            f.write("identity-measure: LANDABLE\n")  # a background command's log: no transcript
        self.agents = {a.id: a for a in agent_time.load(Files.here(), self.tasks)}

    def test_only_transcripts_are_agents(self):
        self.assertEqual(sorted(self.agents), ["aone000000000001", "atwo000000000002"])

    def test_every_second_in_one_bucket(self):
        one = self.agents["aone000000000001"]
        self.assertEqual(dict(one.buckets), {
            "model": 60 + 1 + 1 + 30 + 1 + 1 + 20,
            "poll: measure": 600,
            "sbt: testOnly": 120,
            "idle gap >3m": 400,
            "bg wait: slice": 900,
            "pre-push (git push)": 50,
        })
        self.assertEqual(sum(one.buckets.values()), one.span)

    def test_waits_on_what_another_transcript_launched(self):
        self.assertEqual(dict(self.agents["atwo000000000002"].buckets),
                         {"model": 10, "poll: local convergence": 300, "poll: CI wait": 200})

    def test_report_totals_and_longest_agents(self):
        out = agent_time.report(list(self.agents.values()), self.tasks)
        self.assertIn("2 agents, 0.7 agent-hours", out)
        self.assertRegex(out, r"bg wait: slice\s+0\.2\s+")
        longest = out.split("longest agents:")[1].strip().splitlines()
        self.assertTrue(longest[0].lstrip().startswith("aone000000000001"))
        self.assertIn("bg wait: slice 15m", longest[0])

    def test_one_agents_slowest_steps_in_order(self):
        out = io.StringIO()
        with redirect_stdout(out):
            self.assertEqual(agent_time.main([self.tasks, "--agent", "aone", "--top", "3"], Files.here(), RecordingRunner(), {}), 0)
        steps = out.getvalue().splitlines()[2:]
        self.assertEqual([s.split()[3] if "poll" not in s else "poll" for s in steps], ["poll", "idle", "bg"])
        self.assertIn("10m", steps[0])

    def test_an_unknown_agent_and_a_missing_directory(self):
        with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
            self.assertEqual(agent_time.main([self.tasks, "--agent", "zzz"], Files.here(), RecordingRunner(), {}), 2)
            self.assertEqual(agent_time.main([os.path.join(self.root, "nowhere")], Files.here(), RecordingRunner(), {}), 2)


class SecondsTest(unittest.TestCase):
    def test_fractions_add_up_and_the_biggest_bucket_comes_first(self):
        seconds = agent_time.Seconds()
        for bucket, gap in (("model", 0.5), ("push", 2.25), ("model", 0.75), ("wait", 1.0)):
            seconds.add(bucket, gap)
        self.assertEqual([("push", 2.25), ("model", 1.25), ("wait", 1.0)], seconds.most_common())
        self.assertEqual([("push", 2.25), ("model", 1.25)], seconds.most_common(2))
        self.assertEqual(4.5, sum(seconds.values()))


class CiWaitTest(unittest.TestCase):
    def test_a_ci_wait_is_a_ci_wait(self):
        launches = agent_time.Launches()
        command = "cd /w && scripts/ci-wait --workflow main.yml --sha HEAD --or-later"
        self.assertEqual(agent_time.bash_bucket(command, launches), "poll: CI wait")
        self.assertEqual(agent_time.launch_kind(command), "CI wait")


class WaitForTest(unittest.TestCase):
    def bucket(self, command, launches=None):
        return agent_time.bash_bucket(command, launches or agent_time.Launches())

    def test_wait_for_is_a_poll_classified_by_its_file_and_pattern(self):
        w = "cd /w/movies-x && scripts/wait-for "
        self.assertEqual(self.bucket(w + 'target/margin/measureA.log "LANDABLE|NOT LANDABLE|error|die" --timeout 5400'),
                         "poll: measure")
        self.assertEqual(self.bucket(w + 'target/run.log "LANDABLE" --timeout 9'), "poll: measure")
        self.assertEqual(self.bucket(w + 'target/testUnit.log "^exit " --timeout 3000'), "poll: sbt suite")
        self.assertEqual(self.bucket(w + 'target/itAll.log "^exit "'), "poll: sbt suite")
        self.assertEqual(self.bucket(w + 'target/slice-de.log "done"'), "poll: slice")
        self.assertEqual(self.bucket(w + 'target/convergence-pl.log "exit"'), "poll: local convergence")
        self.assertEqual(self.bucket("wait-for target/x.log done"), "poll: other")

    def test_wait_for_on_a_task_output_is_the_launching_commands_kind(self):
        launches = agent_time.Launches()
        launches.add("bi9v0hkx2", "scripts/identity-slice de --title x")
        command = "scripts/wait-for /private/tmp/c/s/tasks/bi9v0hkx2.output done --timeout 60"
        self.assertEqual(self.bucket(command, launches), "poll: slice")

    def test_a_relative_and_an_absolute_path_name_the_same_file(self):
        launches = agent_time.Launches()
        launches.add("b1", "cd /w/movies-x && scripts/identity-measure HEAD > target/out/m.log 2>&1")
        # waited absolute
        self.assertEqual(self.bucket("scripts/wait-for /w/movies-x/target/out/m.log done", launches), "poll: measure")
        # launched absolute, waited relative after a cd
        launches = agent_time.Launches()
        launches.add("b2", "scripts/identity-slice de > /w/movies-y/target/out/s.log")
        self.assertEqual(self.bucket("cd /w/movies-y && scripts/wait-for target/out/s.log done", launches), "poll: slice")
        # launched relative with no cd, waited absolute: matched by tail
        launches = agent_time.Launches()
        launches.add("b3", "scripts/identity-slice de > target/out/t.log")
        self.assertEqual(self.bucket("scripts/wait-for /w/z/target/out/t.log done", launches), "poll: slice")

    def test_the_same_relative_name_in_another_worktree_is_not_a_match(self):
        launches = agent_time.Launches()
        launches.add("b1", "cd /w/movies-x && scripts/identity-measure HEAD > target/out/m.log")
        self.assertEqual(self.bucket("cd /w/movies-y && scripts/wait-for target/out/m.log done", launches), "poll: other")
        self.assertEqual(self.bucket("scripts/wait-for /w/movies-y/target/out/m.log done", launches), "poll: other")


class BackgroundLaunchKindTest(unittest.TestCase):
    """2026-12-09: 38% of a month's agent-hours read `bg wait: other` / `poll: other`; a wait is named by the command
    that started the background task, and what stays unnamed shows its first word."""

    def test_launch_commands_are_named(self):
        for command, kind in (("bash /s/history-watch.sh abc", "land"), ("~/bin/agentctl land", "land"),
                              ("cd /w && scripts/sbt-warm testOnly x.Spec", "sbt suite"), ("scripts/identity-measure --base a", "measure"),
                              ("scripts/identity-ci-run --recording 1 -- 'x'", "measure"),
                              ("scripts/run-script-tests --changed origin/main", "script tests"),
                              ("scripts/gov-run --job j --mem 8 -- python3 x.py", "gov-run"),
                              ("scripts/gov-run --job j -- scripts/sbt-warm compile", "sbt suite"),
                              ("scripts/wait-for /s/x.log --contains y", "wait-for"), ("scripts/ci-wait 123", "CI wait"),
                              ("gh run watch 1", "CI wait"), ("scripts/coupling-report --out d", "report"),
                              ("scripts/quality-report", "report"), ("scripts/hooks/pre-push --range a..b", "pre-push")):
            self.assertEqual(agent_time.launch_kind(command), kind, command)

    def test_the_rest_is_other_with_its_first_word(self):
        self.assertEqual(agent_time.launch_kind("cd /w && FOO=1 bash /s/tools/thing.sh arg"), "other: thing.sh")
        self.assertEqual(agent_time.launch_kind("scripts/foo.py arg"), "other: foo.py")
        self.assertEqual(agent_time.launch_kind(""), "other: ?")
        self.assertEqual(agent_time.launch_kind("S=/s; for i in $(seq 1 9); do grep -q rc= $S/x.log && break; done"), "other: shell loop")
        self.assertEqual(agent_time.launch_kind("cat > /s/w.sh <<'EOF'\necho hi\nEOF"), "other: file write")

    def test_a_poll_on_an_unnamed_launch_stays_poll_other(self):
        launches = agent_time.Launches()
        launches.add("bx1", "scripts/mystery > /s/m.log")
        self.assertEqual(agent_time.bash_bucket("until grep done /s/m.log; do sleep 5; done", launches), "poll: other: mystery")


class LandAndWhatIfTest(unittest.TestCase):
    """2026-11-19: 39% of a session's agent-hours read `bg wait: other`, most of it `agentctl land` and the waits on
    its log or inbox -- the biggest bucket of a refactoring lane, unnamed. Landing and what-if are buckets of their own."""

    def bucket(self, command, launches=None):
        return agent_time.bash_bucket(command, launches or agent_time.Launches())

    def test_a_land_and_the_waits_on_it_are_land(self):
        self.assertEqual(agent_time.launch_kind("cd /w && ~/bin/agentctl land --until-done > /s/land-b1.log 2>&1"), "land")
        self.assertEqual(agent_time.launch_kind("~/bin/agentctl inbox wait --kinds LANDED,NOT_LANDED --timeout 3600"),
                         "land")
        self.assertEqual(agent_time.launch_kind("bash /s/tools/reland.sh /w/movies-b1 /s/land-b1-r4.log"), "land")
        self.assertEqual(self.bucket('scripts/wait-for /s/land-f3b.log --contains "LANDED" --timeout 60'), "poll: land")
        self.assertEqual(self.bucket("for i in $(seq 1 40); do l=$(~/bin/agentctl status 2>&1 | grep tick); "
                                     "sleep 30; done"), "poll: land")
        self.assertEqual(self.bucket("~/bin/agentctl land --until-done"), "land (foreground)")

    def test_a_what_if_is_what_if(self):
        self.assertEqual(agent_time.launch_kind("scripts/identity-what-if --countries pl,de > /s/whatif1.log 2>&1"),
                         "what-if")
        self.assertEqual(self.bucket("scripts/identity-what-if --countries es"), "what-if (foreground)")
        self.assertEqual(self.bucket("scripts/wait-for /s/whatif-us.log --contains 'final:' --timeout 60"),
                         "poll: what-if")

    def test_since_counts_only_what_came_after(self):
        root = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, root)
        os.makedirs(os.path.join(root, "p", "s", "subagents"))
        tasks = os.path.join(root, "tasks")
        os.makedirs(tasks)
        path = os.path.join(root, "p", "s", "subagents", "agent-aone000000000001.jsonl")
        with open(path, "w") as f:
            f.writelines(json.dumps(r) + "\n" for r in AGENT_ONE)
        os.symlink(path, os.path.join(tasks, "aone000000000001.output"))
        whole = agent_time.load(Files.here(), tasks)[0]
        cut = agent_time.load(Files.here(), tasks, since=agent_time.timestamp(at(2114)))[0]
        self.assertEqual(sum(whole.buckets.values()), 2184)
        self.assertEqual(dict(cut.buckets), {"model": 20, "pre-push (git push)": 50})
        out = io.StringIO()
        with redirect_stdout(out):
            self.assertEqual(agent_time.main([tasks, "--since", at(2114)], Files.here(), RecordingRunner(), {}), 0)
        self.assertIn("1 agents, 0.0 agent-hours", out.getvalue())


class DefaultTasksDirTest(unittest.TestCase):
    def test_the_newest_session_of_the_checkouts_project_is_found_from_git_common_dir(self) -> None:
        class Git(RecordingRunner):
            def captured(self, command: Command) -> Captured:
                return Captured(0, "/Users/x/projects/movies/.git\n", "")

        with tempfile.TemporaryDirectory() as root:
            tasks = os.path.join(root, "-Users-x-projects-movies", "s1", "tasks")
            os.makedirs(tasks)
            self.assertEqual(tasks, agent_time.default_tasks_dir(Files.here(), Git(), {"AGENT_TIME_ROOT": root}))

    def test_a_git_that_fails_leaves_the_working_directory_to_name_the_project(self) -> None:
        class NoGit(RecordingRunner):
            def captured(self, command: Command) -> Captured:
                return Captured(128, "", "not a git repository")

        runner = NoGit()
        self.assertIsNone(agent_time.default_tasks_dir(Files.in_memory(), runner, {"AGENT_TIME_ROOT": "/r"}))
        self.assertEqual("git", runner.commands[0].argv[0])


if __name__ == "__main__":
    unittest.main()
