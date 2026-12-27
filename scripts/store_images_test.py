#!/usr/bin/env python3
"""scripts/store_images.py: which run a capture writes to and when the schedule is due, the boards a run's directory
reads as, the picks refused, the published images replaced, and the page's server over a real socket. The captures, git
and the browser are a recording runner's: no device, store or repository is touched.
Run: python3 scripts/store_images_test.py"""
from __future__ import annotations

import json
import os
import plistlib
import sys
import threading
import unittest
import urllib.error
import urllib.request
from typing import Dict, List, Tuple, cast

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import store_images as tool  # noqa: E402
from mobile import store_edge  # noqa: E402
from mobile.store_images import runs  # noqa: E402
from mobile.store_images.schedule import LABEL, Schedule  # noqa: E402
from mobile.store_images.page_server import Site, serve  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_locks import InMemoryLockTable, Locks  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

ROOT = "/shots"
NOW = 1_800_000_000.0
PLAY, PHONE = "play/en-GB/phone-screenshots", "app-store/en-GB/phone-screenshots"
WORKTREE = "/wt/store-images"


class Runner(RecordingRunner):
    """Every command recorded; `failing` programs exit 1, and worktree-new prints its path."""

    def __init__(self) -> None:
        super().__init__()
        self.commands: List[Command] = []
        self.failing: Tuple[str, ...] = ()

    def code(self, command: Command) -> int:
        self.commands.append(command)
        return 1 if any(word in " ".join(command.argv) for word in self.failing) else 0

    def run(self, command: Command) -> int:
        return self.code(command)

    def capture(self, command: Command) -> Captured:
        code = self.code(command)
        return Captured(code, "" if code else f"{WORKTREE}\n", "no branch" if code else "")

    def lines(self) -> List[str]:
        return [" ".join(command.argv) for command in self.commands]


def picked(board: str, *shots: str) -> Dict[str, object]:
    """The page's pick: each shot `<city slug> <number>`, in click order."""
    named = [shot.split() for shot in shots]
    return {"board": board, "shots": [{"set": slug, "name": f"{int(n):03d}.png"} for slug, n in named]}


class PickerCase(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.runner = Runner()
        self.clock = ManualClock(wall=NOW)
        self.said: List[str] = []
        self.captures = InMemoryLockTable()
        for shop in runs.SHOPS.values():
            for n in (1, 2, 3):
                self.image(f"{tool.REPOSITORY}/{shop.listings}/en-GB/graphics/phone-screenshots/{n:03d}.png", f"old {n}")

    def image(self, path: str, text: str) -> None:
        self.files.make_directories(os.path.dirname(path))
        self.files.write_text(path, text)

    def add_set(self, run: str, board: str, slug: str, rank: int, shots: int = 4, finished: bool = True) -> None:
        for n in range(1, shots + 1):
            self.image(f"{ROOT}/{run}/{board}/{slug}/{n:03d}.png", f"{slug} {n}")
        if finished:
            self.files.write_text(f"{ROOT}/{run}/{board}/{slug}/set.json", json.dumps(
                {"city": slug.title(), "slug": slug, "films": 90 - rank, "rank": rank}))

    def picker(self, only: str = "", countries: str = "") -> tool.Picker:
        host = tool.Machine({"STORE_IMAGES": ROOT, "HOME": "/home"}, tool.REPOSITORY, self.files, self.runner, self.clock,
                            Locks(self.captures))
        return tool.Picker(host, tool.Options(10, only, countries, 0, False), self.said.append)

    def shown(self, run: str) -> List[runs.Board]:
        return runs.boards(self.files, f"{ROOT}/{run}", tool.REPOSITORY)


class ShootTest(PickerCase):
    def test_both_drivers_shoot_ten_sets_of_every_listing_under_the_governor(self) -> None:
        self.assertEqual(0, self.picker().shoot())
        self.assertEqual(["ios/scripts/store_screenshots.py --all-top 10", "android/scripts/store_screenshots.py --all-top 10"],
                         [" ".join(c.argv[-3:]) for c in self.runner.commands])
        run = self.picker().newest()[0][0]
        for command, shop in zip(self.runner.commands, ("app-store", "play")):
            self.assertEqual("scripts/gov-run", command.argv[0])
            self.assertEqual(("uk", "1", f"{ROOT}/{run}/{shop}"),
                             (command.env["COUNTRIES"], command.env["NO_OPEN"], command.env["STORE_SETS"]))

    def test_a_failed_capture_leaves_the_run_unfinished_and_the_next_one_goes_on_with_it(self) -> None:
        self.add_set("2027-01-02", PLAY, "leeds", 1)
        self.runner.failing = ("android/scripts",)
        self.assertEqual(1, self.picker().shoot())
        self.assertIn("Google Play: the capture failed", self.said[-1])
        self.assertEqual((["2027-01-02"], None), self.picker().newest())
        self.runner.failing = ()
        self.assertEqual(0, self.picker().shoot())
        self.assertEqual((["2027-01-02"], NOW), self.picker().newest())

    def test_one_capture_at_a_time_and_the_next_may_start_once_it_ended(self) -> None:
        release = self.captures.hold(tool.CAPTURE)
        self.assertEqual(1, self.picker().shoot())
        self.assertEqual([], self.runner.commands)
        assert release is not None
        release()
        self.assertEqual(0, self.picker().shoot())
        self.assertFalse(self.captures.busy(tool.CAPTURE))

    def test_only_one_store_does_not_finish_the_run(self) -> None:
        self.assertEqual(0, self.picker(only="play", countries="de").shoot())
        self.assertEqual(["de"], [c.env["COUNTRIES"] for c in self.runner.commands])
        self.assertIsNone(self.picker().newest()[1])

    def test_the_two_newest_runs_are_kept_and_strangers_left_alone(self) -> None:
        for name in ("2026-10-01", "2026-10-15", "2026-10-29", "notes"):
            self.image(f"{ROOT}/{name}/x", "")
        self.picker().prune()
        self.assertEqual(["2026-10-15", "2026-10-29", "notes"], sorted(self.files.list(ROOT)))


class DueTest(PickerCase):
    def test_due_every_two_weeks_or_while_the_newest_run_is_unfinished(self) -> None:
        self.assertTrue(runs.is_due([], None, NOW, 14))
        self.assertTrue(runs.is_due(["2027-01-01"], None, NOW, 14))
        self.assertFalse(runs.is_due(["2027-01-01"], NOW - 14 * runs.DAY + 1, NOW, 14))
        self.assertTrue(runs.is_due(["2027-01-01"], NOW - 14 * runs.DAY, NOW, 14))

    def test_a_night_too_early_shoots_nothing(self) -> None:
        self.picker().finish(f"{ROOT}/2027-01-01")
        self.assertEqual(0, self.picker().due())
        self.assertEqual([], self.runner.commands)

    def test_a_night_during_a_capture_shoots_nothing_and_opens_no_page(self) -> None:
        self.add_set("2027-01-02", PLAY, "leeds", 1)
        self.captures.hold(tool.CAPTURE)
        self.assertEqual(0, self.picker().due())
        self.assertEqual([], self.runner.commands)
        self.assertEqual(["another capture is still running: nothing to do tonight"], self.said)

    def test_the_schedule_is_a_nightly_launchd_agent_with_the_shells_path(self) -> None:
        schedule = Schedule(self.files, lambda argv: self.runner.run(Command(argv, {})), {"HOME": "/home", "PATH": "/p"}, "/r/t.sh")
        self.assertEqual(0, schedule.install())
        agent = plistlib.loads(self.files.read_bytes(schedule.agent))
        self.assertEqual((["/bin/sh", "/r/t.sh", "due"], {"PATH": "/p"}, {"Hour": 3, "Minute": 0}),
                         (agent["ProgramArguments"], agent["EnvironmentVariables"], agent["StartCalendarInterval"]))
        self.assertIn("launchctl bootstrap", self.runner.lines()[-1])
        schedule.remove()
        self.assertFalse(self.files.exists(schedule.agent))
        self.assertIn(LABEL, self.runner.lines()[-1])


class BoardsTest(PickerCase):
    def test_a_board_holds_the_published_images_and_the_finished_sets_by_rank(self) -> None:
        self.add_set("2027-01-01", PLAY, "york", 2)
        self.add_set("2027-01-01", PLAY, "leeds", 1)
        self.add_set("2027-01-01", PLAY, "half", 3, finished=False)
        board = next(b for b in self.shown("2027-01-01") if b.key == PLAY)
        self.assertEqual(["Leeds", "York"], [one.city for one in board.sets])
        self.assertEqual(("001.png", "002.png", "003.png"), board.current)
        self.assertEqual({"app-store/en-GB/phone-screenshots", "app-store/en-GB/tablet-screenshots", PLAY},
                         {b.key for b in self.shown("2027-01-01")})

    def test_every_image_the_page_shows_is_served_and_nothing_else(self) -> None:
        self.add_set("2027-01-01", PLAY, "leeds", 1)
        shown = self.shown("2027-01-01")
        served = runs.images(shown, f"{ROOT}/2027-01-01", tool.REPOSITORY)
        asked: List[str] = []
        for board in runs.as_json(shown):
            asked += cast(List[str], board["current"])
            for one in cast(List[Dict[str, List[Dict[str, str]]]], board["sets"]):
                asked += [shot["url"] for shot in one["shots"]]
        self.assertEqual(set(asked), set(served))
        self.assertTrue(all(self.files.is_file(path) for path in served.values()))


class PickTest(PickerCase):
    def setUp(self) -> None:
        super().setUp()
        self.add_set("2027-01-01", PLAY, "leeds", 1)
        self.add_set("2027-01-01", PLAY, "bath", 3)
        self.add_set("2027-01-01", PHONE, "york", 1, shots=5)
        self.run_dir = f"{ROOT}/2027-01-01"

    def apply(self, *picks: Dict[str, object]) -> Tuple[int, Dict[str, object]]:
        status, answer = self.picker().applied(self.shown("2027-01-01"), self.run_dir, list(picks))
        return status, cast(Dict[str, object], answer)

    def published(self, shop: str) -> List[str]:
        folder = f"{WORKTREE}/{runs.SHOPS[shop].listings}/en-GB/graphics/phone-screenshots"
        return [self.files.read_text(f"{folder}/{name}") for name in sorted(self.files.list(folder))]

    def test_a_pick_across_cities_replaces_the_images_in_click_order_and_is_committed_in_a_worktree_of_its_own(self) -> None:
        for n in (1, 2, 3, 4, 5):
            self.image(f"{WORKTREE}/{runs.SHOPS['play'].listings}/en-GB/graphics/phone-screenshots/{n:03d}.png", "old")
        status, answer = self.apply(picked(PLAY, "leeds 4", "bath 2", "leeds 1"))
        self.assertEqual(200, status, answer)
        self.assertEqual(["leeds 4", "bath 2", "leeds 1"], self.published("play"))
        lines = self.runner.lines()
        self.assertTrue(lines[0].startswith("scripts/worktree-new store-images-"))
        self.assertEqual("python3 -B android/scripts/store_graphics.py en-GB", lines[1])
        self.assertTrue(lines[2].startswith("git add -- ") and "feature-graphic" in lines[2])
        self.assertIn("Google Play en-GB Phone: 3 images, Leeds, Bath", lines[3])
        self.assertEqual({WORKTREE}, {str(c.cwd) for c in self.runner.commands[1:]})
        self.assertEqual("old 1", self.files.read_text(
            f"{tool.REPOSITORY}/{runs.SHOPS['play'].listings}/en-GB/graphics/phone-screenshots/001.png"))

    def test_nothing_is_published_only_the_commands_are_named(self) -> None:
        _, answer = self.apply(picked(PLAY, "leeds 1"), picked(PHONE, "york 1"))
        steps = " ".join(step["command"] for step in cast(List[Dict[str, str]], answer["steps"]))
        for text in ("agentctl land", "publishReleaseListing", "ios/store/listings/en-GB"):
            self.assertIn(text, steps)
        self.assertFalse([line for line in self.runner.lines() if "gradlew" in line or "land" in line or "push" in line])

    def test_an_app_store_pick_leaves_the_play_graphic_alone(self) -> None:
        _, answer = self.apply(picked(PHONE, "york 1", "york 2"))
        self.assertFalse([line for line in self.runner.lines() if "store_graphics" in line])
        self.assertNotIn("publishReleaseListing", json.dumps(answer))

    def test_a_pick_of_nothing_unknown_or_too_much_is_refused_before_anything_is_touched(self) -> None:
        self.add_set("2027-01-01", PLAY, "big", 2, shots=9)
        nine = [f"big {n}" for n in range(1, 10)]
        escaping: Dict[str, object] = {"board": PLAY, "shots": [{"set": "leeds", "name": "../../x.png"}]}
        for picks in ([], [picked("play/xx/phone-screenshots", "leeds 1")], [picked(PLAY, "paris 1")], [picked(PLAY)],
                      [escaping], [picked(PLAY, *nine)], [picked(PLAY, "leeds 1", "leeds 1")]):
            with self.subTest(picks=picks):
                self.assertEqual(400, self.apply(*picks)[0])
        self.assertEqual([], self.runner.commands)

    def test_what_failed_is_said_and_the_run_stays_open(self) -> None:
        pick = picked(PLAY, "leeds 1")
        for failing, why in (("worktree-new", "no worktree"), ("store_graphics", "feature graphic"),
                             ("git add", "git add"), ("git commit", "git commit")):
            with self.subTest(failing=failing):
                self.runner.failing = (failing,)
                status, answer = self.apply(pick)
                self.assertEqual(500, status)
                self.assertIn(why, str(answer["error"]))
        self.assertIsNone(self.picker().newest()[1])

    def test_without_sets_there_is_no_page(self) -> None:
        self.files.remove_tree(ROOT)
        self.assertEqual(1, self.picker().pick())
        self.assertIn("no finished sets", self.said[-1])


class ServerTest(unittest.TestCase):
    def test_it_serves_the_page_and_named_images_and_ends_once_a_pick_is_applied(self) -> None:
        asked: List[object] = []

        def apply(request: object) -> Tuple[int, object]:
            asked.append(request)
            return (400, {"error": "no"}) if request == [] else (200, {"steps": []})

        def status(url: str, body: "bytes | None" = None, kind: str = "application/json") -> int:
            try:
                with urllib.request.urlopen(urllib.request.Request(url, body, {"Content-Type": kind})) as answer:
                    return answer.status
            except urllib.error.HTTPError as refused:
                return refused.code

        seen: List[int] = []
        asking: List[threading.Thread] = []

        def visit(address: str) -> None:
            def ask() -> None:
                seen.extend([status(address), status(address + "boards.json"), status(address + "now/a.png"),
                             status(address + "etc/passwd"), status(address + "apply", b"[1]", "text/plain"),
                             status(address + "apply", b"[]"), status(address + "apply", b"[1]")])
            asking.append(threading.Thread(target=ask, daemon=True))
            asking[0].start()

        serve(Site(b"<html>", b"{}", {"/now/a.png": os.path.abspath(__file__)}, apply), 0, visit, hours=0.01)
        asking[0].join(10)  # the server ends with its last answer sent, maybe before that answer is read
        self.assertEqual([200, 200, 200, 404, 404, 400, 200], seen)
        self.assertEqual([[], [1]], asked)


class RequestTest(unittest.TestCase):
    def test_the_backend_is_asked_under_a_name_of_the_tools_own(self) -> None:
        """The site's edge answers urllib's default name with a 403, so every capture would end at the catalog."""
        self.assertEqual(store_edge.USER_AGENT, store_edge.request_for("http://b/x").get_header("User-agent"))


if __name__ == "__main__":
    unittest.main()
