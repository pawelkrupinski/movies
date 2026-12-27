#!/usr/bin/env python3
"""New App Store and Google Play images: ten candidate sets shot for every listing, and a page to pick from.

  scripts/store-images.sh                  # shoot ten sets of everything, then open the page
  scripts/store-images.sh shoot            # only shoot (a rerun keeps the finished sets and fills the gaps)
  scripts/store-images.sh pick             # only the page, over the newest run
  scripts/store-images.sh schedule         # every two weeks at night, on this Mac (a launchd agent); unschedule ends it
  scripts/store-images.sh due              # what the schedule runs nightly: nothing unless two weeks have passed and
                                           # no capture is running

A SET is one city: the screens ios/scripts/store_screenshots.py (iPhone and iPad) or
android/scripts/store_screenshots.py (phone) shoots of it. Each listing gets the ten cities showing the most films in
its country, so the sets lead with different films. Runs live outside the repository, in
~/Library/Application Support/kinowo-store-images/<date>/ (STORE_IMAGES=<dir> to move them); the two newest are kept.

On the page, for each store, language and device you want to change, click images in the order the listing should show
them, from any of the cities ("Use this whole set" takes a city's all at once, "Clear all" starts over). Applying makes a worktree of its own from origin/main, replaces the published images there, redraws the Google Play
feature graphic (it shows the first phone image) and commits. NOTHING IS PUBLISHED: the page then names the commands
that land the commit and send the listings to the stores.

Options: --sets N (10) · --only app-store|play · --countries "uk de" · --port N · --no-open.
Shooting needs Xcode's simulators and the Android emulator, and takes a couple of hours; it waits its turn under
scripts/gov-run. Exit: 0, 1 when a store could not be shot or a pick could not be applied, 2 on bad usage."""
from __future__ import annotations

import argparse
import json
import os
import sys
from dataclasses import dataclass
from typing import Callable, Dict, List, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_clock import Clock, SystemClock  # noqa: E402
from seams.tool_locks import KernelLockFiles, Locks  # noqa: E402
from processes import machine  # noqa: E402
from mobile.store_images import runs  # noqa: E402
from mobile.store_images.page_server import Site, serve  # noqa: E402
from mobile.store_images.schedule import Schedule  # noqa: E402
from mobile.store_screenshots_common import LOCALE_COUNTRY  # noqa: E402
from mobile.store_sets import SETS_ENV  # noqa: E402

REPOSITORY = os.path.dirname(HERE)
PAGE = os.path.join(HERE, "lib/mobile/store_images/picker.html")
EVERY_DAYS = 14
# The lock a capture holds: two at once would fight over the devices and write into one run
CAPTURE = "capture"
KEPT_RUNS = 2
# How long the page waits for a pick before the process ends (`pick` opens it again)
PAGE_HOURS = 72
# Seconds each iOS screen gets to draw: nobody waits for these, and a late poster spoils a set
SETTLE = "12"
# What a capture holds: up to four emulators and the simulators, under the machine's governor
GOVERNED = ["scripts/gov-run", "--job", "store-images", "--mem", "28", "--cores", "6", "--"]


@dataclass(frozen=True)
class Options:
    sets: int
    only: str
    countries: str
    port: int
    open: bool


@dataclass(frozen=True)
class Machine:
    """What the picker does to the machine, one effect a call."""
    env: Mapping[str, str]
    files: Files
    runner: Runner
    clock: Clock
    locks: Locks

    def run(self, argv: Sequence[str], cwd: str = REPOSITORY, **more: str) -> int:
        return self.runner.run(Command(list(argv), {**self.env, **more}, cwd=cwd, closed_stdin=True))

    def answer(self, argv: Sequence[str]) -> Tuple[int, str]:
        done = self.runner.capture(Command(list(argv), self.env, cwd=REPOSITORY))
        return done.code, done.stdout.strip() or done.stderr.strip()

    def date(self, form: str) -> str:
        return machine.local_text(form, self.clock.wall())

    def show(self, address: str) -> None:
        """The page opened, and a notification: a scheduled run ends at night."""
        self.run(["osascript", "-e", 'display notification "Pick the new App Store and Google Play images" '
                                     'with title "Store images are ready"'])
        self.run(["open", address])


def root_of(env: Mapping[str, str]) -> str:
    """Where the runs live."""
    return env.get("STORE_IMAGES") or os.path.join(env.get("HOME", ""), "Library/Application Support/kinowo-store-images")


class Picker:
    def __init__(self, host: Machine, options: Options, say: Callable[[str], None]) -> None:
        self.host, self.options, self.say = host, options, say
        self.root = root_of(host.env)

    # ── shooting ──────────────────────────────────────────────────────────────
    def shoot(self) -> int:
        if not self.host.locks.take(CAPTURE):
            self.say("another capture is still running: wait for it, or stop it first")
            return 1
        try:
            return self.shoot_all()
        finally:
            self.host.locks.give(CAPTURE)

    def shoot_all(self) -> int:
        names, finished = self.newest()
        name = runs.run_to_shoot(names, finished, self.host.date("%Y-%m-%d"))
        run = os.path.join(self.root, name)
        shops = [self.options.only] if self.options.only else list(runs.SHOPS)
        self.say(f"{self.options.sets} sets for {' and '.join(runs.SHOPS[s].title for s in shops)} → {run}")
        failed = [shop for shop in shops if self.shoot_shop(shop, run) != 0]
        for shop in failed:
            self.say(f"{runs.SHOPS[shop].title}: the capture failed; its finished sets are kept, run `shoot` again")
        if not failed and not self.options.only:
            self.finish(run)
        self.prune()
        return 1 if failed else 0

    def shoot_shop(self, shop: str, run: str) -> int:
        about = runs.SHOPS[shop]
        locales = runs.folders(self.host.files, os.path.join(REPOSITORY, about.listings))
        countries = self.options.countries or " ".join(LOCALE_COUNTRY[locale] for locale in locales)
        return self.host.run([*GOVERNED, "python3", "-B", about.driver, "--all-top", str(self.options.sets)],
                             COUNTRIES=countries, NO_OPEN="1", SETTLE=self.host.env.get("SETTLE") or SETTLE, **{SETS_ENV: os.path.join(run, shop)})

    def newest(self) -> Tuple[List[str], "float | None"]:
        names = runs.run_names(self.host.files, self.root)
        return names, runs.finished_at(self.host.files, os.path.join(self.root, names[0])) if names else None

    def finish(self, run: str) -> None:
        self.host.files.make_directories(run)
        self.host.files.write_text(os.path.join(run, runs.RUN_FILE), json.dumps({"finished": self.host.clock.wall()}))

    def prune(self) -> None:
        for name in runs.run_names(self.host.files, self.root)[KEPT_RUNS:]:
            self.host.files.remove_tree(os.path.join(self.root, name))

    # ── picking ───────────────────────────────────────────────────────────────
    def pick(self) -> int:
        names, _ = self.newest()
        run = os.path.join(self.root, *names[:1])
        shown = runs.boards(self.host.files, run, REPOSITORY)
        if not runs.has_sets(shown):
            self.say("no finished sets to pick from: run `scripts/store-images.sh shoot` first")
            return 1
        site = Site(self.host.files.read_bytes(PAGE),
                    json.dumps({"run": os.path.basename(run), "boards": runs.as_json(shown)}).encode(),
                    runs.images(shown, run, REPOSITORY), lambda request: self.applied(shown, run, request))
        serve(site, self.options.port, self.ready, PAGE_HOURS)
        return 0

    def ready(self, address: str) -> None:
        self.say(f"pick at {address}")
        if self.options.open:
            self.host.show(address)

    def applied(self, shown: Sequence[runs.Board], run: str, request: object) -> Tuple[int, object]:
        """The page's answer: the commit made and what to run next, or why there is none."""
        try:
            picks = runs.picks_of(shown, request)
        except ValueError as refused:
            return 400, {"error": str(refused)}
        branch = f"store-images-{self.host.date('%Y%m%d-%H%M%S')}"
        code, answer = self.host.answer(["scripts/worktree-new", branch])
        if code != 0:
            return 500, {"error": f"no worktree: {answer}"}
        worktree = answer.splitlines()[-1]
        failure = self.commit(picks, run, worktree)
        if failure:
            return 500, {"error": f"{failure}; the images are in {worktree}"}
        self.finish(run)
        self.say(f"committed on {branch} in {worktree}")
        return 200, {"worktree": worktree, "steps": next_steps(picks, worktree)}

    def commit(self, picks: Sequence[runs.Pick], run: str, worktree: str) -> str:
        """The picks committed in `worktree`; "" or what failed."""
        changed = runs.publish(self.host.files, picks, run, worktree)
        locales = runs.play_locales(picks)
        if locales and self.host.run(["python3", "-B", "android/scripts/store_graphics.py", *locales], worktree) != 0:
            return "the feature graphic could not be drawn"
        graphics = [os.path.join(runs.SHOPS["play"].listings, locale, "graphics/feature-graphic") for locale in locales]
        if self.host.run(["git", "add", "--", *changed, *graphics], worktree) != 0:
            return "git add failed"
        if self.host.run(["git", "commit", "-q", "-m", runs.commit_message(picks)], worktree) != 0:
            return "git commit failed"
        return ""

    # ── both ──────────────────────────────────────────────────────────────────
    def shoot_and_pick(self) -> int:
        shot = self.shoot()
        return self.pick() or shot

    def due(self) -> int:
        if self.host.locks.busy(CAPTURE):
            self.say("another capture is still running: nothing to do tonight")
            return 0
        names, finished = self.newest()
        if not runs.is_due(names, finished, self.host.clock.wall(), EVERY_DAYS):
            self.say(f"the newest run, {names[0]}, is less than {EVERY_DAYS} days old")
            return 0
        return self.shoot_and_pick()


def next_steps(picks: Sequence[runs.Pick], worktree: str) -> List[Dict[str, str]]:
    """What the owner runs next, each a title and a command (or the folders to upload)."""
    shops = {pick.board.shop for pick in picks}
    steps = [{"title": "Put the images on main", "command": f"cd {worktree} && ~/bin/agentctl land"}]
    if "play" in shops:
        steps.append({"title": "Send the Google Play listing for review",
                      "command": f"cd {worktree}/android && ../scripts/android-signed ./gradlew :app:publishReleaseListing"})
    if "app-store" in shops:
        steps.append({"title": "Upload these in App Store Connect, by hand", "command": "open " + " ".join(
            os.path.join(worktree, pick.board.published) for pick in picks if pick.board.shop == "app-store")})
    return steps


def parsed(argv: Sequence[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("command", nargs="?", default="all",
                        choices=["all", "shoot", "pick", "due", "schedule", "unschedule"])
    parser.add_argument("--sets", type=int, default=10)
    parser.add_argument("--only", choices=list(runs.SHOPS), default="")
    parser.add_argument("--countries", default="")
    parser.add_argument("--port", type=int, default=0)
    parser.add_argument("--no-open", action="store_true")
    return parser.parse_args(argv)


def main(argv: Sequence[str], env: Mapping[str, str]) -> int:
    asked = parsed(argv)
    host = Machine(env, Files.here(), SubprocessRunner(), SystemClock(),
                   Locks(KernelLockFiles.at(root_of(env))))
    options = Options(asked.sets, asked.only, asked.countries, asked.port, not asked.no_open)
    picker = Picker(host, options, lambda text: print(f"store-images: {text}", flush=True))
    schedule = Schedule(host.files, host.run, env, os.path.join(HERE, "store-images.sh"))
    commands: Dict[str, Callable[[], int]] = {
        "all": picker.shoot_and_pick, "shoot": picker.shoot, "pick": picker.pick, "due": picker.due,
        "schedule": schedule.install, "unschedule": schedule.remove}
    return commands[asked.command]()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
