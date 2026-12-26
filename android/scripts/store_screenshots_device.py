"""The Android store-screenshot driver's DEVICES (android/scripts/store_screenshots.py): adb pinned to one emulator by
serial, booting the AVD (alone, or as a pool of read-only clones on ports 5554, 5556, …), reviving one that was
closed mid-run, installing the app, and shutting down exactly the emulators this run booted."""
from __future__ import annotations

import contextlib
import dataclasses
import os
from dataclasses import dataclass, field
from typing import Generator, List, Mapping, Optional

from seams.tool_files import Files
from mobile.store_screenshots_common import Died, Output, naps, png_size, play_safe_width
from tool_process import Command, Runner

PKG = "net.pawel.kinowo"
ACT = "pl.kinowo.MainActivity"
# what the AVD is made of, on the Pixel 9 Pro XL whose screen the taps are measured on
# what every emulator runs with, whatever its AVD says: a new AVD has 2 GB and no GPU, and its System UI stops responding
RESOURCES = ("-memory", "6144", "-gpu", "host")
AVD_IMAGE = "system-images;android-36;google_apis;arm64-v8a"


@dataclass
class Rig:
    """What every device call needs: the SDK's tools, the AVD, where adb / gradle / emulator chatter goes (`noise`),
    the runner every command goes through, and the run's own record of the emulators it booted (shut down on exit; a
    reused one is never in it)."""
    env: Mapping[str, str]
    output: Output
    repo_root: str
    noise: str
    runner: Runner
    files: Files
    sdk: str = ""
    avd: str = "kinowo_xl"
    booted: List[str] = field(default_factory=lambda: [])
    pool_apk: str = ""
    pool: bool = False

    @property
    def adb_path(self) -> str:
        return os.path.join(self.sdk, "platform-tools", "adb")

    @property
    def emulator_path(self) -> str:
        return os.path.join(self.sdk, "emulator", "emulator")

    def to(self, output: Output, noise: str) -> "Rig":
        """This rig writing to another output and noise file (a pool worker's), its booted list shared."""
        return dataclasses.replace(self, output=output, noise=noise, booted=self.booted)

    def run(self, argv: List[str], cwd: Optional[str] = None) -> int:
        return self.runner.run(Command(argv, self.env, log=self.noise, append=True, closed_stdin=True, cwd=cwd))

    def note(self, text: str) -> None:
        """`text` appended to the noise file (a command's stderr that is no answer)."""
        self.files.append_text(self.noise, text)

    def exists(self, path: str) -> bool:
        return self.files.is_file(path)

    def stdout_noisy(self, argv: List[str]) -> str:
        """A command's stdout, its stderr to the noise file."""
        done = self.runner.capture(Command(argv, self.env, closed_stdin=True))
        self.note(done.stderr)
        return done.stdout

    def stdout_quiet(self, argv: List[str]) -> str:
        return self.runner.capture(Command(argv, self.env, closed_stdin=True)).stdout

    def screencap(self, argv: List[str], path: str) -> bool:
        """A command's stdout (a PNG) into the file at `path`, its stderr dropped."""
        return self.runner.run(Command(argv, self.env, log=path, stderr_log=os.devnull, closed_stdin=True)) == 0

    @contextlib.contextmanager
    def stage(self) -> Generator[str, None, None]:
        """A scratch directory for one city's raw screens, removed when the capture ends."""
        parent = self.env.get("TMPDIR")
        directory = self.files.new_directory(parent, "tmp") if parent else self.files.make_scratch("tmp")
        try:
            yield directory
        finally:
            self.files.remove_tree(directory)

    def size_of(self, path: str) -> int:
        return self.files.size(path)

    def remove_if_present(self, path: str) -> None:
        self.files.remove(path)

    def avd_exists(self) -> bool:
        listed = self.runner.capture(Command([self.emulator_path, "-list-avds"], self.env)).stdout
        return self.avd in listed.splitlines()

    def require_avd(self) -> None:
        if not self.avd_exists():
            raise self.output.die(f"AVD '{self.avd}' not found. Create it, or pass AVD=<name>:\n"
                                  f"   sdkmanager emulator '{AVD_IMAGE}'\n"
                                  f"   avdmanager create avd -n {self.avd} -k '{AVD_IMAGE}' -d pixel_9_pro_xl")

    def launch(self, *extra: str) -> None:
        """The emulator started in the background, detached, its chatter to the noise file."""
        command = Command([self.emulator_path, "-avd", self.avd, *RESOURCES, *extra], self.env, log=self.noise, append=True,
                          closed_stdin=True, detached=True)
        if self.runner.run(command) != 0:
            raise self.output.die(f"could not start {self.emulator_path}")

    def boot_readonly(self, port: str) -> None:
        """ONE read-only clone on `port`: read-only lets several instances share one AVD image."""
        self.launch("-read-only", "-port", port, "-no-snapshot-load", "-no-boot-anim", "-netdelay", "none",
                    "-netspeed", "full")

    def gradle(self, task: str) -> int:
        android = os.path.join(self.repo_root, "android")
        properties = os.path.join(android, "local.properties")
        if not self.files.is_file(properties):
            self.files.write_text(properties, f"sdk.dir={self.sdk}\n")
        return self.run(["./gradlew", task], cwd=android)

    def end_qemu(self) -> None:
        self.runner.run(Command(["pkill", "-f", f"qemu-system.*{self.avd}"], self.env, log=os.devnull))

    def clear_locks(self) -> None:
        """The AVD's stale locks removed (a read-write instance or a crashed one's lock makes the rest refuse)."""
        for lock in self.files.matching(self.env.get("HOME", ""), f".android/avd/{self.avd}.avd/*.lock"):
            self.files.remove(lock)

    def stop_emulators(self) -> None:
        """Every emulator this run booted asked to exit; one the developer already had running survives."""
        for serial in self.booted:
            Device(self, serial).adb("emu", "kill")


def pool_port(w: int) -> str:
    return str(5554 + 2 * w)


def pool_serial(w: int) -> str:
    return f"emulator-{pool_port(w)}"


class Device:
    """adb aimed at one emulator: `serial`, or adb's sole device when None."""

    def __init__(self, rig: Rig, serial: Optional[str]) -> None:
        self.rig = rig
        self.serial = serial

    def argv(self, *args: str) -> List[str]:
        return [self.rig.adb_path, *(["-s", self.serial] if self.serial else []), *args]

    def adb(self, *args: str) -> int:
        return self.rig.run(self.argv(*args))

    def read(self, *args: str) -> str:
        """adb's stdout, its stderr to the noise file."""
        return self.rig.stdout_noisy(self.argv(*args))

    def must(self, *args: str) -> None:
        """A device step whose failure ends the capture (the shell driver's `set -e`)."""
        if self.adb(*args) != 0:
            raise Died(" ".join(args))

    def tap(self, point: "tuple[int, int]") -> None:
        self.must("shell", "input", "tap", str(point[0]), str(point[1]))

    def type_(self, text: str) -> None:
        """`adb shell input text` types only the first word unless each space is sent as the escape `%s`."""
        self.must("shell", "input", "text", text.replace(" ", "%s"))

    def back(self) -> None:
        self.must("shell", "input", "keyevent", "4")

    def snap(self, path: str) -> bool:
        return self.rig.screencap(self.argv("exec-out", "screencap", "-p"), path)

    def frame_bigger(self, path: str, least: int) -> bool:
        """A screencap taken to `path` that is bigger than `least` bytes (a blank frame compresses tiny)."""
        return self.snap(path) and self.rig.size_of(path) > least

    def forget(self, path: str) -> None:
        self.rig.remove_if_present(path)

    def state(self) -> str:
        return self.rig.stdout_quiet(self.argv("get-state")).strip()

    def boot_completed(self) -> bool:
        return self.rig.stdout_quiet(self.argv("shell", "getprop", "sys.boot_completed")).replace("\r", "").strip() == "1"

    def booted(self) -> bool:
        return self.state() == "device" and self.boot_completed()

    def prepare(self) -> None:
        """A booted system made fit to shoot. No "isn't responding" dialog: on a busy Mac one covers the screens and
        takes the taps. No Private DNS: Android 14's opportunistic Private DNS hangs behind a host VPN, so every lookup fails and the capture
        shoots the app's error state. The emulators boot -read-only, so it is reapplied on every boot."""
        self.adb("shell", "settings", "put", "global", "hide_error_dialogs", "1")
        self.adb("shell", "settings", "put", "global", "private_dns_mode", "off")

    def screen_size(self) -> str:
        """`wm size`'s "Physical size: WIDTHxHEIGHT" as WIDTHxHEIGHT."""
        words = self.read("shell", "wm", "size").replace("\r", "").split()
        return words[-1] if words else ""

    def wait_booted(self, limit: int, step: int, why: str) -> None:
        waited = 0
        while not self.booted():
            naps(self.rig.env, step)
            waited += step
            if waited > limit:
                raise self.rig.output.die(why)

    def ensure_emulator(self) -> None:
        """The sole emulator up (booted if needed, and then shut down on exit), at the size the taps assume."""
        rig = self.rig
        if not self.booted():
            if self.state():
                self.adb("kill-server")
                naps(rig.env, 2)
            rig.require_avd()
            rig.output.step(f"booting {rig.avd}")
            rig.launch("-no-snapshot-load", "-no-boot-anim", "-netdelay", "none", "-netspeed", "full")
            self.wait_booted(240, 3, "emulator didn't finish booting")
            self.prepare()
            rig.booted[:] = [self.read("get-serialno").replace("\r", "").strip()]
            rig.output.done()
        self.adb("shell", "wm", "size", "reset")
        self.adb("shell", "wm", "density", "reset")
        size = self.screen_size()
        if size != "1344x2992":
            rig.output.warn(f"screen is {size}, not 1344×2992 ({rig.avd}) — taps may miss.")

    def ensure_app(self) -> None:
        if self.rig.env.get("BUILD") or PKG not in self.read("shell", "pm", "list", "packages"):
            self.rig.output.step("installing app")
            if self.rig.gradle(":app:installDebug") != 0:
                raise self.rig.output.die("gradle installDebug failed")
            self.rig.output.done()

    def revive(self) -> None:
        """This pool worker's emulator back on its own port if it was closed or killed, the app re-installed (a
        read-only instance boots from the pristine image). Its serial is already in the run's booted list."""
        if self.booted():
            return
        rig = self.rig
        port = (self.serial or "").rsplit("-", 1)[-1]
        rig.output.warn(f"{self.serial} is gone (closed or killed) — bringing it back")
        rig.output.step(f"re-booting {rig.avd} :{port} (read-only)")
        rig.boot_readonly(port)
        self.wait_booted(420, 5, f"{self.serial} never came back after being closed")
        self.prepare()
        self.adb("shell", "wm", "size", "reset")
        rig.output.done()
        if rig.pool_apk:
            rig.output.step(f"re-installing app on {self.serial}")
            if self.adb("install", "-r", rig.pool_apk) != 0:
                raise rig.output.die(f"re-install failed on {self.serial}")
            rig.output.done()

    def in_app(self) -> bool:
        top = [line for line in self.read("shell", "dumpsys", "activity", "activities").splitlines()
               if "topResumedActivity" in line]
        return bool(top) and PKG in top[0]

    def pad_playsafe(self, source: str, out: str) -> None:
        """`source` padded (black) to a width keeping long:short at 1.98:1, written to `out`."""
        size = png_size(self.rig.files, source)
        height = size[1] if size else 0
        self.rig.run(["sips", "--padToHeightWidth", str(height), str(play_safe_width(height)), "--padColor",
                      "000000", source, "--out", out])


def boot_pool(rig: Rig, k: int) -> None:
    """K read-only clones of the AVD on ports 5554, 5556, …, after clearing every emulator and the AVD's stale locks
    (a read-write instance or a crashed one's lock makes the rest refuse), each launch staggered so two do not race
    the multi-instance lock. Each serial is recorded before its boot is waited on, so a die() still shuts it down."""
    rig.require_avd()
    rig.output.step("clearing emulators + locks")
    rig.run([rig.adb_path, "kill-server"])
    rig.end_qemu()
    naps(rig.env, 3)
    rig.clear_locks()
    rig.run([rig.adb_path, "start-server"])
    rig.output.done()
    for w in range(k):
        rig.booted.append(pool_serial(w))
        rig.output.step(f"booting {rig.avd} :{pool_port(w)} (read-only)")
        rig.boot_readonly(pool_port(w))
        naps(rig.env, 25)
        rig.output.done()
    for w in range(k):
        device = Device(rig, pool_serial(w))
        rig.output.step(f"waiting {device.serial}")
        waited = 0
        while not device.boot_completed():
            naps(rig.env, 5)
            waited += 5
            if waited > 420:
                raise rig.output.die(f"{device.serial} didn't finish booting")
        device.prepare()
        device.adb("shell", "wm", "size", "reset")
        rig.output.done()


def build_apk(rig: Rig) -> str:
    """The debug APK built ONCE (one Gradle daemon), for the pool to install on each emulator."""
    rig.output.step("building APK", to_err=True)
    if rig.gradle(":app:assembleDebug") != 0:
        raise rig.output.die("gradle assembleDebug failed")
    apk = os.path.join(rig.repo_root, "android/app/build/outputs/apk/debug/app-debug.apk")
    if not rig.exists(apk):
        raise rig.output.die(f"APK not found at {apk}")
    rig.output.done(to_err=True)
    return apk
