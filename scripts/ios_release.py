#!/usr/bin/env python3
"""Archive, export and upload the iOS app to App Store Connect.

Archive, export and upload the iOS app to App Store Connect.

  scripts/ios-release.sh              # test → archive → export → validate → upload
  scripts/ios-release.sh --no-upload  # stop after validate (dry run)

This lane had no script for three releases running: each one was rebuilt by
hand from a memory note, which is how the ExportOptions plist and the four
signing flags kept having to be rediscovered. `xcodebuild archive` needs manual
signing here — the automatic style picks a development certificate and the
export then fails on a mismatch — and `altool` lives inside the Xcode toolchain
rather than on PATH.

The version comes from `mobile-version.txt` via `mobile-release.sh`; this
script never sets it, so run the bump first and this only builds what is
already committed.

Credentials: the App Store Connect API key from the Touch ID vault — run
`secrets unlock movies` first (scripts/app-store-credentials.sh's load_app_store_credentials, which this runs).
IOS_RELEASE_BUILD_DIR (default ios/build/release) is where every log and the ipa land."""
from __future__ import annotations

import os
import re
import signal
import sys
from types import FrameType
from typing import List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import tool_git  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TEAM_ID = "CQ4YC43YDM"
BUNDLE_ID = "dev.kinowo.Kinowo"
PROFILE = "Kinowo App Store"
# The iOS SDK an app is built against decides how much of the unfolded iPhone Duo's inner display it gets: older than
# 27.0 runs letterboxed in a black frame, 27.0 stops short of the status bar, 27.1 reaches the edges. `SDKROOT =
# iphoneos` means "whatever the selected Xcode ships", so check it rather than trust it.
MIN_IOS_SDK = "27.1"
EXPORT_OPTIONS = f"""<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>method</key><string>app-store-connect</string>
  <key>teamID</key><string>{TEAM_ID}</string>
  <key>signingStyle</key><string>manual</string>
  <key>provisioningProfiles</key>
  <dict><key>{BUNDLE_ID}</key><string>{PROFILE}</string></dict>
  <key>uploadSymbols</key><true/>
  <key>destination</key><string>export</string>
</dict>
</plist>
"""
# The credentials, loaded by the one implementation (app-store-credentials.sh, sourced in a bash of its own): its key
# directory kept past that bash (`trap - EXIT`), this process removing it instead
LOAD_CREDENTIALS = ('. "$1/scripts/log.sh"; . "$1/scripts/app-store-credentials.sh"; load_app_store_credentials; '
                    'trap - EXIT; printf "%s\\n%s\\n%s\\n" "$APP_STORE_KEY_ID" "$APP_STORE_ISSUER_ID" '
                    '"$API_PRIVATE_KEYS_DIR"')


class Died(Exception):
    """A step failed: its message said (log.sh's die), exit 1."""


def say(text: str) -> None:
    print(f"\033[36m▸\033[0m {text}", flush=True)


def ok(text: str) -> None:
    print(f"\033[32m✓\033[0m {text}", flush=True)


def ended(signum: int, _frame: Optional[FrameType]) -> None:
    raise SystemExit(128 + signum)


def version_key(version: str) -> Tuple[int, ...]:
    """`sort -V`'s order for dotted numbers: 27.10 after 27.9."""
    return tuple(int(part) if part.isdigit() else -1 for part in version.split("."))


def run_logged(runner: Runner, env: Mapping[str, str], argv: Sequence[str], log: str, why: str) -> None:
    """The command, stdout and stderr into `log`; Died(`<why> — see <log>`) when it fails."""
    if runner.run(Command(list(argv), env, log=log)) != 0:
        raise Died(f"{why} — see {log}")


def sdk_refusal(code: int, stdout: str) -> Optional[str]:
    """Why the iOS SDK `xcrun --show-sdk-version` answered is refused, None when it is new enough."""
    sdk = stdout.strip()
    if code != 0:
        return "no iOS SDK found — is full Xcode selected?"
    if version_key(sdk) < version_key(MIN_IOS_SDK):
        return (f"iOS SDK {sdk} is older than {MIN_IOS_SDK} — the build would not fill the iPhone Duo screen; select "
                f"Xcode {MIN_IOS_SDK} or newer")
    return None


def check_sdk(runner: Runner, env: Mapping[str, str]) -> None:
    found = runner.capture(Command(["xcrun", "--sdk", "iphoneos", "--show-sdk-version"], env))
    refusal = sdk_refusal(found.code, found.stdout)
    if refusal:
        raise Died(refusal)


def credentials(runner: Runner, env: Mapping[str, str]) -> Tuple[str, str, str]:
    """APP_STORE_KEY_ID, APP_STORE_ISSUER_ID and the key's directory (API_PRIVATE_KEYS_DIR); exit 1 (said by the
    shell's die) on a locked vault."""
    done = runner.capture(Command(["bash", "-c", LOAD_CREDENTIALS, "credentials", REPO_ROOT], env, stderr_through=True))
    values = credential_lines(done.code, done.stdout)
    return values[0], values[1], values[2]


def credential_lines(code: int, stdout: str) -> List[str]:
    """The loader's three lines (key id, issuer id, keys directory); exit with its status (1 for a short answer) when it
    failed or said fewer."""
    values = stdout.split("\n")
    if code != 0 or len(values) < 3:
        raise SystemExit(code or 1)
    return values


def require_clean_tree(git: tool_git.Git, version: str) -> None:
    """The tag this pushes after upload (tag-mobile-release.sh) names HEAD as the commit that produced the build. A
    dirty tree makes that a lie: xcodebuild compiles whatever's on disk (log.sh's require_clean_tree)."""
    if (git.out("status", "--porcelain") or "").strip():
        raise Died(f"working tree has uncommitted changes — commit or stash them first, or the pushed mobile-ios-{version}"
                   " tag won't match what this build actually contains")


def archive_and_export(files: Files, runner: Runner, env: Mapping[str, str], build: str) -> str:
    """The unit tests, the archive and the export: the ipa's path."""
    # The SPM target excludes every SwiftUI file, so this proves the MODEL/parser layer only -- the archive below is
    # what type-checks Views/.
    say("unit tests")
    run_logged(runner, env, ["swift", "test", "--package-path", f"{REPO_ROOT}/ios"], f"{build}/test.log", "swift test failed")
    ok("tests green")
    files.write_text(f"{build}/ExportOptions.plist", EXPORT_OPTIONS)
    say("archive")
    run_logged(runner, env, ["xcodebuild", "archive",
                "-project", f"{REPO_ROOT}/ios/Kinowo.xcodeproj", "-scheme", "Kinowo", "-configuration", "Release",
                "-destination", "generic/platform=iOS", "-archivePath", f"{build}/Kinowo.xcarchive",
                "CODE_SIGN_STYLE=Manual", f"PROVISIONING_PROFILE_SPECIFIER={PROFILE}",
                "CODE_SIGN_IDENTITY=Apple Distribution", f"DEVELOPMENT_TEAM={TEAM_ID}"],
               f"{build}/archive.log", "archive failed")
    ok("archived")
    say("export")
    # Xcode's IPA packaging spawns `rsync` off PATH and expects the system one: a Homebrew rsync 3.x ahead of /usr/bin
    # dies mid-copy, which the export reports only as "exportArchive Copy failed" (the rsync error is in the
    # .xcdistributionlogs). Pin just rsync, so every other tool still resolves as usual.
    system_rsync = f"{build}/system-rsync"
    files.make_directories(system_rsync)
    files.symlink("/usr/bin/rsync", f"{system_rsync}/rsync")
    export_env = {**env, "PATH": f"{system_rsync}:{env.get('PATH', '')}"}
    run_logged(runner, export_env, ["xcodebuild", "-exportArchive", "-archivePath", f"{build}/Kinowo.xcarchive", "-exportOptionsPlist",
                f"{build}/ExportOptions.plist", "-exportPath", f"{build}/export"],
               f"{build}/export.log", "export failed")
    ipa = f"{build}/export/Kinowo.ipa"
    if not files.is_file(ipa):
        raise Died(f"no ipa at {ipa}")
    size = runner.capture(Command(["du", "-h", ipa], env)).stdout.split("\t")[0]
    ok(f"exported {size}")
    return ipa


def build_number(files: Files) -> str:
    text = files.read_text_or(f"{REPO_ROOT}/ios/Kinowo.xcodeproj/project.pbxproj", "", errors="replace")
    found = re.search(r"CURRENT_PROJECT_VERSION = ([0-9]*);", text)
    return found.group(1) if found else ""


def release(files: Files, runner: Runner, env: Mapping[str, str], upload: bool, build: str) -> None:
    check_sdk(runner, env)
    # Before anything expensive: a locked vault should fail now, not after the archive.
    key, issuer, keys = credentials(runner, env)
    env = {**env, "API_PRIVATE_KEYS_DIR": keys}  # every command after reads its key from there, as the shell exported it
    try:
        version = files.read_text(f"{REPO_ROOT}/mobile-version.txt").replace("\n", "")
        say(f"iOS release {version}")
        require_clean_tree(tool_git.Git(runner, env, REPO_ROOT), version)
        files.remove_tree(build)
        files.make_directories(build)
        ipa = archive_and_export(files, runner, env, build)
        # altool ships inside the Xcode toolchain and is not on PATH.
        developer = runner.capture(Command(["xcode-select", "-p"], env)).stdout.strip()
        altool = [f"{developer}/usr/bin/altool"]
        credential = ["-f", ipa, "-t", "ios", "--apiKey", key, "--apiIssuer", issuer]
        say("validate")
        run_logged(runner, env, [*altool, "--validate-app", *credential], f"{build}/validate.log", "validate failed")
        ok("validated")
        if not upload:
            ok("--no-upload: stopping before upload")
            return
        say("upload")
        run_logged(runner, env, [*altool, "--upload-app", *credential], f"{build}/upload.log", "upload failed")
        ok("uploaded")
        # Marks the commit this specific upload was actually built from: force-moved, a later successful upload of
        # the same version superseding whichever commit the tag last pointed to.
        runner.run(Command([f"{REPO_ROOT}/scripts/tag-mobile-release.sh", "ios", version], env))
        # Build processing has taken anywhere from ~1 to ~10 minutes; the build is not in /v1/builds at all until it
        # finishes, so an absent build is not a failure.
        print(f"\nBuild {build_number(files)} is processing. It appears in App Store Connect within ~1-10 min;\n"
              "poll /v1/builds rather than assuming the upload failed.")
    finally:
        files.remove_tree(keys)


def main(argv: List[str], env: Mapping[str, str]) -> int:
    signal.signal(signal.SIGINT, ended)
    signal.signal(signal.SIGTERM, ended)
    build = env.get("IOS_RELEASE_BUILD_DIR") or f"{REPO_ROOT}/ios/build/release"
    try:
        release(Files.here(), SubprocessRunner(), env, argv[:1] != ["--no-upload"], build)
    except Died as e:
        sys.stdout.flush()
        print(f"\033[31m✗\033[0m {e}", file=sys.stderr, flush=True)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
