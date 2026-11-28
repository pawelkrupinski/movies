#!/usr/bin/env python3
"""PUBLISH AN ANDROID BUILD AS A ROLLING RELEASE (.github/workflows/android.yml, "Publish rolling APK + AAB release" and
"Publish rolling tune APK release"; `run:` blocks until 2026-11-28): each signed artifact must exist (an unsigned build
will not install, so a missing one fails loudly rather than publish a dud), is copied to $RUNNER_TEMP under its release
name, and scripts/ci/publish-rolling-release.sh upserts the release.

  publish_android_release.py TAG TITLE SOURCE=RELEASE-NAME...      env: NOTES, RUNNER_TEMP, GITHUB_WORKSPACE (+ GH_TOKEN)"""
from __future__ import annotations

import os
import sys
from typing import Callable, List, Mapping, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

HINTS = {".apk": "set KINOWO_RELEASE_KEYSTORE_BASE64 (+ store/key secrets); unsigned builds won't install.",
         ".aab": "the bundleRelease step should have produced it."}


def missing_errors(sources: Sequence[str], exists: Callable[[str], bool]) -> List[str]:
    return [f"::error::Signed {source} not found — {HINTS[os.path.splitext(source)[1]]}"
            for source in sources if not exists(source)]


def publish(argv: Sequence[str], env: Mapping[str, str], exists: Callable[[str], bool],
            copy: Callable[[str, str], None], run: Callable[[List[str]], int], say: Callable[[str], None]) -> int:
    tag, title, pairs = argv[0], argv[1], [pair.split("=", 1) for pair in argv[2:]]
    for error in missing_errors([source for source, _ in pairs], exists):
        say(error)
        return 1
    staged = [os.path.join(env["RUNNER_TEMP"], name) for _, name in pairs]
    for (source, _), target in zip(pairs, staged):
        copy(source, target)
    return run([os.path.join(env["GITHUB_WORKSPACE"], "scripts/ci/publish-rolling-release.sh"), tag, title,
                env["NOTES"], *staged])


def main() -> int:
    """The composition root: the environment, the disk and the upsert script."""
    files = Files.here()
    return publish(sys.argv[1:], ci_machine.environment(), files.is_file,
                   lambda source, target: files.disk.write(files.path(target), files.read_bytes(source)),
                   lambda command: ci_machine.run(command).returncode, print)


if __name__ == "__main__":
    sys.exit(main())
