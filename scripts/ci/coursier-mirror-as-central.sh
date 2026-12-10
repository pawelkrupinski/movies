#!/usr/bin/env bash
# Purpose: File what coursier downloaded from Maven Central's Google mirror as Maven Central's own
# Copy what coursier's caches hold from Google's mirror of Maven Central (sbt-mirror-repositories) to where they hold
# Maven Central's. Coursier files a download by its host, so a dependency cache saved after a mirrored run held nothing
# a later run asking Central, or an offline one (jvm-offline-env.sh), would find. The same paths hold the same files.
# scripts/ci/sbt-guard/sbt runs it after each run that asked the mirror (Main #3556).
# Usage: scripts/ci/coursier-mirror-as-central.sh   (COURSIER_CACHE, or ~/.cache/coursier and ~/Library/Caches/Coursier)
# Test: scripts/ci/sbt_guard_test.py.
set -euo pipefail

for dir in "${COURSIER_CACHE:-}" "$HOME/.cache/coursier" "$HOME/Library/Caches/Coursier"; do
  [ -n "$dir" ] && [ -d "$dir" ] || continue
  find "$dir" -type d -path '*/https/maven-central.storage-download.googleapis.com/maven2' | while IFS= read -r mirror; do
    central="${mirror%/maven-central.storage-download.googleapis.com/maven2}/repo1.maven.org/maven2"
    mkdir -p "$central"
    cp -R "$mirror/." "$central/"
    echo "coursier-mirror-as-central: filed $mirror as Maven Central's"
  done
done
