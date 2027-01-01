#!/usr/bin/env bash
# Purpose: Compile the iOS code the ways CI does and a Mac's `swift test` does not: app target, Mac and Linux packages (mobile-tools' compile-check)
# --app-only, --spm-only or --linux-only runs one. The pre-push hook runs it when a push touches ios/**.
set -euo pipefail
exec "$(dirname "${BASH_SOURCE[0]}")/mobile-tools" compile-check "$@"
