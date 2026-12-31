#!/usr/bin/env bash
# sbt-sources-key.sh: one source set, one hash, whichever job computes it -- so a convergence leg can name the exact
# entry Main's e2e job saved for the same commit. The hash follows a source the set names and ignores one it does not.
set -euo pipefail

script="$(cd "$(dirname "$0")" && pwd)/sbt-sources-key.sh"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
fails=0
check() { if [ "$2" = "$3" ]; then echo "ok   $1"; else echo "FAIL $1: expected '$3', got '$2'"; fails=$((fails + 1)); fi; }

. "$(cd "$(dirname "$0")/../.." && pwd)/scripts/scratch-git.sh"
scratch_repo "$work/repo"
mkdir -p "$work/repo/common/src/main/scala" "$work/repo/worker/src/fixtures/scala" "$work/repo/web/src/main/resources"
echo 'object A' > "$work/repo/common/src/main/scala/A.scala"
echo 'object F' > "$work/repo/worker/src/fixtures/scala/F.scala"
echo 'a' > "$work/repo/web/src/main/resources/a.css"
echo 'x' > "$work/repo/README"
echo 'lazy val root = project' > "$work/repo/build.sbt"
scratch_git "$work/repo" add -A
key() { (cd "$work/repo" && "$script" "$1"); }

e2e=$(key e2e) convergence=$(key convergence) precheck=$(key precheck)
check "a hash, of sha256's length" "${#e2e}" 64
check "the same tree hashes the same" "$(key e2e)" "$e2e"
check "two sets are two keys" "$([ "$e2e" != "$convergence" ] && echo distinct)" distinct

mkdir -p "$work/repo/worker/src/it/scala" "$work/repo/web/src/page/scala"
echo 'object I' > "$work/repo/worker/src/it/scala/I.scala" && scratch_git "$work/repo" add -A
check "an it source moves the precheck key: a landing check compiles every it suite" \
  "$([ "$(key precheck)" != "$precheck" ] && echo moved)" moved
check "...and neither the e2e nor the convergence key" "$(key e2e) $(key convergence)" "$e2e $convergence"
precheck=$(key precheck)
echo 'object P' > "$work/repo/web/src/page/scala/P.scala" && scratch_git "$work/repo" add -A
check "a page source moves the precheck key" "$([ "$(key precheck)" != "$precheck" ] && echo moved)" moved
check "...and neither the e2e nor the convergence key" "$(key e2e) $(key convergence)" "$e2e $convergence"

echo y > "$work/repo/README" && scratch_git "$work/repo" add README
check "a file neither set names moves neither key" "$(key e2e) $(key convergence)" "$e2e $convergence"

echo 'object G' > "$work/repo/worker/src/fixtures/scala/F.scala" && scratch_git "$work/repo" add -A
check "a fixtures source moves both keys: the e2e job compiles worker's fixtures too" \
  "$([ "$(key convergence)" != "$convergence" ] && [ "$(key e2e)" != "$e2e" ] && echo moved)" moved
e2e=$(key e2e) convergence=$(key convergence)

echo 'b' > "$work/repo/web/src/main/resources/a.css" && scratch_git "$work/repo" add -A
check "a web resource moves the e2e key" "$([ "$(key e2e)" != "$e2e" ] && echo moved)" moved
check "...and not the convergence key, which does not name it" "$(key convergence)" "$convergence"

echo 'object B' > "$work/repo/common/src/main/scala/A.scala" && scratch_git "$work/repo" add -A
e2e2=$(key e2e)
check "a main source moves both keys" "$([ "$e2e2" != "$e2e" ] && [ "$(key convergence)" != "$convergence" ] && echo moved)" moved

# The sets the rows and the shared family key by: each moves on what its job compiles, and on nothing it does not.
mkdir -p "$work/repo/e2e/src/test/scala"
keys() { for name in unit it android-ls page full; do echo "$name=$(key "$name")"; done; }
moved() { comm -13 <(sort <<< "$1") <(sort <<< "$2") | sed 's/=.*//' | tr '\n' ' '; }
before=$(keys)
echo 'object I2' > "$work/repo/worker/src/it/scala/I.scala" && scratch_git "$work/repo" add -A
after=$(keys)
check "an it source moves the it and the full key" "$(moved "$before" "$after")" "full it "
before=$after
echo 'object P2' > "$work/repo/web/src/page/scala/P.scala" && scratch_git "$work/repo" add -A
after=$(keys)
check "a page source moves the android-ls, page and full keys" "$(moved "$before" "$after")" "android-ls full page "
before=$after
echo 'object E' > "$work/repo/e2e/src/test/scala/E.scala" && scratch_git "$work/repo" add -A
after=$(keys)
check "an e2e test moves every key but the page one, whose job never compiles it" "$(moved "$before" "$after")" "android-ls full it unit "
before=$after
echo 'object A2' > "$work/repo/common/src/main/scala/A.scala" && scratch_git "$work/repo" add -A
check "a main source moves every key" "$(moved "$before" "$(keys)")" "android-ls full it page unit "

code=0; (cd "$work/repo" && "$script" nope > /dev/null 2>&1) || code=$?
check "an unknown set is an error, never an empty key" "$code" 2

[ "$fails" = 0 ] || { echo "$fails failure(s)"; exit 1; }
