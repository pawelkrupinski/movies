#!/usr/bin/env bash
# Self-test for scripts/hooks/commit-msg: a known trailer key outside the message's final block is refused at commit time,
# naming its line and the fixed shape; a placed block, an unknown `Foo:` in the body and a trailer-less message are accepted.
set -uo pipefail
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
# shellcheck source=scripts/scratch-git.sh
. "$REPO_ROOT/scripts/scratch-git.sh"

testroot="$(cd "$(mktemp -d)" && pwd -P)"; trap 'rm -rf "$testroot"' EXIT
fails=0
check() { # <what> <expected> <actual>
  if [ "$2" = "$3" ]; then printf '  \033[32m✓\033[0m %s\n' "$1"
  else printf '  \033[31m✗\033[0m %s\n      expected: %s\n      actual:   %s\n' "$1" "$2" "$3"; fails=$((fails + 1)); fi
}

repo="$testroot/repo"
scratch_repo "$repo" -b main
mkdir -p "$repo/scripts/hooks"
cp "$REPO_ROOT/scripts/hooks/commit-msg" "$repo/scripts/hooks/"
ln -s "$REPO_ROOT/scripts/ci" "$repo/scripts/ci"
ln -s "$REPO_ROOT/scripts/lib" "$repo/scripts/lib"
printf 'scripts/\n' >> "$repo/.git/info/exclude"
scratch_git "$repo" config core.hooksPath scripts/hooks
echo a > "$repo/a.txt"; scratch_git "$repo" add a.txt

# commit <message>: the exit status of `git commit -m`, its stderr in $testroot/err
commit() { echo x >> "$repo/a.txt"; scratch_git "$repo" commit -qam "$1" 2> "$testroot/err"; echo $?; }
subject() { scratch_git "$repo" log -1 --format=%s; }
CO='Co-Authored-By: A <a@b.c>'

check "a message with no trailers is accepted" 0 "$(commit "plain change")"
check "a correct final block is accepted" 0 "$(commit "$(printf 'with design\n\nwhy\n\nDesign: reason\n%s' "$CO")")"
check "an unknown Foo: in the body is ignored" 0 "$(commit "$(printf 'foo\n\nFoo: bar\n\n%s' "$CO")")"

before="$(subject)"
check "a Design: parted from Co-Authored-By by a blank line is refused" 1 "$(commit "$(printf 'misplaced\n\nDesign: reason\n\n%s' "$CO")")"
check "...naming its line" 1 "$(grep -c 'found `Design: reason` on line 3' "$testroot/err")"
check "...and showing the fixed shape" 1 "$(grep -c 'Fixed shape' "$testroot/err")"
check "...and the commit was not made" "$before" "$(subject)"
check "a Coupling: in the body is refused" 1 "$(commit "$(printf 'body\n\nCoupling: x\nmore prose\n\n%s' "$CO")")"
check "a plain re-commit with the block fixed is accepted" 0 "$(commit "$(printf 'fixed\n\nwhy\n\nDesign: reason\n%s' "$CO")")"

[ "$fails" = 0 ] || { echo "$fails failed"; exit 1; }
echo "commit-msg: all passed"
