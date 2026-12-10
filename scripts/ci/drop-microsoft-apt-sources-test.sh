#!/usr/bin/env bash
# drop-microsoft-apt-sources.sh against a sources directory of its own (APT_SOURCES_DIR, APT_SOURCES_LIST), no sudo.
# Run: bash scripts/ci/drop-microsoft-apt-sources-test.sh
set -uo pipefail
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
# shellcheck source=scripts/shell-spec.sh
. "$REPO_ROOT/scripts/shell-spec.sh"

printf '\033[36m▸\033[0m drop-microsoft-apt-sources.sh\n'

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

ubuntu_stanza='Types: deb
URIs: http://azure.archive.ubuntu.com/ubuntu/
Suites: resolute resolute-updates
Components: main universe
Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg'
microsoft_stanza='Types: deb
URIs: https://packages.microsoft.com/ubuntu/26.04/prod
Suites: resolute
Components: main'

# drop: run the script over $work/d and $work/sources.list, on a host it cannot rebuild Ubuntu's archive for unless
# $work/os-release names one; echoes its exit status.
drop() {
  APT_SOURCES_DIR="$work/d" APT_SOURCES_LIST="$work/sources.list" APT_SOURCES_SUDO="" \
    APT_OS_RELEASE="$work/os-release" APT_UBUNTU_KEYRING="$work/keyring.gpg" \
    bash "$REPO_ROOT/scripts/ci/drop-microsoft-apt-sources.sh" > "$work/out" 2>&1
  echo $?
}
fresh() { rm -rf "$work/d" "$work/sources.list" "$work/os-release" "$work/keyring.gpg"; mkdir -p "$work/d"; }
ubuntu_host() { printf 'ID=ubuntu\nVERSION_CODENAME=resolute\n' > "$work/os-release"; : > "$work/keyring.gpg"; }
count() { grep -o "$1" "$2" 2>/dev/null | wc -l | tr -d ' '; }  # count <pattern> <file>: 0 for a file that is gone

# Runner image 20261101.64 (Main #2149): apt-get update fetched nothing -- two bare "Reading package lists..." and no
# Hit/Get line -- and every Playwright dependency was "Unable to locate". A sources file holding Ubuntu's archive beside a
# Microsoft stanza was deleted whole, and Ubuntu's archive with it.
fresh
printf '%s\n\n%s\n' "$ubuntu_stanza" "$microsoft_stanza" > "$work/d/ubuntu.sources"
check "a file holding Ubuntu's archive and Microsoft's keeps Ubuntu's" "0" "$(drop)"
check "...Ubuntu's stanza" "1" "$(count 'archive.ubuntu.com' "$work/d/ubuntu.sources")"
check "...and not Microsoft's" "0" "$(count 'packages.microsoft.com' "$work/d/ubuntu.sources")"

fresh
printf '%s\n' "$ubuntu_stanza" > "$work/d/ubuntu.sources"
echo 'deb [arch=amd64] https://packages.microsoft.com/ubuntu/26.04/prod resolute main' > "$work/d/microsoft-prod.list"
echo 'deb https://packages.microsoft.com/repos/azure-cli/ resolute main  # azure-cli' > "$work/d/azure-cli.list"
check "a Microsoft-only file is removed" "0|absent|absent" \
  "$(drop)|$([ -e "$work/d/microsoft-prod.list" ] && echo present || echo absent)|$([ -e "$work/d/azure-cli.list" ] && echo present || echo absent)"
check "...and Ubuntu's file is left as it was" "$ubuntu_stanza" "$(cat "$work/d/ubuntu.sources")"

fresh
printf 'deb http://archive.ubuntu.com/ubuntu resolute main\ndeb https://packages.microsoft.com/ubuntu/26.04/prod resolute main\n' \
  > "$work/d/mixed.list"
check "a one-line-per-source file loses only Microsoft's line" "0|deb http://archive.ubuntu.com/ubuntu resolute main" \
  "$(drop)|$(cat "$work/d/mixed.list")"

fresh
echo 'deb http://archive.ubuntu.com/ubuntu resolute main' > "$work/sources.list"
check "no Microsoft source at all changes nothing" "0|deb http://archive.ubuntu.com/ubuntu resolute main" \
  "$(drop)|$(cat "$work/sources.list")"

# No source left -- the image shipped none, or dropping Microsoft's took the last -- would only show as every package
# "Unable to locate" in a later install: it fails here, by name.
fresh
echo 'deb https://packages.microsoft.com/ubuntu/26.04/prod resolute main' > "$work/d/microsoft-prod.list"
check "no apt source left fails" "1" "$(drop)"
check "...naming it" "1" "$(count '::error::no apt source is left' "$work/out")"

fresh
check "an empty sources directory and no sources.list fail the same way" "1" "$(drop)"

# Main #3270 (runner image 20261129.15.1): the image's ubuntu.sources was there but read as no source, in one job of
# many on that image, and the failure said only its name. It now says what each file read as: empty, or unreadable
# (a read error was taken for an empty file).
fresh
: > "$work/d/ubuntu.sources"
check "an empty sources file fails" "1" "$(drop)"
check "...saying it is empty" "1" "$(count 'ubuntu.sources (0 bytes, no entries)' "$work/out")"

# Main #3492 (image 20261207.23.1): the image shipped ubuntu.sources empty, before any step touched apt. On an Ubuntu host
# the script writes Ubuntu's archive for the host's release back, and warns instead of failing.
fresh; ubuntu_host
: > "$work/d/ubuntu.sources"
echo 'deb https://packages.microsoft.com/ubuntu/26.04/prod resolute main' > "$work/d/microsoft-prod.list"
check "an Ubuntu host with no source left gets Ubuntu's archive back" "0" "$(drop)"
check "...for its own release, every pocket" "1" \
  "$(count 'Suites: resolute resolute-updates resolute-backports resolute-security' "$work/d/ubuntu.sources")"
check "...from the archive, signed by its keyring" "1|1" \
  "$(count 'URIs: http://archive.ubuntu.com/ubuntu/' "$work/d/ubuntu.sources")|$(count "Signed-By: $work/keyring.gpg" "$work/d/ubuntu.sources")"
check "...warning what the image shipped" "1" "$(count '::warning::.*ubuntu.sources (0 bytes, no entries)' "$work/out")"
check "...and Microsoft's source still gone" "absent" "$([ -e "$work/d/microsoft-prod.list" ] && echo present || echo absent)"

fresh; ubuntu_host; rm "$work/keyring.gpg"
check "an Ubuntu host without the archive keyring still fails" "1" "$(drop)"
fresh; printf 'ID=debian\nVERSION_CODENAME=trixie\n' > "$work/os-release"; : > "$work/keyring.gpg"
check "a host that is not Ubuntu still fails" "1" "$(drop)"

if [ "$(id -u)" != 0 ]; then  # root reads a mode-000 file
  fresh
  printf '%s\n' "$ubuntu_stanza" > "$work/d/ubuntu.sources"
  chmod 000 "$work/d/ubuntu.sources"
  check "an unreadable sources file fails" "1" "$(drop)"
  check "...saying it is unreadable" "1" "$(count 'ubuntu.sources (unreadable)' "$work/out")"
  chmod 644 "$work/d/ubuntu.sources"
fi

spec_summary
