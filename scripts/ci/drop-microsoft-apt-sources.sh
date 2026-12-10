#!/usr/bin/env bash
# Purpose: Drop the GitHub-hosted Ubuntu runner's packages.microsoft.com apt sources before an `apt-get update`
# Drop the GitHub-hosted Ubuntu runner's packages.microsoft.com apt sources before an
# `apt-get update`. Usage: scripts/ci/drop-microsoft-apt-sources.sh
#
# The runner image ships them for azure-cli, powershell, ...; nothing this repo installs
# comes from there. One 403 from that repository fails the whole `apt-get update` and the
# job with it (run 36104133560, a page-test shard, 2026-09-25: "packages.microsoft.com ...
# InRelease 403 Forbidden"). Dropping them leaves only the Ubuntu mirrors apt needs.
#
# Only Microsoft's own entries go: a line of a one-line `.list`, a stanza of a deb822 `.sources`. A file is removed
# only when nothing else is left in it. Removing every file that MENTIONED Microsoft took Ubuntu's archive with it on
# runner image 20261101.64 (Main #2149): `apt-get update` then fetched nothing, and every package Playwright installs
# was "Unable to locate". So the script also fails, by name, when no apt source is left at all, saying what each
# sources file read as (unreadable, or its bytes and entries): Main #3270 found the image's ubuntu.sources holding no
# source in one job of many on one image, and its failure could not say whether the file was empty or unreadable.
# Main #3492 (image 20261207.23.1) answered it: the image shipped ubuntu.sources EMPTY (0 bytes), before any step of
# ours touched apt. Ubuntu's archive is the same for every Ubuntu host, so with no source left on one the script writes
# it back -- the release's own suites (os-release's VERSION_CODENAME) from archive.ubuntu.com, signed by the archive
# keyring -- and warns, naming what the image shipped. Only a host it cannot rebuild for (not Ubuntu, no codename, no
# keyring) still fails.
#
# Env: APT_SOURCES_DIR (default /etc/apt/sources.list.d), APT_SOURCES_LIST (default /etc/apt/sources.list),
# APT_SOURCES_SUDO (default sudo; empty runs without), APT_OS_RELEASE (default /etc/os-release), APT_UBUNTU_KEYRING
# (default /usr/share/keyrings/ubuntu-archive-keyring.gpg). Tested by scripts/ci/drop-microsoft-apt-sources-test.sh.
set -euo pipefail

dir="${APT_SOURCES_DIR:-/etc/apt/sources.list.d}"
main_list="${APT_SOURCES_LIST:-/etc/apt/sources.list}"
as_root=${APT_SOURCES_SUDO-sudo}
os_release="${APT_OS_RELEASE:-/etc/os-release}"
keyring="${APT_UBUNTU_KEYRING:-/usr/share/keyrings/ubuntu-archive-keyring.gpg}"
microsoft='packages\.microsoft\.com'

# What a sources file still says once comments and blank lines are set aside.
entries() { grep -v -E '^[[:space:]]*(#|$)' "$1" || true; }

# A second call in the same job, or an image without Microsoft's sources, finds nothing to drop: not a failure.
shopt -s nullglob
for file in "$dir"/*.list "$dir"/*.sources; do
  grep -q -E "$microsoft" "$file" || continue
  kept="$(mktemp)"
  case "$file" in
    *.list)    grep -v -E "$microsoft" "$file" > "$kept" || true ;;
    # deb822: a stanza is a paragraph; drop the ones naming Microsoft, keep the rest as they were.
    *.sources) awk -v RS= -v ORS='\n\n' -v pattern="$microsoft" '$0 !~ pattern' "$file" > "$kept" ;;
  esac
  if [ -n "$(entries "$kept")" ]; then
    $as_root cp "$kept" "$file"
    echo "drop-microsoft-apt-sources: dropped Microsoft's entries from $file, kept the rest"
  else
    $as_root rm -f "$file"
    echo "drop-microsoft-apt-sources: removed $file (Microsoft's only)"
  fi
  rm -f "$kept"
done

left=""
for file in "$main_list" "$dir"/*.list "$dir"/*.sources; do
  [ -f "$file" ] && [ -n "$(entries "$file")" ] && left="$left $file"
done
# What a sources file read as, for the failure: a read error is not an empty file (Main #3270 named only the file).
read_as() {
  if [ ! -r "$1" ]; then echo "$(basename "$1") (unreadable)"; return; fi
  echo "$(basename "$1") ($(wc -c < "$1" | tr -d ' ') bytes, $(entries "$1" | wc -l | tr -d ' ') entries)" \
    | sed 's/, 0 entries)/, no entries)/'
}
# Every sources file there is, each as it read.
seen_sources() {
  local file seen=""
  for file in "$main_list" "$dir"/*; do [ -e "$file" ] && seen="$seen $(read_as "$file");"; done
  echo "$seen"
}
# Ubuntu's archive for this host's release, as a deb822 stanza; nothing when the host is no Ubuntu it can name.
ubuntu_archive() {
  local id codename
  id="$(sed -n 's/^ID=//p' "$os_release" 2>/dev/null | tr -d '"')"
  codename="$(sed -n 's/^VERSION_CODENAME=//p' "$os_release" 2>/dev/null | tr -d '"')"
  [ "$id" = ubuntu ] && [ -n "$codename" ] && [ -f "$keyring" ] || return 0
  printf 'Types: deb\nURIs: http://archive.ubuntu.com/ubuntu/\nSuites: %s %s-updates %s-backports %s-security\n' \
    "$codename" "$codename" "$codename" "$codename"
  printf 'Components: main restricted universe multiverse\nSigned-By: %s\n' "$keyring"
}
# No source left: Ubuntu's archive written back, or the failure by name where it cannot be.
restore_or_fail() {
  local seen archive
  seen="$(seen_sources)"
  archive="$(ubuntu_archive)"
  if [ -z "$archive" ]; then
    echo "::error::no apt source is left in $main_list or $dir: apt-get update would fetch nothing and every install" \
         "fail \"Unable to locate package\" (the runner image's sources:${seen:- none})" >&2
    exit 1
  fi
  printf '%s\n' "$archive" | $as_root tee "$dir/ubuntu.sources" > /dev/null
  echo "::warning::no apt source was left in $main_list or $dir (the runner image's sources:${seen:- none});" \
       "wrote Ubuntu's archive back to $dir/ubuntu.sources" >&2
}
[ -n "$left" ] || restore_or_fail
