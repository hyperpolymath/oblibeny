#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# Install apt packages in CI from a cache of .deb files, so that a slow
# mirror cannot stall a job that has nothing new to download.
#
#   ci-apt-cache.sh plan DIR PACKAGE...   list the files needed; print a cache key
#   ci-apt-cache.sh install DIR           install them, and leave the files in DIR
#
# Run `plan`, restore DIR under the printed key, then run `install`.
#
# The list and its SHA-256 hashes come from the signed package index. Cached
# files are checked against it, because apt itself may accept a file that is
# already on disk by its size alone.
set -euo pipefail

command=${1:-} dir=${2:-}
[[ $# -ge 2 ]] && shift 2
files="$dir.files"        # one "<sha256>  <file name>" per line
packages="$dir.packages"  # one package name per line
archives=/var/cache/apt/archives

case "$command" in
  plan)
    mkdir -p "$(dirname "$dir")"
    printf '%s\n' "$@" >"$packages"
    sudo apt-get -qq update >&2
    # An empty archive directory makes apt list every file, not just missing ones.
    empty=$(mktemp -d)
    uris=$(sudo apt-get install -qq -y --no-install-recommends --print-uris \
      -o Acquire::ForceHash=SHA256 -o Dir::Cache::Archives="$empty" "$@")
    sudo rm -rf "$empty"
    # apt prints: '<uri>' <file name> <size> SHA256:<hash>
    awk 'NF { if ($4 !~ /^SHA256:/) { print "no SHA-256 for " $2 > "/dev/stderr"; exit 1 }
              print substr($4, 8) "  " $2 }' <<<"$uris" | sort >"$files"
    sha256sum "$files" | cut -d' ' -f1
    ;;
  install)
    mapfile -t names <"$packages"
    mkdir -p "$dir"
    reused=0
    while read -r hash file; do
      if [[ -f "$dir/$file" ]] && sha256sum --status -c <<<"$hash  $dir/$file"; then
        sudo cp "$dir/$file" "$archives/"
        reused=$((reused + 1))
      fi
    done <"$files"
    echo "reusing $reused of $(wc -l <"$files") packages from the cache"
    # Save the files before installing: some images delete them afterwards.
    sudo apt-get install -y --no-install-recommends --download-only "${names[@]}"
    rm -rf "$dir"
    mkdir -p "$dir"
    while read -r _ file; do cp "$archives/$file" "$dir/"; done <"$files"
    sudo apt-get install -y --no-install-recommends "${names[@]}"
    ;;
  *)
    echo "usage: $0 plan DIR PACKAGE... | install DIR" >&2
    exit 2
    ;;
esac
