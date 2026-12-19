#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname "$0")/../.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT HUP INT TERM
program=$(cd "$root" && nix build .#default --no-link --print-out-paths)
"$program/bin/prompt-generator" generate "$root/t/quality/formats/source" "$tmp/output"
python3 -I "$root/t/quality/formats/verify.py" "$tmp/output"
