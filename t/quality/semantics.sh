#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)
package=$(cd "$root" && nix build .#default --no-link --print-out-paths)
exec python3 "$root/t/quality/semantics/check.py" "$package/bin/prompt-generator"
