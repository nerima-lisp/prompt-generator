#!/bin/sh
set -eu
program=$(nix build .#default --no-link --print-out-paths)/bin/prompt-generator
exec python3 -I t/quality/performance/measure.py "$program"
