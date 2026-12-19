#!/bin/sh
set -eu
cd "$(dirname "$0")/accuracy"
PYTHONDONTWRITEBYTECODE=1 python3 test_evaluate.py
printf '{}\n' | PYTHONDONTWRITEBYTECODE=1 python3 evaluate.py
