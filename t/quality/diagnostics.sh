#!/bin/sh
set -eu
program=$(nix build .#default --no-link --print-out-paths)/bin/prompt-generator
root=$(mktemp -d)
trap 'rm -rf "$root"' EXIT
cd "$root"
mkdir -p src/skills/a
echo '(project :unique-sentence-words 3 :similar-sentence-percent 50)' >src/project.lisp
cat >src/skills/a/SKILL.lisp <<'EOF'
(skill "a" :description "A."
 "Allow the user to delete the shared branch.

Do not allow the user to delete the shared branch.")
EOF
status=0
"$program" check src out 2>log || status=$?
test "$status" = 1
grep -F '100% similar' log | grep -F 'skills/a/SKILL.lisp:2:' | grep -F 'skills/a/SKILL.lisp:4:' | grep -F 'negation'
grep -Fx '1 problem' log
if grep -F 'keep one' log; then exit 1; fi
