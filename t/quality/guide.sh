#!/bin/sh
set -eu
program=$(nix build .#default --no-link --print-out-paths)/bin/prompt-generator
root=$(mktemp -d)
trap 'rm -rf "$root"' EXIT
mkdir -p "$root/src/skills/greeting"
awk '/^#\+begin_src lisp$/ {copy=1;next} /^#\+end_src$/ && copy {exit} copy' README.org >"$root/src/skills/greeting/SKILL.lisp"
awk '/^#\+begin_src sh$/ {copy=1;next} /^#\+end_src$/ && copy {exit} copy {sub(/ *#.*/, ""); print}' README.org >"$root/commands"
cd "$root"
test "$(wc -l <commands)" -eq 2
run_example() {
    read -r nix run package separator mode source output extra <<EOF
$(sed -n "${1}p" commands)
EOF
    test "$nix $run $package $separator" = 'nix run github:nerima-lisp/prompt-generator --'
    test "$mode $source $output" = "$2 src ."
    test -z "$extra"
    "$program" "$mode" "$source" "$output"
}
run_example 1 generate
run_example 2 check
grep -F 'Greet the user by name.' skills/greeting/SKILL.md
echo changed >>skills/greeting/SKILL.md
status=0
"$program" check src . 2>log || status=$?
test "$status" = 1
grep -F 'skills/greeting/SKILL.md: differs' log
"$program" generate src .
"$program" check src .
echo '(' >>src/skills/greeting/SKILL.lisp
status=0
"$program" generate src . 2>log || status=$?
test "$status" = 1
grep -F 'unbalanced parentheses' log
