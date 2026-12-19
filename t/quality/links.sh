#!/bin/sh
set -eu
program=$(nix build .#default --no-link --print-out-paths)/bin/prompt-generator
root=$(mktemp -d)
trap 'rm -rf "$root"' EXIT
cd "$root"
mkdir -p src/skills/a
for url in 'https://example.com/)x(' 'https://' 'http:///p' 'https://?x' 'https://#x'; do
    for kind in link principle; do
        if test "$kind" = link; then
            echo "(skill \"a\" :description \"A.\" (link \"$url\" \"Manual\"))" >src/skills/a/SKILL.lisp
            echo '(project)' >src/project.lisp
            path=skills/a/SKILL.lisp
        else
            echo '(skill "a" :description "A." "Manual")' >src/skills/a/SKILL.lisp
            echo "(project :principles ((\"Guide\" \"$url\")))" >src/project.lisp
            path=project.lisp
        fi
        status=0
        "$program" generate src out 2>log || status=$?
        test "$status" = 1
        grep -F "$path:1:" log | grep -F 'URL'
        test ! -e out
    done
done
echo '(project)' >src/project.lisp
echo '(skill "a" :description "A." (link "https://example.org/文(a(b))%29" "Manual"))' >src/skills/a/SKILL.lisp
"$program" generate src out
grep -F '[Manual](https://example.org/文(a(b))%29)' out/skills/a/SKILL.md
