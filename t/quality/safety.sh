#!/bin/sh
set -eu
program=$(nix build .#default --no-link --print-out-paths)/bin/prompt-generator
root=$(mktemp -d)
trap 'rm -rf "$root"' EXIT
cd "$root"
status=0
"$program" check missing out 2>log || status=$?
test "$status" = 2
grep -F 'source directory not found' log
mkdir -p src out/agents
echo keep >out/agents/old.md
reject() {
    find out -type f -exec cksum {} + | sort >before
    for mode in check generate; do
        status=0
        "$program" "$mode" src out >log 2>&1 || status=$?
        test "$status" = 1
        grep -F "$1" log
        test "$(cat out/agents/old.md)" = keep
        test ! -e out/agents/a.md
        find out -type f -exec cksum {} + | sort >after
        cmp before after
    done
}
reject 'no documents'
echo '(project)' >src/project.lisp
reject 'no documents'
mkdir -p src/agents out/agents/b.md
echo '(agent "a" :description "A.")' >src/agents/a.lisp
echo '(agent "b" :description "B.")' >src/agents/b.lisp
reject 'b.md'
rmdir out/agents/b.md
mkdir outside
ln -s ../outside out/skills
reject skills
unlink out/skills
ln -s ../outside out/SKILLS
if test -L out/skills; then reject 'SKILLS'; fi
unlink out/SKILLS
ln out/agents/old.md out/agents/b.md
reject 'hard link'
unlink out/agents/b.md
printf '\377' >out/agents/b.md
reject 'b.md'
unlink out/agents/b.md
ln -s ../outside out/notes
ln -s out root-link
"$program" generate src root-link
test ! -e out/agents/old.md
test -L out/notes
"$program" generate src out | grep -Fx '0 changes'
"$program" check src out
mkdir -p src/docs/a.md
echo '(page "docs/a" :title "A" "Text.")' >src/docs/a.lisp
echo '(page "docs/a.md/b" :title "B" "Text.")' >src/docs/a.md/b.lisp
status=0
"$program" generate src fresh 2>log || status=$?
test "$status" = 1
grep -F 'docs/a.md' log
test ! -e fresh
