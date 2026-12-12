# Getting started

This page writes one skill as a source, generates its Markdown, and shows the check failing
after a hand edit. It needs Nix with flakes enabled.

## Write a source

A prompt repository keeps sources under `src/`, at the path of the Markdown they produce with
`.lisp` in place of `.md`. Create `src/skills/greeting/SKILL.lisp`:

```lisp
(skill "greeting"
  :description "Use when greeting the user."
  "Greet the user by name."
  (section "Tone"
    "Keep it short. See " (ref :skill "greeting" "Tone") " for the rule itself."))
```

## Generate

```sh
nix run github:nerima-lisp/prompt-generator -- generate src .
```

The command prints each file it writes and exits 0:

```text
write skills/greeting/SKILL.md
1 change
```

`skills/greeting/SKILL.md` now contains:

```markdown
---
name: greeting
description: Use when greeting the user.
---

Greet the user by name.

## Tone

Keep it short. See "Tone" for the rule itself.
```

## Check

`check` exits 0 while the Markdown matches its sources:

```sh
nix run github:nerima-lisp/prompt-generator -- check src .
```

The next two steps break the example on purpose; undo each change afterwards.

Edit `skills/greeting/SKILL.md` by hand and run `check` again. It exits 1 and names the file:

```text
skills/greeting/SKILL.md: differs from its source; run generate
1 problem
```

Rename the section to `Voice` in the source without changing the `ref`, and `generate` refuses
to write anything:

```text
skills/greeting/SKILL.lisp: ref to missing section "Tone" in skills/greeting/SKILL.md
1 problem
```

## Next

[Workflow](guide/workflow.md) wires `check` into a repository's `nix flake check`.
