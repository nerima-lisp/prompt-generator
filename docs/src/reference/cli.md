# Command line

```text
prompt-generator generate|check [SOURCE [OUTPUT]]
```

`SOURCE` defaults to `src` and `OUTPUT` to the current directory.

## generate

Reads every `.lisp` file under `SOURCE`, runs the [checks](checks.md), and, when none fails,
writes each generated file whose content differs, then deletes every managed file that no source
produces. It prints one line per change and a count:

```text
write skills/testing/SKILL.md
delete agents/old.md
2 changes
```

When a check fails, it writes and deletes nothing, prints each problem and a count to standard
error, and exits 1.

A managed file is `facts.json` or one of the paths a target's format writes under the target's
directory, listed in [Targets](../guide/targets.md): for example `CLAUDE.md`, `AGENTS.md`,
`skills/*/SKILL.md`, `skills/*/references/*.md`, `commands/*.md`, and `agents/*.toml`. Inside a
named target's directory every such path is managed. At the root, `CLAUDE.md` and `rules/*.md`
are managed only while the sources have instructions or rule files, so a hand-written `CLAUDE.md`
stays in a project without instructions. Other files, such as a skill's scripts, are never touched.
Neither are files that a target removed from `:targets`, or an earlier layout, wrote; delete those
by hand.

## check

Runs the same checks, then compares every generated file with `OUTPUT`. It writes nothing. Each
difference is a problem:

```text
agents/a.md: missing; run generate
agents/b.md: differs from its source; run generate
agents/c.md: no source generates this file
```

## Exit status

| Status | Meaning |
|---|---|
| 0 | Success. For `check`, the output is current. |
| 1 | A source is invalid, or for `check`, the output is stale. |
| 2 | Usage error, or `SOURCE` is not a directory. |

`--help` prints the usage and exits 0.
