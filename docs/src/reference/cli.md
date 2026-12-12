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

A managed file is one of the shapes the generator writes: `instructions/*.md`,
`skills/*/SKILL.md`, `skills/*/references/*.md`, `commands/*/SKILL.md`, `agents/*.md`,
`output-styles/*.md`, and `facts.json`. Other files, such as a skill's scripts, are never
touched.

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
