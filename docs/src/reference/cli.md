# Command line

```text
prompt-generator generate|check [SOURCE [OUTPUT]]
prompt-generator mutants [SOURCE] [--limit N] [--jobs J]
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

## mutants

Shows whether the [checks](checks.md) catch defects in your own sources. It seeds one defect at a
time into the parsed sources in memory and validates the result. A defect of a targeted class counts
as caught only when its targeted check reports it, so another check catching it by chance does not
hide a gap. A defect of an untargeted class counts as caught when any check reports a problem. It
writes no files. The sources must
pass validation first; otherwise it prints their problems to standard error and exits 1.

Each class of defect contributes at most `N` mutants, 50 by default, taken in source order.
`--jobs J` selects the number of worker threads; by default it uses the online processor count,
or one if that count is unavailable. Each class prints one row with its mutant, caught, and survived
counts to standard output, or `-` when the class is disabled because what it needs, listed under
"Enabled when" below, is absent:

```text
class mutants caught survived
renamed-section 35 35 0
plain-mention 50 49 1
long-sentence - - -
negated-sentence 50 1 49
survived plain-mention in agents/review.lisp: wrote ref "Output" as quoted text
```

A targeted class seeds a defect that one check exists to catch. The "next document" is the next
in source order, wrapping around to the first.

| Class | Defect | Targeted check | Enabled when |
|---|---|---|---|
| `renamed-section` | A section that a `ref` targets gets " (renamed)" appended to its title | `ref` | always |
| `plain-mention` | A `ref` with a title becomes the title in quotes | Plain section mentions | always |
| `wrong-ref-name` | In "the alpha agent's" before a `ref`, the name becomes another document of the ref's kind | Document names before refs | always |
| `plain-reference-path` | A reference link becomes its plain `references/<name>.md` path | Plain reference paths | a reference link exists |
| `contradicting-rule` | A copy of a rule with another verdict goes into the next document | Rule disagreement | a rule exists |
| `repeated-sentence` | A sentence of one document goes into the next | `:unique-sentence-words` | the option is set |
| `shared-phrase` | The first qualifying run of one document goes into the next | `:shared-phrase-words` | the option is set |
| `forbidden-phrase` | "Do this <phrase>." goes into the first document the phrase does not except | `:forbid` | the option is set |
| `avoided-alias` | "Use the <alias>." goes into the first document | `:avoid` in `:label-sets` | an alias is declared |
| `unmarked-shared-label` | A `label` of a label that two sets share becomes plain text | Label sets | such a label is marked |
| `long-sentence` | A sentence one word over the limit goes into each document | `:max-sentence-words` | the option is set |

An inserted sentence becomes a new paragraph at the end of the document's first section, before
its subsections, or at the end of the preamble when the document has no section.

The command exits 1 when a mutant of an enabled targeted class survives, and lists each such
survivor after the table. It also exits 1 when an enabled targeted class has no mutants, because
then the sources never exercise its check. A class enabled "always" has no mutants when the sources
have no `ref` with a title, or, for `wrong-ref-name`, no name such as "the alpha agent's" before a
`ref` while another document of that kind exists. The untargeted classes `negated-sentence` (adds "not" after the
first "do", "does", "is", or "are"), `dropped-condition` (deletes a clause from "when", "if",
"unless", or "only" to the next comma), and `rule-text-changed` (replaces a rule's text with "do
this") show how much meaning the checks do not see. Their survivors are counted but not listed, and they
never change the exit status.

## Exit status

| Status | Meaning |
|---|---|
| 0 | Success. For `check`, the output is current. |
| 1 | A source is invalid, for `check` the output is stale, or for `mutants` a targeted defect survives or a targeted class has no mutants. |
| 2 | Usage error, including a `--limit` or `--jobs` that is not a positive integer, or `SOURCE` is not a directory. |

`--help` prints the usage and exits 0.
