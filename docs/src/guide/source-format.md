# Source format

A source file holds exactly one form. The generator reads it with the Lisp reader and
`*read-eval*` bound to false, so `#.` is rejected rather than evaluated, and symbols are
interned in a package of their own. `#n=` labels and dotted lists are rejected too, so a source
is always a finite tree of proper lists.

## Documents

Every document form is `(kind "id" option value ... body)`. The kind and id decide the output
path, and the source file must sit at that path under the source root with `.lisp` in place of
`.md`.

| Form | Output | Required options | Other options |
|---|---|---|---|
| `(instructions "CLAUDE" ...)` | `instructions/CLAUDE.md` | | |
| `(skill "testing" ...)` | `skills/testing/SKILL.md` | `:description` | `:frontmatter` |
| `(reference "review/tests" ...)` | `skills/review/references/tests.md` | | `:title` |
| `(command "ask" ...)` | `commands/ask/SKILL.md` | `:argument-hint`, `:description` | `:frontmatter` |
| `(agent "review" ...)` | `agents/review.md` | `:description` | `:name`, `:frontmatter` |
| `(output-style "strict" ...)` | `output-styles/strict.md` | `:description` | `:frontmatter` |

Every kind also accepts `:max-bytes` and `:max-lines`; see [Checks](../reference/checks.md).

An id is letters, digits, `.`, `_`, and `-`, starting with a letter or digit. A reference's id is
`"<skill>/<name>"`, and the skill must exist.

## Frontmatter

The generator writes the frontmatter fields each kind needs, in this order:

- skill and output style: `name` (the id), `description`
- command: `argument-hint`, `description`
- agent: `name` (`:name`, or else the id), `description`

`:frontmatter` appends further fields as `("key" value)` entries. A key starts with a letter and
holds only letters, digits, `-`, and `_`; keys within one list are distinct and cannot repeat a
field the generator already writes. A value is a one-line string, `:true`, `:false`, an integer,
or a nested list of entries:

```lisp
:frontmatter (("model" "claude-sonnet-5-5")
              ("metadata" (("version" "1.2.0"))))
```

A string is written plain unless YAML 1.1 or 1.2 could read it as something else, in which case
it is written in double quotes. Strings that start with a digit, a sign, a dot, or a YAML
indicator such as `[` are always quoted. The one exception is an `argument-hint` that is a single
bracketed word, such as `[message]`, which stays plain because Claude Code documents argument
hints in that form.

Descriptions, `:argument-hint`, `:name`, `:title`, and section titles are one line: they cannot
contain a line break, a tab, or another control character.

A reference has no frontmatter; `:title` becomes its level-one heading.

## Body

After the options comes the body: inline parts, then sections. A section is
`(section "Title" inline-part ... child-section ...)`. Top-level sections are level-two
headings, and each level of nesting adds one `#`.

Text cannot follow a section at the same level, because Markdown would attach it to that
section; the generator rejects it instead of moving it.

Inline parts are concatenated without separators:

- A string is Markdown, copied verbatim. Write `\"` for a double quote and `\\` for a backslash.
- `(ref :kind "id" "Section title")` renders as `"Section title"`, quotes included. `:kind` is
  one of `:instructions`, `:skill`, `:reference`, `:command`, `:agent`, and `:output-style`, and
  `"id"` is the target's id, such as `"review/tests"` for a reference. The target document must
  have exactly one section with that title.
- `(fact "name")` renders a project fact; see [Facts](facts.md).
- `(rule "id" :action ... :verdict ... text ...)` renders its text and marks it as a permission
  the checker compares with other rules; see [Rules](rules.md).

The generator separates blocks with one blank line and ends the file with one newline, so the
text of a block cannot be empty or start or end with a line break.

## Project

At most one source may hold a `project` form, conventionally `src/project.lisp`. It produces no
Markdown:

```lisp
(project
  :description-budget 4000
  :facts (("trusted-github-owners" ("takeokunn" "nerima-lisp"))))
```

| Option | Meaning |
|---|---|
| `:description-budget` | Byte limit on the descriptions of skills, commands, and agents; see [Checks](../reference/checks.md). |
| `:facts` | Named values; see [Facts](facts.md). |
| `:actions`, `:dimensions`, `:exhaustive` | The vocabulary of rules; see [Rules](rules.md). |
| `:require`, `:forbid` | Phrases a document must keep or no document may contain; see [Rules](rules.md#phrases). |
