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
| `(rule-file "api" ...)` | `rules/api.md` | | `:frontmatter` |

Every kind also accepts `:max-bytes` and `:max-lines`; see [Checks](../reference/checks.md).

An id is letters, digits, `.`, `_`, and `-`, starting with a letter or digit. A reference's id is
`"<skill>/<name>"`, and the skill must exist.

## Frontmatter

The generator writes the frontmatter fields each kind needs, in this order:

- skill and output style: `name` (the id), `description`
- command: `argument-hint`, `description`
- agent: `name` (`:name`, or else the id), `description`

`:frontmatter` appends further fields as `("key" value)` entries; a rule file has only these.
Keys within one list are distinct and cannot repeat a field the generator already writes. Each
key must be a field Claude Code documents for that kind, with a value of the documented type; see
[Claude Code files](claude-code.md) for the fields and the checks. A value is one of:

- a one-line string, `:true`, `:false`, or an integer;
- a list of `("key" value)` entries, written as a YAML map;
- a list of those scalars and maps, written as a YAML list.

```lisp
:frontmatter (("model" "claude-sonnet-5-5")
              ("tools" ("Read" "Grep"))
              ("experimental" (("cacheTtl" "1h"))))
```

A string is written plain unless YAML 1.1 or 1.2 could read it as something else, in which case
it is written in double quotes. Strings that start with a digit, a sign, a dot, or a YAML
indicator such as `[` are always quoted. The one exception is an `argument-hint` that is a single
bracketed word, such as `[message]`, which stays plain because Claude Code documents argument
hints in that form.

Descriptions, `:argument-hint`, `:name`, `:title`, and section titles are one line: they cannot
contain a line break, a tab, or another control character.

A reference has no frontmatter; `:title` becomes its level-one heading. A rule file has
frontmatter only when `:frontmatter` sets `paths`.

## Body

After the options comes the body: parts, then sections. A section is
`(section "Title" part ... child-section ...)`. Top-level sections are level-two headings, and
each level of nesting adds one `#`, up to level six. Sibling sections need distinct titles.

Text cannot follow a section at the same level, because Markdown would attach it to that
section; the generator rejects it instead of moving it.

### Inline parts

Consecutive inline parts are concatenated without separators and form one text block:

- A string is Markdown, copied verbatim. Write `\"` for a double quote and `\\` for a backslash.
  Inline markup such as `` `code` `` and `*emphasis*` stays in the string. A line that would
  start a Markdown block (a list item, a code fence, a table row or delimiter row, a heading, a
  block quote, a thematic break or heading underline, or an indented line) is rejected; write the
  block with the forms below instead. An HTML comment line is rejected too. A numbered line such as `2024. was a year` is rejected only
  when it starts a paragraph or its number is 1, because elsewhere Markdown keeps it in the
  paragraph.
- `(ref :kind "id" "Section title")` renders as `"Section title"`, quotes included. `:kind` is
  one of `:instructions`, `:skill`, `:reference`, `:command`, `:agent`, and `:output-style`, and
  `"id"` is the target's id, such as `"review/tests"` for a reference. The target document must
  have exactly one section with that title.
- `(fact "name")` renders a project fact; see [Facts](facts.md).
- `(link "https://example.com" text ...)` renders `[text](https://example.com)`. The URL must be
  http or https, without spaces, backslashes, or unbalanced parentheses.
- `(link (:reference "review/tests") text ...)` links to another document. The generator writes
  the path relative to the linking document, here `references/tests.md` from
  `skills/review/SKILL.md`, and reports a link to a document that does not exist.
- `(rule "id" :action ... :verdict ... text ...)` renders its text and marks it as a permission
  the checker compares with other rules; see [Rules](rules.md).
- `(argument)`, `(argument 0)`, `(argument "name")`, `(variable "CLAUDE_SKILL_DIR")`,
  `(shell "git status")`, and `(import "docs/api.md")` render text that Claude Code replaces before
  the model reads the file; see [Claude Code files](claude-code.md#substitutions).

### Blocks

Each block, and each run of inline parts, is separated from the next by one blank line. Inside a
list item, nested blocks follow the item text and each other without a blank line, so the list
stays tight.

```lisp
(section "Investigate"
  "Before writing:"
  (ol "Read the code."
      (item "Follow " (ref :skill "testing" "Choosing the method") ".")
      (item "Run the probe:"
        (code-block :language "sh" "make probe")))
  (table :columns ("Lens" "When")
    (row "security" "Always")
    (row "ui" (cell "When " (fact "ui-paths") " change"))))
```

renders as:

````markdown
## Investigate

Before writing:

1. Read the code.
2. Follow "Choosing the method".
3. Run the probe:
   ```sh
   make probe
   ```

| Lens | When |
|---|---|
| security | Always |
| ui | When `web/` change |
````

- `(ul item ...)` is a bulleted list and `(ol item ...)` a numbered one; `(ol :start 5 ...)`
  numbers from 5, and every number must fit in nine digits. An item is one inline part, or
  `(item part ... block ...)` for several parts followed by nested blocks. Continuation lines are
  indented under the marker, and an item cannot contain a blank line.
- Markdown joins two lists of the same kind even across a blank line, so a list cannot directly
  follow another `ul` or `ol` of its kind; merge them or put text between them. Inside an item,
  an `ol` that follows the item text or a list must start at 1, because Markdown reads any other
  number as text of the line above, and a table cannot directly follow a list or another table.
- `(code-block :language "sh" "code")` is a fenced code block; `:language` is optional. The fence
  is three backticks, or one more than the longest run of backticks in the code.
- `(shell-block "node --version")` is a code block whose commands Claude Code runs in a skill or
  command; see [Claude Code files](claude-code.md#substitutions).
- `(table :columns (cell ...) (row cell ...) ...)` is a table. Every row has one cell per column.
  A cell is one inline part, or `(cell part ...)` for several, and renders on one line with `|`
  escaped.

The generator ends the file with one newline, so a text block or code cannot be empty or start
or end with a line break.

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
| `:constraints`, `:exhaustive-kinds` | What documents must or must not contain; see [Constraints](constraints.md). |
| `:require`, `:forbid` | Phrases a document must keep or no document may contain; see [Rules](rules.md#phrases). |
