# Label sets

A label set is a named list of words that classify something, such as the verdicts an agent
returns or the severities of findings. When two sets share a word, plain text that uses it no
longer says which set it means, and an agent reading it may apply the wrong definition. A label
set makes each use name its set, and the checks report the uses that do not.

```lisp
(project
  :label-sets (("verdicts" ("refuted" "survived" "inconclusive"))
               ("findings" ("proven" "unproven" "refuted")
                :definitions (("proven" "A failing test or command shows it.")
                              ("unproven" "Nothing shows it yet.")
                              ("refuted" "A rerun shows it does not happen."))
                :avoid (("disproved" "The report format reads refuted.")))))
```

Each entry is the set's name, its labels, and two optional lists:

| Option | Meaning |
|---|---|
| `:definitions` | `("label" "definition")` for every label of the set. A set with definitions must be rendered by exactly one `glossary` form (below) across all documents. |
| `:avoid` | `("alias" "reason")` for words documents must not use in place of the labels. An alias cannot be one of the set's labels. |

Names, labels, definitions, aliases, and reasons are one-line strings. Labels are distinct within
a set, ignoring case.

## Forms

| Form | Renders |
|---|---|
| `(label "findings" "Refuted")` | `Refuted`, as written. The text must be one of the set's labels, ignoring case, so a label can start a sentence. |
| `(labels "verdicts")` | `refuted, survived, or inconclusive`: the labels in declaration order, as `a`, `a or b`, or `a, b, or c`. |
| `(glossary "findings")` | A block: an unordered list with one `label: definition` item per label. |

`label` and `labels` are inline parts. `glossary` is a block, and Markdown would join it with an
unordered list directly before or after it, so put text between the two.

## Checks

The checks read plain text: the strings a source writes, outside backtick code spans. Text that a form
renders and section titles are not plain text. A label matches as a whole word, ignoring case and
line wrapping, where a word character is a letter, a digit, or `_`.

- A form names a declared set, and a `label`'s text is one of the set's labels.
- Every declared set is used by at least one `label`, `labels`, or `glossary` form.
- Every occurrence in plain text of a label that two or more sets hold is reported. Mark it with
  `label` for the set it means, or reword it.
- Every occurrence in plain text of an `:avoid` alias is reported with its reason.
- A set with definitions is rendered by exactly one `glossary`, and a `glossary` of a set without
  definitions is reported.

A label that only one set holds may stay in plain text. Mark it with `label` where the sentence
would otherwise be ambiguous.
