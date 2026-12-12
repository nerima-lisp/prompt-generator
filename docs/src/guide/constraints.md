# Constraints

A rule checks what the text says; a constraint checks the shape of the documents. The project
declares what the documents of some kinds must or must not contain, and generating reports every
document that breaks a constraint, naming the file, the constraint, and its reason.

```lisp
(project
  :exhaustive-kinds (:command :agent)
  :constraints
  ((constraint "entry-points" :kinds (:command) :verdict :require
     :subject (:documents "ask" "define")
     "Users type these command names.")
   (constraint "ask-hint" :kinds (:command) :ids ("ask") :verdict :require
     :subject (:frontmatter "argument-hint") :values ("[question]")
     "Users pass a question to /ask.")
   (constraint "no-model" :kinds (:agent) :verdict :forbid
     :subject (:frontmatter "model")
     "Each subagent runs on the session's model.")))
```

| Option | Value |
|---|---|
| `:kinds` | The document kinds the constraint applies to. |
| `:ids` | Only these documents of those kinds. Optional. |
| `:verdict` | `:require` or `:forbid`. |
| `:subject` | What the constraint is about; see below. |
| `:values` | For a frontmatter subject, the values that are required or forbidden. Optional. |

The last element is the reason, a string that every violation repeats.

## Subjects

| Subject | `:require` | `:forbid` |
|---|---|---|
| `(:frontmatter "key" ...)` | The Claude Code frontmatter (`:frontmatter` and `:claude-code`) sets the field, to one of `:values` when given. A longer path reaches into a map, such as `("metadata" "version")`. | No frontmatter block sets the field, `:codex` and `:pi` included, or none sets it to one of `:values` when given. The field must still be one Claude Code reads for the kinds, such as `model`. |
| `(:section "Title")` | A top-level section has this title. | No top-level section has it. |
| `(:section-order "A" "B" ...)` | The listed sections that a document has appear in this order. | Not allowed. |
| `(:preamble)` | Text comes before the first section. | No text comes before it. |
| `(:documents "id" ...)` | The documents of the kinds are exactly these. `:ids` does not apply. | None of these documents exist. |

## Checks on the constraints

Before checking any document, generating checks the constraints themselves, and reports:

- a constraint id declared twice;
- a frontmatter subject that Claude Code does not read for one of the kinds, as listed in
  [Claude Code files](claude-code.md), and `:values` that do not fit the field's type;
- forbidding a field the generator writes for every document of a kind, such as a skill's
  `description`;
- `:values` on a subject other than frontmatter, and a forbidden section order;
- two constraints that apply to some document and cannot both hold: one requires what the other
  forbids, or only values the other forbids; two requirements with no value in common; two section
  orders that disagree; or two different sets of documents for the same kinds;
- with `:exhaustive-kinds`, a listed kind that no constraint covers for all its documents, and a
  kind that has documents but is not listed.

Documents are checked only once the constraints pass these checks.
