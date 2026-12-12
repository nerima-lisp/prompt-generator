# Checks

Every check runs before any file is written. Each source problem names its file and, when known, the line of the relevant form or text. Text expanded from a fact points to the fact reference in the document.

## Reading

A source that fails one of these stops reading, so it is the only problem reported:

| Rule | Example message |
|---|---|
| One form per file | `a source file holds exactly one form, found 2` |
| A known form | `expected a document form such as (skill "<id>" ...)` |
| A valid id | `skill needs a valid id string, got "x y"` |
| Known options, each once, with a value of the right type | `unknown option :TITLE; expected one of ...` |
| Required options present | `skill "x" is missing the required option :DESCRIPTION` |
| One-line option strings and section titles, without control characters | `option :DESCRIPTION needs a non-empty one-line string` |
| Frontmatter keys that are plain, distinct, and not already written | `the frontmatter sets "argument-hint" twice` |
| Fields that the Agent Skills specification, Claude Code, or Codex documents for the kind, in the option for them, with values of their type | `:claude-code field "omitClaudeMD" is not one of the agent fields Claude Code reads beyond the Agent Skills fields: ...`, `:claude-code field "license" is an Agent Skills field; write it in :frontmatter, ...`, `:codex field "model_reasoning_effort" needs one of ...` |
| Fields that other fields make ineffective, and descriptions the skill listing would cut | `:claude-code field "agent" applies only with context fork`, `description and when_to_use have 1600 characters; the skill listing cuts them at 1536` |
| Targets and what each writes | see [Targets](../guide/targets.md#checks) |
| An agent name Claude Code would skip | `agent name "x:y" contains ":", which Claude Code reserves for plugin agents` |
| No text after a section at the same level | `text "..." follows a section; move it into a section` |
| Well-formed lists, code blocks, tables, and links | `table row ... has 1 cells for 2 columns`, `link ... needs an http(s) URL or (<kind> "<id>") as its target` |
| Blocks that Markdown would join stay apart | `(UL "b") directly follows a list of the same kind, and Markdown would join the two; merge them or put text between them`, `list item ... has an ol that does not start at 1 after text or a list; Markdown reads it as text of the line above` |
| Well-formed `ref`, `fact`, `principle`, and `rule` | `malformed ref ...`, `rule "r" needs :verdict, one of :ALLOW, :ASK, :FORBID` |
| Well-formed project options | `:dimensions needs a list of (:dimension :value ...) entries with distinct names and values`, `principle ("P") needs a one-line name without brackets and an http(s) URL of its source` |
| At most one `project` | `a second project form; the first is in ...` |
| No `#.` evaluation, and a readable UTF-8 file | `cannot read source: ...` |
| No `#n=` labels or dotted lists | `#= is not allowed in a source`, `a dotted list is not allowed in a source` |

## Structure

These are collected across all sources and reported together:

| Rule | Example message |
|---|---|
| Source path mirrors the kind and id | `source path should be agents/b.lisp for agent "b"` |
| One source per kind and id, ignoring case | `skill "a" is also defined by ...` |
| Block text neither empty nor starting or ending with a line break | `section "A" is empty or starts or ends with a line break; ...` |
| A reference's skill exists | `reference belongs to missing skill "gone"` |
| A `ref` names an existing document | `ref to missing skill "x"` |
| A document link names an existing document | `link to missing skill "x"` |
| A `references/<name>.md` path in source text or a code span uses a reference link instead. Text inside a link is excluded | `names references/rendering.md in plain text; write (link (:reference "ui/rendering") ...)` |
| An instructions filename immediately before a `ref` matches every target that writes the document | `writes CLAUDE.md before ref "hard_rules", but target "codex" writes the instructions as AGENTS.md; drop the file name` |
| Constraints that can be met and that name what Claude Code reads | `constraints "a" and "b" cannot both hold: one requires what the other forbids, and both apply to some document`, `constraint "c" names frontmatter field allowed-tools, which Claude Code does not read in a agent (...)` |
| Every kind covered when `:exhaustive-kinds` is declared | `:exhaustive-kinds lists :skill, but no constraint covers every skill`, `agent documents exist, but :exhaustive-kinds leaves :agent out` |
| Documents meet the constraints | `skill "s" lacks frontmatter field metadata.version, which is required (constraint "version": Releases read it.)` |
| Substitutions only where Claude Code performs them, and no plain text it would rewrite in a document a Claude Code target writes | `text "Costs $1." has $1, which Claude Code replaces; write it with (argument ...), or write \$1 for the literal text`, `import works only in instructions, not in a skill` |
| Frontmatter that names a skill or an agent names one that exists and can be used there | `:claude-code field "skills" names missing skill "gone"`, `:claude-code field "skills" names "qa", whose disable-model-invocation keeps it from being preloaded` |
| Text holds no line that Markdown would read as a block | `section "A": line "- item" would render as a list item; write the list with (ul ...)` |
| A list item has no blank line | `section "A", list item 2 has a blank line, which would end the list` |
| A table cell is one line | `section "A": table cell "..." is not one line` |
| Headings stop at level six | `section "7" is a level-7 heading; Markdown stops at 6` |
| Sibling sections have distinct titles | `two sibling sections are titled "A"` |
| ... and exactly one section in it | `ref to missing section "Tone" in ...`, `ref to section "Same" is ambiguous: 2 sections in ...` |
| A section is named with `ref`, not in plain text. Plain text is the strings a source writes, outside code spans; it excludes what `ref` and other forms render and section titles. A quoted string that equals a section title, ignoring case and line wrapping, is reported, and so is a title that contains `_` written as a whole word without quotes | `names section "hard_rules" of instructions "main" in plain text; write (ref :instructions "main" "hard_rules")` |
| The document name written directly before a `ref` matches it. The forms checked are `<name> skill's`, `<name> skill,`, `<name> command's`, and `<name> agent's`, where the name and the kind word must both match, and `<name>'s`, where a name that is some document's id must match. A line break counts as a space, and `’` as `'` | `calls the skill of ref "Choosing" "review skill's"; the ref names skill "testing"` |
| A `label`, `labels`, or `glossary` names a declared label set, and a `label`'s text is one of its labels, ignoring case | `agent "b" uses undeclared label set "gone"`, `agent "b" writes "proven", which is not a label of the set "verdicts"; its labels are "refuted", "survived", "inconclusive"` |
| A label that two sets share is not written in plain text | `agent "b" writes "refuted" in plain text, a label of the sets "verdicts" and "findings"; write (label "<set>" "refuted") for the one it means, or reword it` |
| An alias a label set avoids is not written in plain text | `agent "b" writes "disproved", which label set "findings" avoids: Say refuted.; use "proven" or "unproven" or "refuted"` |
| A declared label set is used by a `label`, `labels`, or `glossary` | `label set "s" is not used by any document` |
| A label set with definitions is rendered by exactly one `glossary`, and a `glossary` names a set with definitions | `label set "findings" has definitions, so exactly one (glossary "findings") must render them; found 2`, `agent "b" has (glossary "verdicts"), but the set has no :definitions` |
| A used fact is defined | `fact "x" is not defined in the project` |
| A defined fact is used | `fact "x" is not used by any document` |
| A cited principle is declared, spelled as declared | `principle "Postel's law" is not declared in the project`, `principle "parse, don't validate" is not declared in the project; the declared name is "Parse, don't validate"` |
| A declared principle is cited | `principle "x" is not cited by any document` |
| With `:unique-sentence-words`, a sentence of at least that many words appears in one document only. Paragraphs, list items, and headings are split into sentences at `.`, `?`, or `!` followed by a space and a capital letter or an opening mark, except after `e.g.`, `i.e.`, `vs.`, `etc.`, and `cf.`. A sentence that starts with a lowercase word or a digit stays joined to the one before it. Case, line wrapping, and quotes or brackets around a sentence are ignored; code blocks and tables are not checked | `skill "b" repeats a sentence of skill "a": "..."; keep it in one document and refer to it from the other` |
| With `:max-sentence-words`, no sentence has more words than that. Sentences are split as for `:unique-sentence-words`, and the word count is one more than the number of spaces in the normalized sentence. The message quotes the first 12 words in lower case, followed by "..." when the sentence has more | `skill "s" has a sentence of 50 words, over :max-sentence-words 45: "in your own repositories, model-check a design before implementing it when the ..."` |
| With `:similar-sentence-percent P`, different sentences in the same or different documents, each at least `:unique-sentence-words` words, must have content-word Jaccard similarity below P percent. Content words omit stopwords and use simple suffix stemming. Equal sentences are left to `:unique-sentence-words`. Reports follow descending similarity, then source indices | `skill "s" has two sentences 62% similar, over :similar-sentence-percent 60: "..." and "..."; keep one` |
| With `:shared-phrase-words N`, two documents may not share a run of N or more consecutive plain-text words. Forms and code spans break runs; adjacent strings do not. Link text is excluded, as it is for plain reference paths. Each document pair is reported once | `skill "b" shares 1 run of 8 words with skill "a", such as "..."; keep the text in one document and refer to it from the other` |

## Rules and phrases

See [Rules](../guide/rules.md) for what these mean.

| Rule | Example message |
|---|---|
| A rule's action, dimensions, and values are declared | `rule "r" names unknown action :MERGE` |
| A declared action is used | `action :MERGE is not used by any rule` |
| Rule ids are distinct | `rule "r" is defined twice; the first is in ...` |
| `:overrides` names a rule for the same action that can apply together with it | `rule "a" overrides missing rule "gone"`, `rule "a" overrides rule "b", but the two never apply together` |
| Overrides form no cycle | `overrides form a cycle: "a", "b"` |
| Every rule decides some situation, and none repeats the verdict of another wherever it wins | `rule "narrow" is overridden wherever it applies, so it decides nothing`, `rule "specific" repeats rule "general", which already gives allow wherever "specific" does; remove it or refer to that rule` |
| Applicable rules agree | `rules "a" (allow) and "b" (ask) disagree on :PUSH when owner=own; give the one that should win :overrides` |
| An `:exhaustive` scope names declared dimensions and values | `:exhaustive scope for :PUSH names :OTHR, which is not a value of :OWNER` |
| An exhaustive action has a rule in every situation | `:PUSH has no rule when owner=other` |
| A required phrase is present | `skill "s" does not contain the required phrase "..."` |
| A forbidden phrase is absent, except in the documents its `:except` lists; a phrase end that is a word character matches only at a word boundary | `agent "a" contains the forbidden phrase "when needed": Name the condition instead.` |
| A `:forbid` exception names a document that contains the phrase | `the forbidden phrase "when needed" excepts skill "s", which no longer contains it; remove the exception` |

## Limits

Limits apply to the rendered Markdown, counted in UTF-8 bytes and newline characters.

| Rule | Default | Example message |
|---|---|---|
| `:max-bytes` | none | `9100 bytes exceed :max-bytes 9000` |
| `:max-lines` | 499 for skills and commands, otherwise none | `500 lines exceed :max-lines 499` |
| `:description-budget` | none | `descriptions use 4100 bytes, over :description-budget 4000` |

The skill and command default follows the Agent Skills guidance to keep a `SKILL.md` under 500
lines. The description budget sums the descriptions of skills, commands, and agents, which an
agent loads before it chooses one.
