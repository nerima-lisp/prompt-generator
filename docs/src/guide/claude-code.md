# Claude Code files

A `:claude-code` target writes the files Claude Code reads, and the generator accepts only the
frontmatter fields Claude Code documents for each kind. Claude Code ignores a misspelled or
unknown field without an error, so a field it would ignore is rejected when the source is read.

The fields below go in a document's `:claude-code` option, except the Agent Skills fields of a
skill or command (`allowed-tools`, `metadata`, `license`, `compatibility`), which go in
`:frontmatter` so that every target writes them. Only Claude Code targets write `:claude-code`;
see [Targets](targets.md).

The tables follow these pages, read in December 2026:

- [Skills, frontmatter reference](https://code.claude.com/docs/en/skills#frontmatter-reference)
- [Subagents, supported frontmatter fields](https://code.claude.com/docs/en/sub-agents#supported-frontmatter-fields)
- [Output styles, frontmatter reference](https://code.claude.com/docs/en/output-styles#frontmatter-reference)
- [Memory, rule frontmatter reference](https://code.claude.com/docs/en/memory#rule-frontmatter-reference)

## Value types

| Type | Source value |
|---|---|
| text | a non-empty one-line string |
| boolean | `:true` or `:false` |
| integer | an integer at or above the minimum shown |
| one of | one of the listed strings |
| names | a one-line string, or a list of one-line strings |
| model | `"sonnet"`, `"opus"`, `"haiku"`, `"fable"`, `"inherit"`, or a model id starting with `claude-` |
| map | a list of `("key" value)` entries |

## Skills and commands

A skill writes `name` and `description`; a command writes `argument-hint` and `description`. A
command file supports the skill fields except `name` and `paths`.

| Field | Type |
|---|---|
| `when_to_use` | text |
| `argument-hint` | text |
| `arguments` | names |
| `disable-model-invocation` | boolean |
| `user-invocable` | boolean |
| `allowed-tools` | names |
| `disallowed-tools` | names |
| `model` | model |
| `effort` | one of `low`, `medium`, `high`, `xhigh`, `max` |
| `context` | one of `fork` |
| `agent` | text |
| `background` | boolean |
| `hooks` | map |
| `paths` | names (skills only) |
| `shell` | one of `bash`, `powershell` |
| `metadata` | map |
| `license` | text |
| `compatibility` | text of at most 500 characters |

The generator also rejects:

- `agent` or `background` without `context` set to `fork`, since Claude Code applies them only to
  a forked skill;
- an `agent` that is neither a project agent's name nor `Explore`, `Plan`, or `general-purpose`;
- an `arguments` name that is not a letter followed by letters, digits, or `_`, or that is
  `ARGUMENTS`;
- a `description` and `when_to_use` longer than 1,536 characters together, which the skill listing
  cuts.

## Agents

An agent writes `name` (`:name`, or else the id) and `description`. Claude Code skips an agent whose
name is longer than 256 characters, contains `:`, or starts with `-`, so the generator rejects
those names.

| Field | Type |
|---|---|
| `tools` | names |
| `disallowedTools` | names |
| `model` | model |
| `permissionMode` | one of `default`, `acceptEdits`, `auto`, `dontAsk`, `bypassPermissions`, `plan`, `manual` |
| `maxTurns` | integer, at least 1 |
| `autoCompactWindow` | integer, at least 100000 |
| `skills` | names |
| `mcpServers` | names, or a map |
| `hooks` | map |
| `memory` | one of `user`, `project`, `local` |
| `background` | boolean |
| `omitClaudeMd` | boolean |
| `effort` | one of `low`, `medium`, `high`, `xhigh`, `max` |
| `isolation` | one of `worktree` |
| `color` | one of `red`, `blue`, `green`, `yellow`, `purple`, `orange`, `pink`, `cyan` |
| `initialPrompt` | text |
| `experimental` | map whose only field is `cacheTtl`, one of `5m`, `1h` |

Each name in `skills` must be a project skill without `disable-model-invocation: true`, which
Claude Code refuses to preload, and the list can hold at most 32 names.

## Output styles

An output style writes `name` and `description`.

| Field | Type |
|---|---|
| `keep-coding-instructions` | boolean |

`force-for-plugin` applies only to an output style inside a plugin, which the generator does not
write, so it is rejected.

## Rule files

`(rule-file "api" ...)` writes `rules/api.md`, for a `.claude/rules/` directory. `paths` is the
only field Claude Code reads from a rule file.

| Field | Type |
|---|---|
| `paths` | names |

## Substitutions

Claude Code rewrites parts of a skill or command before the model reads it, and loads `@path`
imports with a CLAUDE.md
([skills, string substitutions](https://code.claude.com/docs/en/skills#available-string-substitutions);
[memory, imports](https://code.claude.com/docs/en/memory#import-additional-files)). Each has a form,
and the generator rejects plain text that Claude Code would rewrite:

| Form | Renders | Where |
|---|---|---|
| `(argument)` | `$ARGUMENTS` | skill, command |
| `(argument 0)` | `$0` | skill, command |
| `(argument "issue")` | `$issue`, for a name in `arguments` | skill, command |
| `(variable "CLAUDE_SKILL_DIR")` | `${CLAUDE_SKILL_DIR}`; also `CLAUDE_SESSION_ID`, `CLAUDE_EFFORT`, `CLAUDE_PROJECT_DIR` | skill, command |
| `(shell "git status")` | `` !`git status` ``, after a space or at the start of a line | skill, command |
| `(shell-block "node --version")` | a code block fenced with ` ```! ` | skill, command |
| `(import "docs/api.md")` | `@docs/api.md`, with each space written `\ ` | instructions |

In a skill or command that a Claude Code target writes, text or code that contains `$ARGUMENTS`, `$`
and a digit, `$` and a declared argument name, or one of the variables above is rejected, and so is
`` !` `` after a space. Write `\$1` for a literal `$1`; Claude Code drops the backslash, but other
targets keep it. In instructions that a Claude Code target writes, `@` at the start of a word outside
a code span is rejected; wrap a literal one in backticks. Documents that only other targets write
may contain such text as it is.

## Not checked

The generator accepts any map for `hooks` and for an inline server in `mcpServers`; their contents
follow the hooks and MCP configuration formats, which it does not check. Whether an `import` path
exists is checked by Claude Code when it loads the file, not by the generator.
