# Targets

A target is one agent the generator writes files for. The project lists them in `:targets`;
each entry is `(format "name")`, and the target writes its files under the directory `name`:

```lisp
(project
  :targets ((:claude-code "claude-code")
            (:codex "codex" :output-style "strict")
            (:pi "pi" :output-style "strict")
            (:agents-md "other" :output-style "strict")))
```

A project without `:targets` has one Claude Code target that writes at the output root.

## Formats

| Format | Instruction file | Writes | Reads it |
|---|---|---|---|
| `:claude-code` | `CLAUDE.md` | every kind | Claude Code |
| `:codex` | `AGENTS.md` | instructions, skills, references, commands, agents | Codex |
| `:pi` | `AGENTS.md` | instructions, skills, references, commands | pi |
| `:agents-md` | `AGENTS.md` | instructions, skills, references, commands | other agents that read `AGENTS.md` and Agent Skills |

Each target writes these paths under its directory:

| Kind | `:claude-code` | `:codex` | `:pi`, `:agents-md` |
|---|---|---|---|
| instructions | `CLAUDE.md` | `AGENTS.md` | `AGENTS.md` |
| skill `s` | `skills/s/SKILL.md` | `skills/s/SKILL.md`, plus `skills/s/agents/openai.yaml` when `:codex` is set | `skills/s/SKILL.md` |
| reference `s/r` | `skills/s/references/r.md` | `skills/s/references/r.md` | `skills/s/references/r.md` |
| command `c` | `commands/c.md` | `skills/c/SKILL.md` | `skills/c/SKILL.md` |
| agent `a` | `agents/a.md` | `agents/a.toml` | |
| output style `o` | `output-styles/o.md` | appended to `AGENTS.md` | appended to `AGENTS.md` |
| rule file `r` | `rules/r.md` | | |

A target writes every instruction document it writes into its one instruction file, in source
path order, separated by a blank line. Codex, pi, and other `AGENTS.md` readers have no output
styles, so a target of those formats that names `:output-style` appends that style's body to the
instruction file under the heading `## Output style`, its sections one level deeper.

Codex, pi, and other `AGENTS.md` readers load a command as a skill, so those targets write a command with
the skill fields `name` and `description` instead of Claude Code's `argument-hint`.

A Codex agent is a TOML file with `name`, `description`, the agent's `:codex` fields, and the
rendered body as `developer_instructions`, following [Codex
subagents](https://learn.chatgpt.com/docs/agent-configuration/subagents).

## Choosing targets per document

`:targets` on a document names the targets that write it; without it, every target whose format
writes the kind does. Use it for text that applies to one agent only:

```lisp
(instructions "codex-runtime" :targets ("codex")
  (section "Codex runtime" "Start a subagent with spawn_agent."))
```

## Codex fields

`:codex` holds the fields Codex reads, which no other target writes. The tables follow [Codex
skills](https://learn.chatgpt.com/docs/build-skills) and [Codex
subagents](https://learn.chatgpt.com/docs/agent-configuration/subagents), read in December 2026.

For a skill or command, the fields go to `agents/openai.yaml` beside `SKILL.md`:

| Field | Type |
|---|---|
| `interface` | map of `display_name`, `short_description`, `icon_small`, `icon_large`, `brand_color`, `default_prompt`, each text |
| `policy` | map of `allow_implicit_invocation`, a boolean |

For an agent:

| Field | Type |
|---|---|
| `model` | text |
| `model_reasoning_effort` | one of `ultra`, `max`, `xhigh`, `high`, `medium`, `low` |

Not supported: `dependencies` in `agents/openai.yaml`, and the agent fields
`model_reasoning_summary`, `model_verbosity`, `features.*`, and `skills.*`, whose accepted values
the pages above do not list.

## pi fields

`:pi` holds the SKILL.md fields pi reads beyond the Agent Skills fields, following [pi's skills
documentation](https://github.com/badlogic/pi-mono/blob/main/packages/coding-agent/docs/skills.md),
read in December 2026. Only `:pi` targets write them.

| Field | Type |
|---|---|
| `disable-model-invocation` | boolean |

## Checks

| Check | Example message |
|---|---|
| A target's format and name are valid and names are distinct, ignoring case | `target :cursor is not (<format> "<name>" [:output-style "<id>"]) ...` |
| A named output style exists and its `:targets` includes the target | `target "codex" names missing output style "gone"` |
| `:targets` names declared targets that write the kind | `:targets names "pi", whose format :agents-md does not write a agent` |
| Some target writes each document | `no target writes this output-style` |
| `:claude-code`, `:codex`, and `:pi` are set only where such a target writes the document | `:codex sets fields, but no :codex target writes this document` |
| Claude Code substitutions go only to Claude Code targets | `uses Claude Code substitutions, which target "codex" would leave as text; ...` |
| A target that writes a reference writes its skill | `target "codex" writes this reference but not its skill` |
| A link points to a document the same target writes | `links to skill "t", which target "codex" does not write` |
| A target writes each path once | `target "codex" writes codex/skills/c/SKILL.md for two documents` |
| An instruction file has distinct top-level section titles | `target "codex"'s instruction file has two sections titled "Output style"` |
