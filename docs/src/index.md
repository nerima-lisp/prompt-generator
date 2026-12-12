# prompt-generator

`prompt-generator` turns prompt sources written as Lisp data into the Markdown files that coding
agents load: instructions (`CLAUDE.md` or `AGENTS.md`), Agent Skills (`SKILL.md` and its
references), slash commands, subagent definitions, and output styles, in the layout of each agent
the project targets: Claude Code, Codex, or any agent that reads `AGENTS.md`. It runs on SBCL and has no runtime
dependencies.

Prompts edited by hand drift: a section is renamed while another file still points to it, a
skill's `name` stops matching its directory, or a value that configuration also holds, such as a
list of trusted owners, is changed in one place only. `prompt-generator` holds those links as
data and refuses to write output until every one of them resolves.

## What it checks

- A reference to a section of another document names a section that exists, exactly once.
- Each document kind gets the frontmatter its loader needs, and a skill's `name` is its id.
- A fact, a value shared with configuration, is defined once, used at least once, and exported
  as `facts.json`.
- Lists, code blocks, tables, and links are written as forms, and text cannot hide Markdown
  block syntax that would render differently from what the source shows.
- Byte and line limits, and a total budget for the descriptions an agent loads up front.
- Permissions marked as [rules](guide/rules.md) give one verdict in every situation, and the
  situations a project lists as exhaustive each have a rule.
- Phrases the project requires are present, and phrases it forbids are absent.
- The committed Markdown is what the sources generate, with no stray managed files.

[Checks](reference/checks.md) lists every check with its message.

## Start here

- [Getting started](getting-started.md) converts one document and runs the check.
- [Source format](guide/source-format.md) describes every form a source can contain.
- [Workflow](guide/workflow.md) shows how a prompt repository edits, checks, and ships.
