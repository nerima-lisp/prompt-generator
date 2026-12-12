# Lisp API

The command line is the supported interface. These functions, exported from `prompt-generator`,
are what it calls, for use from a REPL or another tool.

| Function | Returns |
|---|---|
| `(parse-form form &optional path)` | The document or project one source form describes. Signals `source-error`. |
| `(document-kind d)`, `(document-id d)`, `(document-layout-path d)`, `(document-source-path d)` | A document's kind keyword, id, path in the source layout (which its source file mirrors with `.lisp`), and source path relative to the source root. |
| `(load-sources directory)` | The documents and the project (or `nil`) read from every `.lisp` file under `directory`. Signals `source-error`. |
| `(validate documents &optional project)` | A list of problem messages; empty when the sources can be generated. |
| `(render-document document)` | The Markdown text of one document. |
| `(render-facts-json facts)` | The text of `facts.json`. |
| `(yaml-scalar value)` | The frontmatter text for a string, `:true`, `:false`, or an integer. |
| `(managed-output-p path targets documents)` | True for a relative path that the facts file or one of TARGETS (a list of targets, such as `*default-targets*`) owns: any shape its format writes inside a named target's directory, or at the root, where `CLAUDE.md` and `rules/*.md` count only while DOCUMENTS include instructions or rule files. `generate` writes or deletes only such paths. |
| `(generate-tree source output)` | Two values: the changes made, as `(:write path)` and `(:delete path)`, and the problems. Nothing is written when there are problems. |
| `(check-tree source output)` | Problems, including every stale or extra managed file; empty when `output` is current. |
| `(run arguments &key stdout stderr)` | The exit status of the command line given as a list of strings. |
| `(main)` | The executable's entry point; exits the process. |

## Conditions

`source-error` is signaled for a source that cannot be read or does not follow the
[source format](../guide/source-format.md). `source-error-path` and `source-error-message`
return its parts; `generate-tree` and `check-tree` report it as a problem instead of signaling.
