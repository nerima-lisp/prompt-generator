# Facts

A fact is a value that both the prompts and something else, typically Nix configuration, depend
on. Defining it once in the project keeps the two from drifting.

```lisp
(project
  :facts (("trusted-github-owners" ("takeokunn" "nerima-lisp"))
          ("override-prefix" "ALLOW_DESTRUCTIVE_GIT=1")))
```

A string fact renders as written. A list fact renders as code spans separated by commas, so
`"In repositories under (" (fact "trusted-github-owners") ")"` produces:

```markdown
In repositories under (`takeokunn`, `nerima-lisp`)
```

## facts.json

When the project defines facts, `generate` also writes `facts.json` at the output root, one key
per fact in definition order:

```json
{
  "trusted-github-owners": ["takeokunn", "nerima-lisp"],
  "override-prefix": "ALLOW_DESTRUCTIVE_GIT=1"
}
```

A Nix consumer that has the prompt repository as an input, here named `ai-prompts`, reads the
same values the prompts state. `facts.json` is committed, so this needs no build during
evaluation (import from derivation):

```nix
owners = (builtins.fromJSON (builtins.readFile "${ai-prompts}/facts.json")).trusted-github-owners;
```

## Rules

- A `(fact "name")` with no definition is an error.
- A defined fact that no document uses is an error, so a fact cannot outlive the prose that
  stated it.
- A name is defined at most once, and a value is a non-empty string or a non-empty list of
  non-empty strings.
