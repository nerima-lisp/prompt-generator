# Rules

Instructions often state the same permission in several places: a top-level file says what needs
the user's approval, and a skill restates part of it. When one copy changes, the copies can
disagree, and an agent that reads both has no way to tell which one holds. A `rule` form marks a
permission in the text so that generating finds such disagreements.

```lisp
(instructions "CLAUDE"
  (section "hard_rules"
    "In repositories under other owners, "
    (rule "other-push-default" :action :push :when ((:owner :other) (:branch :default)) :verdict :ask
      "get approval before pushing to the default branch")
    "."))
```

A rule renders its text in place, like any other inline parts, so wrapping existing text in a
rule leaves the Markdown unchanged. The options tell the checker what the text means:

| Option | Value |
|---|---|
| `:action` | The action the rule is about, a keyword the project declares. |
| `:when` | The situations it covers, as `(:dimension :value ...)` entries. A dimension it leaves out covers every value. Optional. |
| `:verdict` | `:allow` (go ahead without asking), `:ask` (get approval first), or `:forbid`. |
| `:overrides` | Ids of rules this one wins against where both apply. Optional. |

The text is strings, `ref`, and `fact` parts; a rule cannot hold another rule.

## Vocabulary

The project declares the actions and the dimensions of a situation. A rule or an `:exhaustive`
scope that names anything else is reported.

```lisp
(project
  :actions (:push :release)
  :dimensions ((:owner :own :other)
               (:branch :default :shared :private)
               (:history :fast-forward :rewrite))
  :exhaustive ((:push (:owner :other)) :release))
```

## What is checked

For each action, the checker goes through every situation: every combination of one value for
each dimension that a rule for that action, or its `:exhaustive` entry, mentions. In each
situation it takes the rules that apply and drops those that an applying rule overrides.

- The remaining rules must give one verdict. Otherwise generating fails and names the two rules
  and the first situation where they disagree:

  ```text
  rules "own-push-default" in instructions/CLAUDE.lisp (allow) and "jj-push" in skills/jujutsu/SKILL.lisp (ask) disagree on :PUSH when owner=own, branch=default, history=fast-forward; give the one that should win :overrides
  ```

  Either narrow `:when` so that the rules no longer meet, or add `:overrides` to the rule that
  should win.
- An `:exhaustive` entry names an action, alone or with conditions in the form `:when` takes.
  Every situation those conditions admit needs a rule for the action; a situation without one
  is reported as `:PUSH has no rule when owner=other, branch=private`.

Two rules with the same verdict may overlap; restating a rule in another document is expected.

`:overrides` is checked too: its target must exist, be about the same action, and apply in at
least one situation together with the rule that overrides it, and overrides cannot form a cycle.

## Phrases

Some text matters word for word, because a tool or another document depends on it, or because
it replaced wording that must not come back. The project lists both:

```lisp
(project
  :require ((:skill "testing" "observe the property fail on each"))
  :forbid ("git range-diff"))
```

`:require` entries are `(kind "id" "phrase")`, and the document must contain the phrase.
`:forbid` phrases must not appear in any generated document, and no phrase may be blank. Both
compare the rendered Markdown ignoring case and treating each run of spaces and line breaks as
one space, so rewrapping a paragraph does not change the result.
