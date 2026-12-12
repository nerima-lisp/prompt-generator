# Rules

Instructions often state the same permission in several places: a top-level file says what needs
the user's approval, and a skill restates part of it. When one copy changes, the copies can
disagree, and an agent that reads both has no way to tell which one holds. A `rule` form marks a
permission in the text so that generating finds such disagreements, and finds a rule that only
repeats another.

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

The text is any inline parts, such as strings, `ref`, `fact`, and `principle`; a rule cannot hold another
rule.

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

- Every rule must decide something. A rule that an applying rule overrides in every situation
  where it applies is reported as `rule "r" is overridden wherever it applies, so it decides
  nothing`. A rule whose verdict another rule already gives in every situation where the first
  one wins is reported as repeating that rule; when the repeating rule has `:overrides`, the message
  says to move them to the rule that stays. Of two rules that win the same situations with the same
  verdict, the later one is reported. Two rules with the same verdict may still overlap when each
  decides some situation the other does not.

A restated rule is a second copy of a decision. When the decision changes, an edit can update one
copy and miss the other, and the two copies then disagree. To mention the rule in another
document, write a `ref` to the section that holds it.

`:overrides` is checked too: its target must exist, be about the same action, and apply in at
least one situation together with the rule that overrides it, and overrides cannot form a cycle.

## Phrases

Some text matters word for word, because a tool or another document depends on it, or because
it replaced wording that must not come back. The project lists both:

```lisp
(project
  :require ((:skill "testing" "observe the property fail on each"))
  :forbid ("git range-diff"
           ("when needed" :reason "Name the condition instead."
            :except ((:skill "investigation" "The depth is left to the agent.")))))
```

`:require` entries are `(kind "id" "phrase")`, and the document must contain the phrase. Both
compare the rendered Markdown ignoring case and treating each run of spaces and line breaks as
one space, so rewrapping a paragraph does not change the result.

No `:require` or `:forbid` phrase may be blank. A `:require` phrase may appear inside a longer
word. A `:forbid` phrase must not appear in any generated document, and an end of it that is a
letter, a digit, or `_` matches only at a word boundary: `"only"` does not match "commonly",
while `"—"`, which has no such end, matches anywhere.

A `:forbid` entry may also be a list, in which `:reason` is required and is repeated in every
message. `:except` lists `(kind "id" "reason")` entries for documents that may keep the phrase.
An exception that names a missing document, or a document that no longer contains the phrase, is
reported.
