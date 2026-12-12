(in-package #:prompt-generator/test)

(defparameter *three-targets*
  "(project :targets ((:claude-code \"claude\") (:codex \"codex\" :output-style \"o\") (:agents-md \"pi\" :output-style \"o\")))")

(defparameter *target-sources*
  '("(instructions \"main\" (section \"Rules\" \"Ask first.\"))"
    "(instructions \"note\" :targets (\"codex\") (section \"Codex\" \"Use spawn_agent.\"))"
    "(skill \"s\" :description \"Skill.\" :frontmatter ((\"metadata\" ((\"version\" \"1\")))) (link (:reference \"s/r\") \"the reference\") \".\")"
    "(reference \"s/r\" \"Detail.\")"
    "(command \"c\" :argument-hint \"[x]\" :description \"Command.\" :claude-code ((\"disable-model-invocation\" :true)) :codex ((\"policy\" ((\"allow_implicit_invocation\" :false)))) \"Do it.\")"
    "(agent \"a\" :description \"Agent.\" :targets (\"claude\" \"codex\") :claude-code ((\"model\" \"sonnet\")) :codex ((\"model_reasoning_effort\" \"medium\")) \"Say \\\"hi\\\".\")"
    "(output-style \"o\" :description \"Style.\" :claude-code ((\"keep-coding-instructions\" :true)) \"Be brief.\" (section \"Lists\" \"Use them.\"))"))

(defun target-outputs-of (project &rest documents)
  (let ((project (source project)))
    (prompt-generator::outputs (mapcar #'source documents) project)))

(defun target-problems (project &rest documents)
  (validate (mapcar #'source documents) (source project)))

(defun output-text (outputs path)
  (cdr (assoc path outputs :test #'string=)))

(describe "targets"
  (it "accepts the sources and writes each target's layout"
    (expect (apply #'target-problems *three-targets* *target-sources*) :to-equal '())
    (expect (mapcar #'car (apply #'target-outputs-of *three-targets* *target-sources*))
            :to-equal '("claude/CLAUDE.md" "claude/skills/s/SKILL.md"
                        "claude/skills/s/references/r.md" "claude/commands/c.md"
                        "claude/agents/a.md" "claude/output-styles/o.md"
                        "codex/AGENTS.md" "codex/skills/s/SKILL.md"
                        "codex/skills/s/references/r.md" "codex/skills/c/SKILL.md"
                        "codex/skills/c/agents/openai.yaml" "codex/agents/a.toml"
                        "pi/AGENTS.md" "pi/skills/s/SKILL.md" "pi/skills/s/references/r.md"
                        "pi/skills/c/SKILL.md")))

  (it "writes Claude Code's fields only for Claude Code"
    (let ((outputs (apply #'target-outputs-of *three-targets* *target-sources*)))
      (expect (output-text outputs "claude/commands/c.md")
              :to-equal (format nil "---~%argument-hint: [x]~%description: Command.~%~
disable-model-invocation: true~%---~%~%Do it.~%"))
      (expect (output-text outputs "codex/skills/c/SKILL.md")
              :to-equal (format nil "---~%name: c~%description: Command.~%---~%~%Do it.~%"))
      (expect (output-text outputs "pi/skills/s/SKILL.md")
              :to-equal (format nil "---~%name: s~%description: Skill.~%metadata:~%  version: \"1\"~%---~%~%~
[the reference](references/r.md).~%"))
      (expect (output-text outputs "codex/skills/c/agents/openai.yaml")
              :to-equal (format nil "policy:~%  allow_implicit_invocation: false~%"))))

  (it "writes a Codex agent as TOML with its body as the developer instructions"
    (expect (output-text (apply #'target-outputs-of *three-targets* *target-sources*)
                         "codex/agents/a.toml")
            :to-equal (format nil "name = \"a\"~%description = \"Agent.\"~%~
model_reasoning_effort = \"medium\"~%developer_instructions = \"Say \\\"hi\\\".\\n\"~%")))

  (it "joins a target's instruction documents and appends the output style it names"
    (let ((outputs (apply #'target-outputs-of *three-targets* *target-sources*)))
      (expect (output-text outputs "claude/CLAUDE.md")
              :to-equal (format nil "## Rules~%~%Ask first.~%"))
      (expect (output-text outputs "codex/AGENTS.md")
              :to-equal (format nil "## Rules~%~%Ask first.~%~%## Codex~%~%Use spawn_agent.~%~%~
## Output style~%~%Be brief.~%~%### Lists~%~%Use them.~%"))
      (expect (output-text outputs "pi/AGENTS.md")
              :to-equal (format nil "## Rules~%~%Ask first.~%~%## Output style~%~%Be brief.~%~%~
### Lists~%~%Use them.~%"))))

  (it "writes pi's fields only for pi"
    (let ((outputs (target-outputs-of "(project :targets ((:pi \"pi\") (:agents-md \"dsh\")))"
                                      "(command \"c\" :argument-hint \"[x]\" :description \"d\" :pi ((\"disable-model-invocation\" :true)))")))
      (expect (output-text outputs "pi/skills/c/SKILL.md")
              :to-equal (format nil "---~%name: c~%description: d~%disable-model-invocation: true~%---~%"))
      (expect (output-text outputs "dsh/skills/c/SKILL.md")
              :to-equal (format nil "---~%name: c~%description: d~%---~%"))))

  (it "rejects pi fields that no pi target writes"
    (expect (target-problems "(project :targets ((:agents-md \"dsh\")))"
                             "(skill \"s\" :description \"d\" :pi ((\"disable-model-invocation\" :true)))")
            :to-satisfy (mentions ":pi sets fields, but no :pi target writes this document")))

  (it "writes Claude Code's layout at the output root when the project declares no targets"
    (expect (mapcar #'car (target-outputs-of "(project)" "(command \"c\" :argument-hint \"[x]\" :description \"d\")"
                                             "(instructions \"main\" \"Hi.\")"))
            :to-equal '("CLAUDE.md" "commands/c.md")))

  (it-each (("(agent \"a\" :description \"d\" :targets (\"nobody\"))"
             ":targets names \"nobody\", which the project does not declare")
            ("(agent \"a\" :description \"d\" :targets (\"pi\"))"
             ":targets names \"pi\", whose format :agents-md does not write a agent")
            ("(output-style \"x\" :description \"d\" :targets (\"codex\"))"
             "does not write a output-style unless the target names it as its :output-style")
            ("(skill \"s\" :description \"d\" :targets (\"pi\") :claude-code ((\"effort\" \"high\")))"
             ":claude-code sets fields, but no :claude-code target writes this document")
            ("(skill \"s\" :description \"d\" :targets (\"claude\") :codex ((\"policy\" ((\"allow_implicit_invocation\" :false)))))"
             ":codex sets fields, but no :codex target writes this document")
            ("(skill \"s\" :description \"d\" \"Fix \" (argument) \".\")"
             "uses Claude Code substitutions, which target \"codex\", target \"pi\" would leave as text")
            ("(skill \"s\" :description \"d\" :targets (\"claude\"))"
             "target \"codex\" writes this reference but not its skill")
            ("(skill \"c\" :description \"d\")"
             "target \"codex\" writes codex/skills/c/SKILL.md for two documents")
            ("(instructions \"extra\" (section \"Output style\" \"x\"))"
             "target \"codex\"'s instruction file has two sections titled \"Output style\""))
      "rejects ~A"
      (text fragment)
    (expect (target-problems *three-targets*
                             "(output-style \"o\" :description \"d\" \"Style.\")"
                             "(reference \"s/r\" \"Detail.\")"
                             "(skill \"t\" :description \"d\" :targets (\"claude\"))"
                             "(command \"c\" :argument-hint \"[x]\" :description \"d\")"
                             text)
            :to-satisfy (mentions fragment)))

  (it "rejects a link to a document a target does not write"
    (expect (target-problems *three-targets*
                             "(output-style \"o\" :description \"d\" \"Style.\")"
                             "(skill \"t\" :description \"d\" :targets (\"claude\"))"
                             "(skill \"s\" :description \"d\" (link (:skill \"t\") \"t\"))")
            :to-satisfy (mentions "links to skill \"t\", which target \"codex\" does not write")))

  (it "rejects a document no target writes and a missing output style"
    (let ((problems (target-problems "(project :targets ((:codex \"codex\" :output-style \"gone\")))"
                                     "(output-style \"o\" :description \"d\" \"Style.\")")))
      (expect problems :to-satisfy (mentions "no target writes this output-style"))
      (expect problems :to-satisfy (mentions "target \"codex\" names missing output style \"gone\""))))

  (it-each (("(project :targets ((:cursor \"c\")))" "is not (<format> \"<name>\"")
            ("(project :targets ((:codex \"a b\")))" "is not (<format> \"<name>\"")
            ("(project :targets ((:claude-code \"c\" :output-style \"o\")))" "Claude Code reads output styles itself")
            ("(project :targets ((:codex \"x\") (:agents-md \"x\")))" ":targets names a target twice"))
      "rejects the project ~A"
      (text fragment)
    (expect (source-error-message (source-condition text)) :to-satisfy
            (lambda (message) (search fragment message))))

  (it-each (("(agent \"a\" :description \"d\" :codex ((\"model_reasoning_effort\" \"huge\")))" "needs one of")
            ("(agent \"a\" :description \"d\" :codex ((\"sandbox_mode\" \"read-only\")))" "is not one of the agent fields Codex reads")
            ("(skill \"s\" :description \"d\" :codex ((\"policy\" ((\"allow\" :false)))))" "has field \"allow\"")
            ("(skill \"s\" :description \"d\" :claude-code ((\"license\" \"MIT\")))" "is an Agent Skills field; write it in :frontmatter")
            ("(skill \"s\" :description \"d\" :frontmatter ((\"effort\" \"high\")))" "is not one of the skill fields the Agent Skills specification defines")
            ("(skill \"s\" :description \"d\" :frontmatter ((\"metadata\" ((\"version\" 1)))))" "with string values")
            ("(output-style \"o\" :description \"d\" :codex ((\"model\" \"x\")))" "unknown option :CODEX")
            ("(skill \"s\" :description \"d\" :targets ())" ":targets needs a list of distinct target names")
            ("(skill \"s\" :description \"d\" :pi ((\"model\" \"x\")))" "is not one of the skill fields pi reads beyond the Agent Skills fields"))
      "rejects the document ~A"
      (text fragment)
    (expect (source-error-message (source-condition text)) :to-satisfy
            (lambda (message) (search fragment message)))))

(describe "toml-string"
  (it-each (("plain" "\"plain\"")
            ("a\"b\\c" "\"a\\\"b\\\\c\"")
            (#.(format nil "x~%~Cy" #\Tab) "\"x\\n\\ty\"")
            (#.(string (code-char 7)) "\"\\u0007\""))
      "writes ~S as ~A"
      (text expected)
    (expect (prompt-generator::toml-string text) :to-equal expected)))

(describe "Claude Code checks on other targets"
  (it "accepts text Claude Code would substitute in a document only other targets write"
    (expect (target-problems *three-targets*
                             "(output-style \"o\" :description \"d\" \"Style.\")"
                             "(skill \"s\" :description \"d\" :targets (\"codex\") \"Costs $1.\")")
            :to-equal '()))

  (it "rejects that text in a document a Claude Code target writes"
    (expect (target-problems *three-targets*
                             "(output-style \"o\" :description \"d\" \"Style.\")"
                             "(skill \"s\" :description \"d\" \"Costs $1.\")")
            :to-satisfy (mentions "has $1, which Claude Code replaces")))

  (it "rejects a shell block in a document a non-Claude target writes"
    (expect (target-problems *three-targets*
                             "(output-style \"o\" :description \"d\" \"Style.\")"
                             "(skill \"s\" :description \"d\" (shell-block \"ls\"))")
            :to-satisfy (mentions "uses Claude Code substitutions")))

  (it "rejects an output style whose :targets leaves out the target that names it"
    (expect (target-problems "(project :targets ((:claude-code \"cl\") (:codex \"c\" :output-style \"o\")))"
                             "(output-style \"o\" :description \"d\" :targets (\"cl\") \"Style.\")")
            :to-satisfy (mentions "target \"c\" names output style \"o\", whose :targets leaves it out")))

  (it "rejects target names that differ only in case"
    (expect (source-error-message (source-condition "(project :targets ((:codex \"A\") (:agents-md \"a\")))"))
            :to-satisfy (lambda (message) (search ":targets names a target twice" message))))

  (it "accepts every Codex reasoning effort, including ultra"
    (expect (source-condition "(agent \"a\" :description \"d\" :codex ((\"model_reasoning_effort\" \"ultra\")))")
            :to-be nil))

  (it "accepts a 500-character compatibility and rejects 501"
    (expect (source-condition (format nil "(skill \"s\" :description \"d\" :frontmatter ((\"compatibility\" ~S)))"
                                      (make-string 500 :initial-element #\a)))
            :to-be nil)
    (expect (source-condition (format nil "(skill \"s\" :description \"d\" :frontmatter ((\"compatibility\" ~S)))"
                                      (make-string 501 :initial-element #\a)))
            :not :to-be nil)))

(describe "Claude Code checks on code blocks"
  (it "accepts a code block Claude Code would substitute in a document only other targets write"
    (expect (target-problems *three-targets*
                             "(output-style \"o\" :description \"d\" \"Style.\")"
                             "(skill \"s\" :description \"d\" :targets (\"codex\") (code-block :language \"sh\" \"echo $1\"))")
            :to-equal '())))
