(in-package #:prompt-generator/test)

(defun write-sources (root &rest entries)
  (loop for (path text) on entries by #'cddr
        do (write-file root path text)))

(defmacro with-project ((source output) &body body)
  `(with-temporary-directory (,source)
     (with-temporary-directory (,output)
       ,@body)))

(defparameter *every-kind*
  (mapcar #'source
          '("(instructions \"main\" \"Text.\")"
            "(skill \"a\" :description \"A.\")"
            "(reference \"a/b\" \"Text.\")"
            "(command \"c\" :argument-hint \"[x]\" :description \"C.\")"
            "(agent \"g\" :description \"G.\")"
            "(output-style \"o\" :description \"O.\")"
            "(rule-file \"r\" \"Text.\")"))
  "One document of each kind, so that every path shape a target writes is in use.")

(describe "managed-output-p"
  (it-each (("skills/a/SKILL.md" t)
            ("skills/a/references/b.md" t)
            ("commands/a.md" t)
            ("agents/a.md" t)
            ("output-styles/a.md" t)
            ("rules/a.md" t)
            ("CLAUDE.md" t)
            ("facts.json" t)
            ("commands/a/SKILL.md" nil)
            ("instructions/CLAUDE.md" nil)
            ("AGENTS.md" nil)
            ("README.md" nil)
            ("skills/a/scripts/run.md" nil)
            ("skills/a/notes.md" nil)
            ("agents/a.txt" nil)
            ("docs/agents/a.md" nil))
      "classifies ~A as ~A under the default target"
      (path expected)
    (expect (and (managed-output-p path *default-targets* *every-kind*) t) :to-be expected))

  (it-each (("codex/AGENTS.md" t)
            ("codex/agents/a.toml" t)
            ("codex/skills/a/agents/openai.yaml" t)
            ("codex/agents/a.md" nil)
            ("pi/AGENTS.md" t)
            ("pi/skills/a/SKILL.md" t)
            ("pi/agents/a.md" nil)
            ("claude/CLAUDE.md" t)
            ("claude/commands/a.md" t)
            ("CLAUDE.md" nil)
            ("other/AGENTS.md" nil))
      "classifies ~A as ~A under named targets"
      (path expected)
    (expect (and (managed-output-p path (list (make-target :claude-code "claude" nil)
                                              (make-target :codex "codex" nil)
                                              (make-target :agents-md "pi" nil))
                                   *every-kind*)
                 t)
            :to-be expected))

  (it-each (("CLAUDE.md" "(skill \"a\" :description \"A.\")" nil)
            ("rules/a.md" "(skill \"a\" :description \"A.\")" nil)
            ("CLAUDE.md" "(output-style \"o\" :description \"O.\")" nil)
            ("CLAUDE.md" "(rule-file \"r\" \"Text.\")" nil)
            ("rules/a.md" "(rule-file \"r\" \"Text.\")" t)
            ("skills/a/SKILL.md" "(instructions \"main\" \"Text.\")" t)
            ("codex/agents/a.toml" "(skill \"a\" :description \"A.\")" t)
            ("codex/skills/a/agents/openai.yaml" "(agent \"g\" :description \"G.\")" t))
      "classifies ~A given only ~A as ~A"
      (path document expected)
    (expect (and (managed-output-p path (list (make-target :claude-code nil nil)
                                              (make-target :codex "codex" nil))
                                   (list (source document)))
                 t)
            :to-be expected)))

(describe "generate-tree"
  (it "rejects a missing input, empty source tree or project alone before pruning"
    (with-project (source output)
      (write-file output "agents/old.md" "keep")
      (dolist (input (list (merge-pathnames "missing/" source) source source))
        (expect (check-tree input output) :to-be-truthy)
        (multiple-value-bind (changes problems) (generate-tree input output)
          (expect changes :to-be nil)
          (expect problems :to-be-truthy))
        (expect (read-file output "agents/old.md") :to-equal "keep")
        (when (eq input source) (write-file source "project.lisp" "(project)")))))

  (it "preflights the last output before writing the first"
    (with-project (source output)
      (write-sources source "agents/a.lisp" "(agent \"a\" :description \"A.\")"
                            "skills/b/SKILL.lisp" "(skill \"b\" :description \"B.\")")
      (write-file output "skills" "occupied")
      (expect (check-tree source output) :to-satisfy (mentions "skills"))
      (multiple-value-bind (changes problems) (generate-tree source output)
        (expect changes :to-be nil)
        (expect problems :to-satisfy (mentions "skills")))
      (expect (read-file output "agents/a.md") :to-be nil)
      (expect (read-file output "skills") :to-equal "occupied")))

  (it "writes each document, then reports nothing to change on a second run"
    (with-project (source output)
      (write-sources source
                     "skills/a/SKILL.lisp" "(skill \"a\" :description \"A.\" (section \"S\" \"Text.\"))"
                     "agents/b.lisp" "(agent \"b\" :description \"B.\" (ref :skill \"a\" \"S\"))")
      (multiple-value-bind (changes problems) (generate-tree source output)
        (expect problems :to-equal '())
        ;; Sources load in path order, so agents/ comes before skills/.
        (expect changes :to-equal '((:write "agents/b.md") (:write "skills/a/SKILL.md"))))
      (expect (read-file output "agents/b.md")
              :to-equal (format nil "---~%name: b~%description: B.~%---~%~%\"S\"~%"))
      (expect (generate-tree source output) :to-equal '())))

  (it "deletes managed files no source produces and keeps unmanaged ones"
    (with-project (source output)
      (write-sources source "agents/b.lisp" "(agent \"b\" :description \"B.\")")
      (write-file output "agents/old.md" "stale")
      (write-file output "README.md" "keep")
      (write-file output "skills/a/scripts/run.md" "keep")
      (expect (generate-tree source output)
              :to-equal '((:write "agents/b.md") (:delete "agents/old.md")))
      (expect (read-file output "agents/old.md") :to-be nil)
      (expect (read-file output "README.md") :to-equal "keep")
      (expect (read-file output "skills/a/scripts/run.md") :to-equal "keep")))

  (it "keeps a hand-written CLAUDE.md and rules when no source has instructions or rule files"
    (with-project (source output)
      (write-sources source "skills/a/SKILL.lisp" "(skill \"a\" :description \"A.\")")
      (write-file output "CLAUDE.md" "mine")
      (write-file output "rules/mine.md" "mine")
      (expect (generate-tree source output) :to-equal '((:write "skills/a/SKILL.md")))
      (expect (read-file output "CLAUDE.md") :to-equal "mine")
      (expect (read-file output "rules/mine.md") :to-equal "mine")))

  (it "deletes a named target's last file of a kind once its source is gone"
    (with-project (source output)
      (write-sources source
                     "project.lisp" "(project :targets ((:codex \"codex\")))"
                     "skills/s/SKILL.lisp" "(skill \"s\" :description \"S.\")")
      (write-file output "codex/agents/b.toml" "stale")
      (expect (generate-tree source output)
              :to-equal '((:write "codex/skills/s/SKILL.md") (:delete "codex/agents/b.toml")))))

  (it "deletes stale files inside a named target's directory"
    (with-project (source output)
      (write-sources source
                     "project.lisp" "(project :targets ((:codex \"codex\")))"
                     "agents/b.lisp" "(agent \"b\" :description \"B.\")")
      (write-file output "codex/agents/old.toml" "stale")
      (expect (generate-tree source output)
              :to-equal '((:write "codex/agents/b.toml") (:delete "codex/agents/old.toml")))))

  (it "writes nothing when a source has a problem"
    (with-project (source output)
      (write-sources source "agents/b.lisp" "(agent \"b\" :description \"B.\" (ref :skill \"x\" \"S\"))")
      (write-file output "agents/old.md" "stale")
      (multiple-value-bind (changes problems) (generate-tree source output)
        (expect changes :to-equal '())
        (expect problems :to-satisfy (mentions "ref to missing skill")))
      (expect (read-file output "agents/old.md") :to-equal "stale")))

  (it "rejects a source whose path does not mirror its output"
    (with-project (source output)
      (write-sources source "elsewhere.lisp" "(agent \"b\" :description \"B.\")")
      (expect (nth-value 1 (generate-tree source output))
              :to-satisfy (mentions "source path should be agents/b.lisp for agent \"b\"")))))

(describe "facts"
  (it "renders a list fact as code spans and writes facts.json"
    (with-project (source output)
      (write-sources source
                     "project.lisp" "(project :facts ((\"owners\" (\"a\" \"b-c\")) (\"prefix\" \"ALLOW=1\")))"
                     "instructions/CLAUDE.lisp"
                     "(instructions \"CLAUDE\" \"Owners (\" (fact \"owners\") \"); use \" (fact \"prefix\") \".\")")
      (expect (nth-value 1 (generate-tree source output)) :to-equal '())
      (expect (read-file output "CLAUDE.md")
              :to-equal (format nil "Owners (`a`, `b-c`); use ALLOW=1.~%"))
      (expect (read-file output "facts.json")
              :to-equal (format nil "{~%  \"owners\": [\"a\", \"b-c\"],~%  \"prefix\": \"ALLOW=1\"~%}~%"))))

  (it "escapes JSON strings"
    (expect (render-facts-json '(("q" "a\"b\\c")))
            :to-equal (format nil "{~%  \"q\": \"a\\\"b\\\\c\"~%}~%")))

  (it "reports an undefined fact and an unused fact"
    (with-project (source output)
      (write-sources source
                     "project.lisp" "(project :facts ((\"unused\" \"x\")))"
                     "agents/b.lisp" "(agent \"b\" :description \"B.\" (fact \"missing\"))")
      (let ((problems (nth-value 1 (generate-tree source output))))
        (expect problems :to-satisfy (mentions "fact \"missing\" is not defined"))
        (expect problems :to-satisfy (mentions "fact \"unused\" is not used")))))

  (it "rejects a fact defined twice or with an empty value"
    (expect (source-condition "(project :facts ((\"a\" \"x\") (\"a\" \"y\")))")
            :to-satisfy (lambda (c) (search "defined twice" (princ-to-string c))))
    (expect (source-condition "(project :facts ((\"a\" ())))")
            :to-satisfy (lambda (c) (search "non-empty" (princ-to-string c))))))

(describe "check-tree"
  (it "reports a missing, a changed, and a stale file, and nothing once generated"
    (with-project (source output)
      (write-sources source
                     "agents/a.lisp" "(agent \"a\" :description \"A.\")"
                     "agents/b.lisp" "(agent \"b\" :description \"B.\")")
      (write-file output "agents/b.md" "edited by hand")
      (write-file output "agents/c.md" "stale")
      (expect (check-tree source output)
              :to-equal '("agents/a.md: missing; run generate"
                          "agents/b.md: differs from its source; run generate"
                          "agents/c.md: no source generates this file"))
      (generate-tree source output)
      (expect (check-tree source output) :to-equal '()))))
