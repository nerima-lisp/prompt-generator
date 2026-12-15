(in-package #:prompt-generator/test)

(defun project-with (&rest constraints)
  (format nil "(project ~{~A~^ ~})" constraints))

(defun structure-problems (project &rest documents)
  (validate (mapcar #'source documents) (source project)))

(defparameter *version-required*
  ":constraints ((constraint \"version\" :kinds (:skill) :verdict :require :subject (:frontmatter \"metadata\" \"version\") \"Releases read it.\"))")

(describe "constraints"
  (it "accepts documents that meet every constraint"
    (expect (structure-problems
             (project-with *version-required*
                           ":exhaustive-kinds (:skill)")
             "(skill \"s\" :description \"d\" :frontmatter ((\"metadata\" ((\"version\" \"1.0.0\")))))")
            :to-equal '()))

  (it "names the file, the constraint, and its reason in a violation"
    (expect (structure-problems (project-with *version-required*)
                                "(skill \"s\" :description \"d\")")
            :to-equal '("skill \"s\" lacks frontmatter field metadata.version, which is required (constraint \"version\": Releases read it.)")))

  (it-each (("(:frontmatter \"effort\")" ":require" ":values (\"high\")" "(\"effort\" \"low\")" "sets frontmatter field effort to \"low\", not one of \"high\"")
            ("(:frontmatter \"model\")" ":forbid" "" "(\"model\" \"opus\")" "sets frontmatter field model, which is forbidden")
            ("(:frontmatter \"effort\")" ":forbid" ":values (\"max\")" "(\"effort\" \"max\")" "sets frontmatter field effort to \"max\", which is forbidden"))
      "checks ~A with ~A ~A against ~A"
      (subject verdict values entry fragment)
    (expect (structure-problems
             (project-with (format nil ":constraints ((constraint \"c\" :kinds (:skill) :verdict ~A :subject ~A ~A \"Why.\"))"
                                   verdict subject values))
             (format nil "(skill \"s\" :description \"d\" :claude-code (~A))" entry))
            :to-satisfy (mentions fragment)))

  (it "checks required, forbidden, and ordered sections and the preamble"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"a\" :kinds (:skill) :verdict :require :subject (:section \"Use\") \"Why.\")
                                         (constraint \"b\" :kinds (:skill) :verdict :forbid :subject (:section \"Notes\") \"Why.\")
                                         (constraint \"c\" :kinds (:skill) :verdict :require :subject (:section-order \"Prepare\" \"Verify\") \"Why.\")
                                         (constraint \"d\" :kinds (:skill) :verdict :forbid :subject (:preamble) \"Why.\"))")
             "(skill \"s\" :description \"d\" \"Intro.\" (section \"Verify\" \"x\") (section \"Prepare\" \"y\") (section \"Notes\" \"z\"))")
            :to-satisfy (lambda (messages)
                          (and (= (length messages) 4)
                               (funcall (mentions "lacks section \"Use\"") messages)
                               (funcall (mentions "has section \"Notes\", which is forbidden") messages)
                               (funcall (mentions "orders its sections \"Verify\", \"Prepare\"") messages)
                               (funcall (mentions "has text before the first section") messages)))))

  (it "limits a constraint to the documents :ids names"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"c\" :kinds (:command) :ids (\"ask\") :verdict :require :subject (:frontmatter \"argument-hint\") :values (\"[question]\") \"Entry point.\"))")
             "(command \"ask\" :argument-hint \"[q]\" :description \"d\")"
             "(command \"qa\" :argument-hint \"[q]\" :description \"d\")")
            :to-equal '("command \"ask\" sets frontmatter field argument-hint to \"[q]\", not one of \"[question]\" (constraint \"c\": Entry point.)")))

  (it "requires exactly the documents a documents subject names"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"c\" :kinds (:command) :verdict :require :subject (:documents \"ask\" \"qa\") \"Entry points.\"))")
             "(command \"ask\" :argument-hint \"[q]\" :description \"d\")"
             "(command \"new\" :argument-hint \"[q]\" :description \"d\")")
            :to-equal '("no command \"qa\" exists (constraint \"c\": Entry points.)"
                        "command \"new\" is not one of \"ask\", \"qa\" (constraint \"c\": Entry points.)"))))

(describe "constraint declarations"
  (it-each ((":kinds (:agent) :verdict :require :subject (:frontmatter \"allowed-tools\")" "which Claude Code does not read in a agent")
            (":kinds (:instructions) :verdict :require :subject (:frontmatter \"paths\")" "it has no frontmatter")
            (":kinds (:skill) :verdict :forbid :subject (:frontmatter \"description\")" "which the generator writes for every skill")
            (":kinds (:skill) :verdict :require :subject (:frontmatter \"effort\") :values (\"extreme\")" "value \"extreme\" for a skill needs one of")
            (":kinds (:agent) :verdict :require :subject (:frontmatter \"experimental\" \"ttl\")" "frontmatter field experimental.ttl")
            (":kinds (:skill) :verdict :require :subject (:section \"A\") :values (\"x\")" ":values applies only to a frontmatter subject")
            (":kinds (:skill) :verdict :forbid :subject (:section-order \"A\" \"B\")" "can only be required")
            (":kinds (:skill) :ids (\"s\") :verdict :require :subject (:documents \"s\")" ":ids does not apply"))
      "rejects ~A"
      (options fragment)
    (expect (structure-problems (project-with (format nil ":constraints ((constraint \"c\" ~A \"Why.\"))" options)))
            :to-satisfy (mentions fragment)))

  (it-each (("(:frontmatter \"model\")" ":require" "" ":forbid" "" "requires what the other forbids")
            ("(:frontmatter \"effort\")" ":require" ":values (\"low\")" ":forbid" ":values (\"low\" \"max\")" "requires only values that the other forbids")
            ("(:frontmatter \"effort\")" ":require" ":values (\"low\")" ":require" ":values (\"max\")" "requires values that the other excludes")
            ("(:section \"A\")" ":require" "" ":forbid" "" "requires what the other forbids")
            ("(:preamble)" ":require" "" ":forbid" "" "requires what the other forbids"))
      "reports a conflict on ~A between ~A ~A and ~A ~A"
      (subject va xa vb xb fragment)
    (expect (structure-problems
             (project-with (format nil ":constraints ((constraint \"a\" :kinds (:skill) :verdict ~A :subject ~A ~A \"Why.\") (constraint \"b\" :kinds (:skill :agent) :verdict ~A :subject ~A ~A \"Why.\"))"
                                   va subject xa vb subject xb)))
            :to-satisfy (mentions (format nil "constraints \"a\" and \"b\" cannot both hold: one ~A" fragment))))

  (it-each (("(:frontmatter \"effort\")" ":values (\"low\")" ":values (\"max\")")
            ("(:frontmatter \"effort\")" ":values (\"low\" \"high\")" ":values (\"low\")"))
      "accepts a require with ~A ~A and a forbid with ~A that leave a value"
      (subject xa xb)
    (expect (structure-problems
             (project-with (format nil ":constraints ((constraint \"a\" :kinds (:skill) :verdict :require :subject ~A ~A \"Why.\") (constraint \"b\" :kinds (:skill) :verdict :forbid :subject ~A ~A \"Why.\"))"
                                   subject xa subject xb)))
            :to-equal '()))

  (it "reports section orders that disagree and document sets that differ"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"a\" :kinds (:skill) :verdict :require :subject (:section-order \"A\" \"B\") \"Why.\")
                                         (constraint \"b\" :kinds (:skill) :verdict :require :subject (:section-order \"B\" \"C\" \"A\") \"Why.\")
                                         (constraint \"c\" :kinds (:command) :verdict :require :subject (:documents \"ask\") \"Why.\")
                                         (constraint \"d\" :kinds (:command) :verdict :require :subject (:documents \"ask\" \"qa\") \"Why.\"))"))
            :to-satisfy (lambda (messages)
                          (and (funcall (mentions "one orders \"A\" and \"B\" the other way") messages)
                               (funcall (mentions "one requires a different set of documents") messages)))))

  (it "ignores constraints whose scopes do not overlap"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"a\" :kinds (:command) :ids (\"ask\") :verdict :require :subject (:frontmatter \"model\") \"Why.\")
                                         (constraint \"b\" :kinds (:command) :ids (\"qa\") :verdict :forbid :subject (:frontmatter \"model\") \"Why.\"))"))
            :to-equal '()))

  (it "reports a constraint id declared twice"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"a\" :kinds (:skill) :verdict :require :subject (:preamble) \"Why.\")
                                         (constraint \"a\" :kinds (:agent) :verdict :require :subject (:preamble) \"Why.\"))"))
            :to-satisfy (mentions "constraint \"a\" is declared twice")))

  (it-each (("(constraint \"c\" :kinds (:skill) :verdict :require :subject (:preamble))" "needs one string that gives its reason")
            ("(constraint \"c\" :kinds (:skill) :verdict :ask :subject (:preamble) \"Why.\")" "needs :verdict :require or :forbid")
            ("(constraint \"c\" :kinds (:pamphlet) :verdict :require :subject (:preamble) \"Why.\")" "needs :kinds")
            ("(constraint \"c\" :kinds (:skill) :verdict :require :subject (:heading \"A\") \"Why.\")" "needs :subject")
            ("(constraint \"c\" :kinds (:skill) :verdict :require :subject (:section-order \"A\") \"Why.\")" "needs :subject")
            ("(constraint \"c\" :kinds (:skill) :ids (\"a/b\") :verdict :require :subject (:preamble) \"Why.\")" ":ids needs"))
      "rejects ~A"
      (form fragment)
    (let ((condition (source-condition (format nil "(project :constraints (~A))" form))))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil))))

(describe "exhaustive kinds"
  (it "reports a listed kind without a constraint that covers all its documents"
    (expect (structure-problems
             (project-with ":exhaustive-kinds (:skill :agent)"
                           ":constraints ((constraint \"c\" :kinds (:agent) :ids (\"a\") :verdict :require :subject (:preamble) \"Why.\"))"))
            :to-satisfy (lambda (messages)
                          (and (funcall (mentions ":exhaustive-kinds lists :skill, but no constraint covers every skill") messages)
                               (funcall (mentions ":exhaustive-kinds lists :agent") messages)))))

  (it "reports documents of a kind that :exhaustive-kinds leaves out"
    (expect (structure-problems (project-with *version-required* ":exhaustive-kinds (:skill)")
                                "(agent \"a\" :description \"d\")")
            :to-equal '("agent documents exist, but :exhaustive-kinds leaves :agent out"))))

(describe "documents and target blocks"
  (it "reports a required document that a constraint over the same kinds forbids"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"a\" :kinds (:command) :verdict :require :subject (:documents \"x\") \"Why.\") (constraint \"b\" :kinds (:skill :command) :verdict :forbid :subject (:documents \"x\") \"Why.\"))"))
            :to-satisfy (mentions "constraints \"a\" and \"b\" cannot both hold: one requires \"x\", which the other forbids")))

  (it "accepts a required document that another kind satisfies when one kind is forbidden"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"a\" :kinds (:skill :command) :verdict :require :subject (:documents \"x\") \"Why.\") (constraint \"b\" :kinds (:command) :verdict :forbid :subject (:documents \"x\") \"Why.\"))")
             "(skill \"x\" :description \"d\")")
            :to-equal '()))

  (it "reports a forbidden document that exists"
    (expect (structure-problems
             (project-with ":constraints ((constraint \"a\" :kinds (:agent) :verdict :forbid :subject (:documents \"old\") \"Retired.\"))")
             "(agent \"old\" :description \"d\")")
            :to-satisfy (mentions "agent \"old\" exists")))

  (it-each ((":codex ((\"model\" \"gpt-x\"))" "sets frontmatter field model in its :codex block, which is forbidden")
            (":claude-code ((\"model\" \"opus\"))" "sets frontmatter field model, which is forbidden"))
      "forbids a field that ~A sets"
      (block fragment)
    (expect (structure-problems
             (project-with ":constraints ((constraint \"no-model\" :kinds (:agent) :verdict :forbid :subject (:frontmatter \"model\") \"Why.\"))")
             (format nil "(agent \"a\" :description \"d\" ~A)" block))
            :to-satisfy (mentions fragment))))

(describe "forbidden fields in the pi block"
  (it "reports a forbidden field that the :pi block sets"
    (expect (structure-problems
             (project-with ":targets ((:pi \"pi\"))"
                           ":constraints ((constraint \"c\" :kinds (:skill) :verdict :forbid :subject (:frontmatter \"disable-model-invocation\") \"Why.\"))")
             "(skill \"s\" :description \"d\" :pi ((\"disable-model-invocation\" :true)))")
            :to-satisfy (mentions "sets frontmatter field disable-model-invocation in its :pi block, which is forbidden"))))
