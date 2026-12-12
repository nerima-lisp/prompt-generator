(in-package #:prompt-generator/test)

(describe "parse-form"
  (it "reads a document's kind, id, and output path"
    (let ((document (source "(reference \"review/tests\" \"Body.\")")))
      (expect (document-kind document) :to-be :reference)
      (expect (document-id document) :to-equal "review/tests")
      (expect (document-output-path document) :to-equal "skills/review/references/tests.md")))

  (it-each (("(skill \"x\")" "missing the required option :DESCRIPTION")
            ("(skill \"x\" :description \"d\" :title \"t\")" "unknown option :TITLE")
            ("(skill \"x\" :description \"d\" :description \"e\")" "given twice")
            ("(skill \"x\" :description)" "has no value")
            ("(skill \"x y\" :description \"d\")" "valid id")
            ("(reference \"tests\")" "valid id")
            ("(command \"c\" :argument-hint \"[a]\" :description \"line
break\")" "one-line string")
            ("(instructions \"X\" :max-bytes 0)" "positive integer")
            ("(skill \"x\" :description \"d\" :frontmatter (\"k\" \"v\"))" ":frontmatter needs")
            ("(skill \"x\" :description \"d\" :frontmatter ((\"k\" t)))" ":frontmatter needs")
            ("(skill \"x\" :description \"d\" (section \"A\") \"stray\")" "follows a section")
            ("(skill \"x\" :description \"d\" (section \"two
lines\"))" "one-line title")
            ("(skill \"x\" :description \"d\" (ref :page \"x\" \"T\"))" "malformed ref")
            ("(skill \"x\" :description \"d\" 42)" "unexpected body item")
            ("(page \"x\")" "expected a document form")
            ("(project :description-budget -1)" "non-negative integer"))
      "rejects ~S"
      (text fragment)
    (let ((condition (source-condition text)))
      (expect condition :to-be-type-of 'source-error)
      (expect (search fragment (princ-to-string condition)) :to-be-truthy)))

  (it "never evaluates #. in a source"
    (expect (source-condition "(skill \"x\" :description #.(error \"evaluated\"))")
            :to-be-type-of 'source-error)))

(describe "load-sources"
  (it "reads one form per file and labels documents with their relative path"
    (with-temporary-directory (root)
      (write-file root "skills/a/SKILL.lisp" "(skill \"a\" :description \"A.\")")
      (write-file root "project.lisp" "(project :description-budget 10)")
      (multiple-value-bind (documents project) (load-sources root)
        (expect (mapcar #'document-source-path documents) :to-equal '("skills/a/SKILL.lisp"))
        (expect (prompt-generator::project-description-budget project) :to-be 10))))

  (it "rejects a file with two forms and a second project"
    (with-temporary-directory (root)
      (write-file root "a.lisp" "(project) (project)")
      (expect (handler-case (load-sources root) (source-error (c) (princ-to-string c)))
              :to-satisfy (lambda (message) (search "exactly one form, found 2" message))))
    (with-temporary-directory (root)
      (write-file root "a.lisp" "(project)")
      (write-file root "b.lisp" "(project)")
      (expect (handler-case (load-sources root) (source-error (c) (princ-to-string c)))
              :to-satisfy (lambda (message) (search "a second project form" message))))))
