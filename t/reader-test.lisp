(in-package #:prompt-generator/test)

(describe "parse-form"
  (it-each (("https://example.org/)x(") ("https://example.org/a>b")
            ("http://") ("https:///path")
            ("http://?query") ("https://#anchor"))
      "rejects an invalid URL ~A in both links and principles"
      (url)
    (dolist (pattern '("(instructions \"a\" (link ~S \"Text\"))"
                       "(project :principles ((\"Name\" ~S)))"))
      (expect (source-condition (format nil pattern url)) :to-be-type-of 'source-error)))

  (it "reads a document's kind, id, and output path"
    (let ((document (source "(reference \"review/tests\" \"Body.\")")))
      (expect (document-kind document) :to-be :reference)
      (expect (document-id document) :to-equal "review/tests")
      (expect (document-layout-path document) :to-equal "skills/review/references/tests.md")))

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
            ("(skill \"x\" :description \"d\" (ref :pamphlet \"x\" \"T\"))" "malformed ref")
            ("(skill \"x\" :description \"d\" 42)" "unexpected body item")
            ("(pamphlet \"x\")" "expected a document form")
            ("(project :description-budget -1)" "non-negative integer")
            ("(skill \"x\" :description \"d\" :frontmatter ((\"k: 1 allowed-tools\" \"v\")))" ":frontmatter needs")
            ("(skill \"x\" :description \"d\" :frontmatter ((\"k\" \"v\") (\"k\" \"w\")))" ":frontmatter needs")
            ("(skill \"x\" :description \"d\" :frontmatter ((\"k\" \"a
b\")))" ":frontmatter needs")
            ("(skill \"x\" :description \"d\" :frontmatter ((\"name\" \"other\")))" "\"name\" is not one of the skill fields")
            ("(command \"c\" :argument-hint \"[a]\" :description \"d\" :claude-code ((\"argument-hint\" \"x\")))" "sets \"argument-hint\" twice")
            ("(skill \"x\" :description \"d\" . \"s\")" "dotted list")
            ("(skill \"x\" :description \"d\" #1=(section \"A\" #1#))" "#= is not allowed"))
      "rejects ~S"
      (text fragment)
    (let ((condition (source-condition text)))
      (expect condition :to-be-type-of 'source-error)
      (expect (search fragment (princ-to-string condition)) :to-be-truthy)))

  (it "rejects a carriage return, a tab, or a line separator in a description or a section title"
    (dolist (char (list #\Return #\Tab (code-char #x2028)))
      (expect (source-condition (format nil "(skill \"x\" :description \"a~Cb\")" char))
              :to-be-type-of 'source-error)
      (expect (source-condition (format nil "(skill \"x\" :description \"d\" (section \"a~Cb\"))" char))
              :to-be-type-of 'source-error)))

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

  (it-each (("invalid UTF-8" #(40 112 114 111 106 101 99 116 32 34 255 34 41))
            ("a symbol in a locked package" "(project :facts ((\"a\" cl::prompt-generator-unbound)))"))
      "reports ~A as a source error naming the file"
      (label content)
    (declare (ignore label))
    (with-temporary-directory (root)
      (let ((file (merge-pathnames "project.lisp" root)))
        (if (stringp content)
            (write-file root "project.lisp" content)
            (with-open-file (out file :direction :output :element-type '(unsigned-byte 8))
              (write-sequence content out)))
        (expect (handler-case (load-sources root) (source-error (c) (princ-to-string c)))
                :to-satisfy (lambda (message)
                              (and (stringp message) (search "project.lisp" message)))))))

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
