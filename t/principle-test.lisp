(in-package #:prompt-generator/test)

(defparameter *principle-project*
  "(project :principles ((\"Parse, don't validate\" \"https://lexi-lambda.github.io/blog/2019/11/05/parse-don-t-validate/\")))")

(defun principle-problems (project &rest documents)
  (validate (mapcar #'source documents) (source project)))

(describe "principle"
  (it "renders a declared principle as a link to its source"
    (let ((prompt-generator::*principles*
            '(("Parse, don't validate" "https://lexi-lambda.github.io/blog/2019/11/05/parse-don-t-validate/"))))
      (expect (render "(skill \"s\" :description \"d\" \"Apply \" (principle \"Parse, don't validate\") \".\")")
              :to-equal (format nil "---~%name: s~%description: d~%---~%~%Apply [Parse, don't validate](https://lexi-lambda.github.io/blog/2019/11/05/parse-don-t-validate/).~%"))))

  (it "renders a cited principle as a link in the generated file"
    (with-temporary-directory (root)
      (let ((source (merge-pathnames "src/" root))
            (output (merge-pathnames "out/" root)))
        (write-file source "project.lisp" *principle-project*)
        (write-file source "skills/s/SKILL.lisp"
                    "(skill \"s\" :description \"d\" \"Apply \" (principle \"Parse, don't validate\") \".\")")
        (expect (nth-value 1 (generate-tree source output)) :to-equal '())
        (expect (search "Apply [Parse, don't validate](https://lexi-lambda.github.io/blog/2019/11/05/parse-don-t-validate/)."
                        (read-file output "skills/s/SKILL.md"))
                :not :to-be nil))))

  (it "accepts a project whose principles are all cited"
    (expect (principle-problems *principle-project*
                                "(skill \"s\" :description \"d\" \"Apply \" (principle \"Parse, don't validate\") \".\")")
            :to-equal '()))

  (it-each (("(principle \"Postel's law\")" "principle \"Postel's law\" is not declared in the project")
            ("(principle \"parse, don't validate\")" "the declared name is \"Parse, don't validate\""))
      "rejects the citation ~A"
      (citation fragment)
    (expect (principle-problems *principle-project*
                                (format nil "(skill \"s\" :description \"d\" ~A \" \" (principle \"Parse, don't validate\"))" citation))
            :to-satisfy (mentions fragment)))

  (it "rejects a declared principle no document cites"
    (expect (principle-problems *principle-project* "(skill \"s\" :description \"d\" \"Body.\")")
            :to-equal '("principle \"Parse, don't validate\" is not cited by any document")))

  (it-each (("(project :principles ((\"P\")))" "needs a one-line name")
            ("(project :principles ((\"P\" \"ftp://x\")))" "needs a one-line name")
            ("(project :principles ((\"[P]\" \"https://x\")))" "without brackets")
            ("(project :principles ((\"P\" \"https://x\") (\"p\" \"https://y\")))" "declared twice")
            ("(project :principles \"P\")" ":principles needs")
            ("(skill \"s\" :description \"d\" (principle))" "malformed principle")
            ("(skill \"s\" :description \"d\" (principle \"P\" \"Q\"))" "malformed principle"))
      "rejects the malformed ~A"
      (text fragment)
    (let ((condition (source-condition text)))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil))))

(describe ":unique-sentence-words"
  (let ((sentence "Run the canonical gate before you push the branch."))
    (it "rejects a sentence of the minimum length that two documents share, ignoring case and wrapping"
      (expect (principle-problems "(project :unique-sentence-words 9)"
                                  (format nil "(skill \"a\" :description \"d\" ~S)" sentence)
                                  (format nil "(skill \"b\" :description \"d\" \"First. ~A\")"
                                          (substitute #\Newline #\Space (string-upcase sentence) :count 1)))
              :to-equal
              (list (format nil "skill \"b\" repeats a sentence of skill \"a\": ~S; keep it in one document and refer to it from the other"
                            (string-downcase sentence)))))

    (it-each (("a shorter sentence" "(project :unique-sentence-words 10)")
              ("no limit" "(project)"))
        "accepts a shared sentence with ~A"
        (label project)
      (declare (ignore label))
      (expect (principle-problems project
                                  (format nil "(skill \"a\" :description \"d\" ~S)" sentence)
                                  (format nil "(skill \"b\" :description \"d\" ~S)" sentence))
              :to-equal '())))

  (it-each (("after a heading" "(section \"Alpha\" \"Always run the full gate before pushing code.\")")
            ("in a list item" "(ul \"Always run the full gate before pushing code.\" \"Then wait.\")")
            ("before a closing quote" "\"\\\"Always run the full gate before pushing code.\\\" Then left.\"")
            ("before a closing parenthesis" "\"(Always run the full gate before pushing code.) Then wait.\""))
      "finds a repeated sentence ~A"
      (label body)
    (declare (ignore label))
    (expect (principle-problems "(project :unique-sentence-words 5)"
                                (format nil "(skill \"a\" :description \"d\" ~A)" body)
                                "(skill \"b\" :description \"d\" \"First. Always run the full gate before pushing code.\")")
            :to-satisfy (mentions "skill \"b\" repeats a sentence of skill \"a\"")))

  (it-each (("an abbreviation" "\"Use tools e.g. alpha beta gamma delta epsilon zeta.\""
                               "\"Prefer e.g. alpha beta gamma delta epsilon zeta.\"")
            ("an abbreviation before a capital" "\"Use tools e.g. Alpha beta gamma delta epsilon zeta.\""
                                                "\"Prefer e.g. Alpha beta gamma delta epsilon zeta.\"")
            ("a code block" "(code-block :language \"sh\" \"make test all the things now\")"
                            "(code-block :language \"sh\" \"make test all the things now\")")
            ("a table" "(table :columns (\"Alpha beta gamma delta epsilon\") (row \"x\"))"
                       "(table :columns (\"Alpha beta gamma delta epsilon\") (row \"y\"))"))
      "does not count ~A as a shared sentence"
      (label a b)
    (declare (ignore label))
    (expect (principle-problems "(project :unique-sentence-words 5)"
                                (format nil "(skill \"a\" :description \"d\" ~A)" a)
                                (format nil "(skill \"b\" :description \"d\" ~A)" b))
            :to-equal '()))

  (it "rejects a limit that is not a positive integer"
    (let ((condition (source-condition "(project :unique-sentence-words 0)")))
      (expect condition :not :to-be nil)
      (expect (search ":unique-sentence-words needs" (source-error-message condition)) :not :to-be nil))))
