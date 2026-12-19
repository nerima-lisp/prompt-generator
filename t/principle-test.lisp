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

(defvar *sentence-reached* (make-hash-table :test #'equal))

(defun sentence-reach (class)
  (incf (gethash class *sentence-reached* 0)))

(describe ":max-sentence-words"
  (it "reports a longer sentence with its count and first words"
    (expect (principle-problems "(project :max-sentence-words 3)"
                                "(skill \"s\" :description \"d\" \"Run the whole gate now.\")")
            :to-equal '("skill \"s\" has a sentence of 5 words, over :max-sentence-words 3: \"run the whole gate now.\"")))

  (it "shows only the first 12 words of a long sentence"
    (expect (principle-problems "(project :max-sentence-words 12)"
                                "(skill \"s\" :description \"d\" \"A b c d e f g h i j k l m.\")")
            :to-satisfy (mentions "13 words, over :max-sentence-words 12: \"a b c d e f g h i j k l ...\"")))

  (it-property "reports a sentence exactly when it has more words than the limit"
      ((limit (gen-integer :min 2 :max 10))
       (offset (gen-integer :min -1 :max 1)))
    (let ((count (+ limit offset)))
      (sentence-reach (format nil "limit ~@D" offset))
      (expect (length (principle-problems
                       (format nil "(project :max-sentence-words ~D)" limit)
                       (format nil "(skill \"s\" :description ~S ~S)"
                               (format nil "~{~A~^ ~}." (make-list (+ limit 5) :initial-element "Long"))
                               (format nil "Word~{ ~A~}." (make-list (1- count) :initial-element "word")))))
              :to-be (if (> count limit) 1 0))))

  (it-each (("limit -1") ("limit +0") ("limit +1"))
      "reached the input class ~A"
      (class)
    (expect (plusp (gethash class *sentence-reached* 0)) :to-be-truthy))

  (it "rejects a limit that is not a positive integer"
    (expect (search ":max-sentence-words needs"
                    (source-error-message (source-condition "(project :max-sentence-words 0)")))
            :not :to-be nil)))

(defparameter *similar-words* '("alpha" "beta" "gamma"))

(defun test-content-words (words) (remove-duplicates words :test #'equal))

(defun similar-pairs (documents limit percent)
  "A reference count of the similar sentence pairs in DOCUMENTS, each a list of sentences given as
word lists, by comparing every pair."
  (let ((entries (loop for sentences in documents for document from 0
                       append (loop for words in (remove-duplicates sentences :test #'equal)
                                    when (and (>= (length words) limit) (test-content-words words))
                                      collect (list document words)))))
    (loop for ((document words) . rest) on entries
          sum (loop for (other other-words) in rest
                    for a = (test-content-words words)
                    for b = (test-content-words other-words)
                    for common = (length (intersection a b :test #'equal))
                    for union = (- (+ (length a) (length b)) common)
                    do (sentence-reach (cond ((= document other) "same document")
                                             ((equal words other-words) "exact repeat")
                                             ((= (* 100 common) (* percent union)) "at P")
                                             ((> (* 100 common) (* percent union)) "above P")
                                             (t "below P")))
                    count (and (not (equal words other-words))
                               (>= (* 100 common) (* percent union)))))))

(describe ":similar-sentence-percent"
  (it "reports a lightly edited sentence in another document once"
    (expect (principle-problems "(project :unique-sentence-words 5 :similar-sentence-percent 50)"
                                "(skill \"a\" :description \"d\" \"Run the whole gate before you push the branch.\")"
                                "(skill \"b\" :description \"d\" \"Run the whole gate before you push a branch.\")")
            :to-equal '("skill \"b\" \"Run the whole gate before you push a branch.\" (100% similar to one in skill \"a\", at least :similar-sentence-percent 50) and skill \"a\" \"Run the whole gate before you push the branch.\". Compare negation, numbers, and targets before editing.")))

  (it-property "reports exactly the cross-document pairs at or above the percentage, except exact repeats"
      ((documents (gen-list (gen-list (gen-list (gen-integer :min 0 :max 2) :min-length 3 :max-length 7)
                                      :min-length 1 :max-length 3)
                            :min-length 2 :max-length 3))
       (percent (gen-member '(20 25 30 40 50 60 75)))
       (limit (gen-integer :min 3 :max 5))
       (copy (gen-member '(nil t))))
    (let ((documents (loop for sentences in (if copy
                                                (list* (first documents)
                                                       (cons (first (first documents)) (second documents))
                                                       (cddr documents))
                                                documents)
                           collect (loop for indices in sentences
                                         collect (mapcar (lambda (index) (nth index *similar-words*))
                                                         indices)))))
      (expect (messages-with "% similar"
                             (apply #'principle-problems
                                    (format nil "(project :unique-sentence-words ~D :similar-sentence-percent ~D)"
                                            limit percent)
                                    (loop for sentences in documents for index from 0
                                          collect (format nil "(skill \"s~D\" :description \"d\" ~S)" index
                                                          (format nil "~{~A~^ ~}"
                                                                  (mapcar (lambda (words)
                                                                            (format nil "~@(~A~)~{ ~A~}." (first words) (rest words)))
                                                                          sentences))))))
              :to-be (similar-pairs documents limit percent))))

  (it-each ((58 1) (59 0))
      "counts 29 shared of 50 content words as similar at ~D percent: ~D report"
      (percent expected)
    (flet ((sentence (prefix count)
             (format nil "~{~A~^ ~}."
                     (append (loop for i from 1 to 29 collect (format nil "w~D" i))
                             (loop for i from 1 to count collect (format nil "~A~D" prefix i))))))
      (expect (messages-with "% similar"
                             (principle-problems
                              (format nil "(project :unique-sentence-words 5 :similar-sentence-percent ~D)" percent)
                              (format nil "(skill \"a\" :description \"d\" ~S)" (sentence "a" 10))
                              (format nil "(skill \"b\" :description \"d\" ~S)" (sentence "b" 11))))
              :to-be expected)))

  (it "reaches an exact content-word threshold"
    (let ((count (messages-with "50% similar"
                                (principle-problems "(project :unique-sentence-words 3 :similar-sentence-percent 50)"
                                                    "(skill \"a\" :description \"d\" \"Alpha alpha alpha.\")"
                                                    "(skill \"b\" :description \"d\" \"Alpha beta beta.\")"))))
      (expect count :to-equal 1)
      (when (= count 1) (sentence-reach "at P"))))
  (it-each ((58 11 "58% similar") (55 12 "56% similar"))
      "prints the truncated similarity at threshold ~D" (percent unique expected)
    (flet ((sentence (prefix count)
             (format nil "~{~A~^ ~}."
                     (append (loop for i from 1 to 29 collect (format nil "w~D" i))
                             (loop for i from 1 to count collect (format nil "~A~D" prefix i))))))
      (expect (messages-with expected
                             (principle-problems
                              (format nil "(project :unique-sentence-words 5 :similar-sentence-percent ~D)" percent)
                              (format nil "(skill \"a\" :description \"d\" ~S)" (sentence "a" 10))
                              (format nil "(skill \"b\" :description \"d\" ~S)" (sentence "b" unique))))
              :to-equal 1)))

  (it-each (("same document") ("exact repeat") ("at P") ("above P") ("below P"))
      "reached the input class ~A"
      (class)
    (expect (plusp (gethash class *sentence-reached* 0)) :to-be-truthy))

  (it-each (("(project :similar-sentence-percent 50)" "needs :unique-sentence-words")
            ("(project :unique-sentence-words 5 :similar-sentence-percent 100)" "from 1 to 99")
            ("(project :unique-sentence-words 5 :similar-sentence-percent 0)" "from 1 to 99"))
      "rejects ~A"
      (project fragment)
    (expect (search fragment (source-error-message (source-condition project))) :not :to-be nil)))
