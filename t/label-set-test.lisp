(in-package #:prompt-generator/test)

(defun label-problems (project &rest documents)
  (validate (mapcar #'source documents) (source project)))

(defparameter *verdicts-and-findings*
  "(project :label-sets ((\"verdicts\" (\"refuted\" \"survived\" \"inconclusive\"))
                         (\"findings\" (\"proven\" \"unproven\" \"refuted\")
                          :definitions ((\"proven\" \"A failing test shows it.\")
                                        (\"unproven\" \"Nothing shows it yet.\")
                                        (\"refuted\" \"A check shows it does not happen.\"))
                          :avoid ((\"disproved\" \"Say refuted.\")))))")

(defvar *label-reached* (make-hash-table :test #'equal))

(describe "label sets"
  (it "renders a label as written, a set's labels as a list in words, and a glossary as a list"
    (let ((prompt-generator::*label-sets* (prompt-generator::project-label-sets (source *verdicts-and-findings*))))
      (expect (render "(agent \"a\" :description \"d\" \"Mark it \" (label \"findings\" \"Refuted\") \", or one of \" (labels \"verdicts\") \".\" (glossary \"findings\"))")
              :to-equal (format nil "---~%name: a~%description: d~%---~%~%Mark it Refuted, or one of refuted, survived, or inconclusive.~%~%- proven: A failing test shows it.~%- unproven: Nothing shows it yet.~%- refuted: A check shows it does not happen.~%"))))

  (it "renders a set of two labels joined by or"
    (let ((prompt-generator::*label-sets* (list (prompt-generator::make-label-set "s" '("open" "closed") '() '()))))
      (expect (render "(agent \"a\" :description \"d\" (labels \"s\"))")
              :to-equal (format nil "---~%name: a~%description: d~%---~%~%open or closed~%"))))

  (it "accepts documents that mark every shared label and use every set"
    (expect (label-problems *verdicts-and-findings*
                            "(agent \"a\" :description \"d\" \"Return \" (labels \"verdicts\") \". A \" (label \"findings\" \"refuted\") \" finding stays.\" (glossary \"findings\"))")
            :to-equal '()))

  (it-each (("\"It was refuted.\"" "agent \"b\" writes \"refuted\" in plain text, a label of the sets \"verdicts\" and \"findings\"; write (label \"<set>\" \"refuted\") for the one it means, or reword it")
            ("\"It was Disproved.\"" "agent \"b\" writes \"disproved\", which label set \"findings\" avoids: Say refuted.; use \"proven\" or \"unproven\" or \"refuted\"")
            ("(label \"verdicts\" \"proven\")" "agent \"b\" writes \"proven\", which is not a label of the set \"verdicts\"; its labels are \"refuted\", \"survived\", \"inconclusive\"")
            ("(label \"gone\" \"x\")" "agent \"b\" uses undeclared label set \"gone\"")
            ("(glossary \"verdicts\")" "agent \"b\" has (glossary \"verdicts\"), but the set has no :definitions")
            ("(glossary \"findings\")" "label set \"findings\" has definitions, so exactly one (glossary \"findings\") must render them; found 2"))
      "reports ~A"
      (body message)
    (expect (label-problems *verdicts-and-findings*
                            "(agent \"a\" :description \"d\" \"Return \" (labels \"verdicts\") \".\" (glossary \"findings\"))"
                            (format nil "(agent \"b\" :description \"d\" ~A)" body))
            :to-satisfy (mentions message)))

  (it "reports a declared set no document uses"
    (expect (label-problems "(project :label-sets ((\"s\" (\"open\"))))" "(agent \"a\" :description \"d\" \"Body.\")")
            :to-equal '("label set \"s\" is not used by any document")))

  (it "does not report a shared label in a code span, a section title, or a longer word"
    (expect (label-problems *verdicts-and-findings*
                            "(agent \"a\" :description \"d\" \"Return \" (labels \"verdicts\") \".\" (glossary \"findings\")
                               (section \"Refuted\" \"Write `refuted`; it was unrefuted.\"))")
            :to-equal '()))

  (it-each (("(project :label-sets ((\"s\")))" "needs a one-line name and a list")
            ("(project :label-sets ((\"s\" (\"a\" \"A\"))))" "has a label twice")
            ("(project :label-sets ((\"s\" (\"a\")) (\"s\" (\"b\"))))" "declared twice")
            ("(project :label-sets ((\"s\" (\"a\" \"b\") :definitions ((\"a\" \"x\")))))" "no definition for \"b\"")
            ("(project :label-sets ((\"s\" (\"a\") :definitions ((\"c\" \"x\")))))" ":definitions needs")
            ("(project :label-sets ((\"s\" (\"a\") :avoid ((\"a\" \"x\")))))" ":avoid needs")
            ("(project :label-sets ((\"s\" (\"a\") :avoid ((\"b\")))))" ":avoid needs")
            ("(agent \"a\" :description \"d\" (label \"s\"))" "malformed label")
            ("(agent \"a\" :description \"d\" (labels))" "malformed labels")
            ("(agent \"a\" :description \"d\" (glossary \"s\" \"t\"))" "malformed glossary"))
      "rejects the malformed ~A"
      (text fragment)
    (let ((condition (source-condition text)))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil)))

  (it "rejects a glossary directly after an unordered list"
    (expect (search "Markdown would join the two"
                    (source-error-message
                     (source-condition "(agent \"a\" :description \"d\" (ul \"x\") (glossary \"s\"))")))
            :not :to-be nil))

  ;; Set A holds the words whose bit is set in A-MASK, and set B those in B-MASK. B avoids the
  ;; alias "disproved", and A has definitions when DEFINED. B's labels are capitalized when
  ;; CAPITALIZED, which must not change which labels the two sets share. Each piece of a document is
  ;; (form word upcase): form 0 writes the word in plain text, 1 marks it with label for a set
  ;; that holds it, 2 lists set A, 3 adds a glossary of A, and 4 writes the alias.
  (it-property "reports exactly what a reference model of the five checks computes"
      ((a-mask (gen-integer :min 1 :max 7))
       (b-mask (gen-integer :min 1 :max 7))
       (defined (gen-member '(nil t)))
       (capitalized (gen-member '(nil t)))
       (documents (gen-list (gen-list (gen-tuple (gen-integer :min 0 :max 4) (gen-integer :min 0 :max 2)
                                                 (gen-member '(nil t)))
                                      :max-length 5)
                            :min-length 1 :max-length 2)))
    (let* ((words '("confirmed" "refuted" "proven"))
           (a (loop for word in words for bit from 0 when (logbitp bit a-mask) collect word))
           (b (loop for word in words for bit from 0 when (logbitp bit b-mask) collect word))
           (used-a nil) (used-b nil) (glossaries 0) (expected 0))
      (let ((bodies
              (loop for pieces in documents
                    collect (format nil "~{~A ~}"
                                    (loop for (form index upcase) in pieces
                                          for word = (nth index words)
                                          for written = (if upcase (string-upcase word) word)
                                          for shared = (and (member word a :test #'string=)
                                                            (member word b :test #'string=))
                                          collect (ecase form
                                                    (0 (when shared
                                                         (incf expected)
                                                         (incf (gethash "shared label plain" *label-reached* 0)))
                                                       (format nil "~S" (format nil "Say ~A now. " written)))
                                                    (1 (let ((set (cond ((member word a :test #'string=) "A")
                                                                        ((member word b :test #'string=) "B"))))
                                                         (cond (set
                                                                (if (string= set "A") (setf used-a t) (setf used-b t))
                                                                (when shared
                                                                  (incf (gethash "shared label marked" *label-reached* 0)))
                                                                (format nil "\"Say \" (label ~S ~S) \" now. \"" set written))
                                                               (t "\"Say nothing. \""))))
                                                    (2 (setf used-a t)
                                                       "\"Say \" (labels \"A\") \" now. \"")
                                                    (3 (setf used-a t)
                                                       (incf glossaries)
                                                       (unless defined (incf expected))
                                                       "(glossary \"A\") \"Then. \"")
                                                    (4 (incf expected)
                                                       (incf (gethash "alias" *label-reached* 0))
                                                       (format nil "~S" (format nil "Say ~:[disproved~;DISPROVED~] now. " upcase)))))))))
        (unless used-a (incf expected))
        (unless used-b (incf expected))
        (when (and defined (/= glossaries 1)) (incf expected))
        (incf (gethash (format nil "~D glossaries" (min glossaries 2)) *label-reached* 0))
        (expect (length (apply #'label-problems
                               (format nil "(project :label-sets ((\"A\" ~S~:[~*~; :definitions ~S~]) (\"B\" ~S :avoid ((\"disproved\" \"Say refuted.\")))))"
                                       a defined (mapcar (lambda (word) (list word "Meaning.")) a)
                                       (if capitalized (mapcar #'string-capitalize b) b))
                               (loop for body in bodies for index from 0
                                     collect (format nil "(agent \"a~D\" :description \"d\" ~A)" index body))))
                :to-be expected))))

  (it-each (("shared label plain") ("shared label marked") ("alias") ("0 glossaries") ("1 glossaries")
            ("2 glossaries"))
      "reached the input class ~A"
      (class)
    (expect (plusp (gethash class *label-reached* 0)) :to-be-truthy)))
