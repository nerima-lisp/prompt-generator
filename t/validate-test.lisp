(in-package #:prompt-generator/test)

(defparameter *target*
  "(skill \"testing\" :description \"Use when testing.\"
     (section \"Choosing the method\" \"Pick one.\")
     (section \"Property strength\" \"Break it.\"))")

(describe "validate"
  (it "accepts refs that name one existing section"
    (expect (problems *target*
                      "(command \"execute\" :argument-hint \"[task]\" :description \"Do it.\"
                         \"Use \" (ref :skill \"testing\" \"Choosing the method\") \".\")")
            :to-equal '()))

  (it-each (("(ref :skill \"missing\" \"Choosing the method\")" "ref to missing skill \"missing\"")
            ("(ref :skill \"testing\" \"Gone\")" "ref to missing section \"Gone\" in skill \"testing\"")
            ("(ref :agent \"testing\" \"Choosing the method\")" "ref to missing agent"))
      "rejects ~A"
      (ref fragment)
    (expect (problems *target* (format nil "(agent \"a\" :description \"d\" \"See \" ~A)" ref))
            :to-satisfy (mentions fragment)))

  (it "rejects a ref to a title two sections share"
    (expect (problems "(skill \"s\" :description \"d\" (section \"A\" (section \"Same\")) (section \"Same\"))"
                      "(agent \"a\" :description \"d\" (ref :skill \"s\" \"Same\"))")
            :to-satisfy (mentions "ambiguous: 2 sections")))

  (it "rejects a reference whose skill is missing"
    (expect (problems "(reference \"gone/notes\" \"Body.\")")
            :to-satisfy (mentions "missing skill \"gone\"")))

  (it "rejects two documents of one kind with the same id"
    (expect (problems *target* *target*) :to-satisfy (mentions "skill \"testing\" is also defined")))

  (it "rejects ids of one kind that differ only in case"
    (expect (problems "(agent \"Explore\" :description \"d\")" "(agent \"explore\" :description \"d\")")
            :to-satisfy (mentions "agent \"explore\" is also defined")))

  (it-each (("(instructions \"C\" \"Body.
\")" "the text before the first section")
            ("(instructions \"C\" \"
Body.\")" "the text before the first section")
            ("(instructions \"C\" (section \"A\" \"\"))" "section \"A\"")
            ("(instructions \"C\" (section \"A\" \"t
\") (section \"B\" \"u\"))" "section \"A\""))
      "rejects a block with a stray line break in ~S"
      (text fragment)
    (expect (problems text) :to-satisfy (mentions fragment)))

  (it "enforces :max-bytes and :max-lines on the rendered text at the boundary"
    (let ((body (make-string 9 :initial-element #\x)))
      ;; Renders as 9 bytes plus a newline: 10 bytes on 1 line.
      (expect (problems (format nil "(instructions \"C\" :max-bytes 10 ~S)" body)) :to-equal '())
      (expect (problems (format nil "(instructions \"C\" :max-bytes 9 ~S)" body))
              :to-satisfy (mentions "10 bytes exceed :max-bytes 9"))
      (expect (problems (format nil "(instructions \"C\" :max-lines 1 ~S)" body)) :to-equal '())
      (expect (problems (format nil "(instructions \"C\" :max-lines 1 \"a~%b\")"))
              :to-satisfy (mentions "2 lines exceed :max-lines 1"))))

  (it "counts bytes, not characters, against :max-bytes"
    (expect (problems "(instructions \"C\" :max-bytes 3 \"é\")") :to-equal '())
    (expect (problems "(instructions \"C\" :max-bytes 2 \"é\")")
            :to-satisfy (mentions "3 bytes exceed")))

  (it "limits a SKILL.md to 499 lines unless :max-lines says otherwise"
    (let ((lines (format nil "~{~A~^~%~}" (make-list 494 :initial-element "x"))))
      ;; The frontmatter and the blank line after it add 5 lines, so this renders 499.
      (expect (problems (format nil "(skill \"s\" :description \"d\" ~S)" lines)) :to-equal '())
      (expect (problems (format nil "(skill \"s\" :description \"d\" ~S)"
                                (format nil "~A~%x" lines)))
              :to-satisfy (mentions "500 lines exceed :max-lines 499"))))

  (it "sums skill, command, and agent descriptions against the project budget"
    (let ((documents (mapcar #'source '("(skill \"s\" :description \"12345\")"
                                         "(agent \"a\" :description \"123\")"
                                         "(output-style \"o\" :description \"not counted\")"))))
      (expect (validate documents (prompt-generator::make-project :description-budget 8)) :to-equal '())
      (expect (validate documents (prompt-generator::make-project :description-budget 7))
              :to-satisfy (mentions "descriptions use 8 bytes, over :description-budget 7"))))

  (it-property "reports exactly the refs whose section was removed"
      ((picks (gen-list (gen-integer :min 0 :max 3) :min-length 1 :max-length 6))
       (removed (gen-integer :min 0 :max 3)))
    (let* ((titles '("Alpha" "Beta" "Gamma" "Delta"))
           (target (format nil "(skill \"t\" :description \"d\" ~{(section ~S)~})"
                           (remove (nth removed titles) titles :test #'string=)))
           (caller (format nil "(agent \"a\" :description \"d\" ~{(ref :skill \"t\" ~S) ~})"
                           (mapcar (lambda (index) (nth index titles)) picks)))
           (dangling (count removed picks)))
      (expect (length (problems target caller)) :to-be dangling))))
