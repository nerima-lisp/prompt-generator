(in-package #:prompt-generator/test)

(defun yaml-decode (text)
  "Read back a scalar written by YAML-SCALAR: unescape a double-quoted string, else keep it."
  (if (and (plusp (length text)) (char= (char text 0) #\"))
      (with-output-to-string (out)
        (loop with body = (subseq text 1 (1- (length text)))
              with index = 0
              while (< index (length body))
              do (let ((char (char body index)))
                   (cond ((char/= char #\\) (write-char char out) (incf index))
                         (t (let ((escape (char body (1+ index))))
                              (case escape
                                (#\n (write-char #\Newline out) (incf index 2))
                                (#\u (write-char (code-char (parse-integer body :start (+ index 2)
                                                                                :end (+ index 6)
                                                                                :radix 16))
                                                  out)
                                     (incf index 6))
                                (t (write-char escape out) (incf index 2)))))))))
      text))

(describe "render-document"
  (it "writes a skill's frontmatter, preamble, nested sections, and refs"
    (expect (render "(skill \"testing\"
  :description \"Use when testing.\"
  :frontmatter ((\"metadata\" ((\"version\" \"1.0.0\"))))
  \"Intro.\"
  (section \"Choosing the method\"
    \"See \" (ref :skill \"testing\" \"Property strength\") \".\")
  (section \"Property strength\"
    (section \"Broken variants\" \"Each variant breaks one rule.\")))")
            :to-equal "---
name: testing
description: Use when testing.
metadata:
  version: \"1.0.0\"
---

Intro.

## Choosing the method

See \"Property strength\".

## Property strength

### Broken variants

Each variant breaks one rule.
"))

  (it-each (("[question]" "[question]")
            ("add [tag] | list" "add [tag] | list")
            ("[a, b]" "\"[a, b]\"")
            ("[a] more" "\"[a] more\"")
            ("[a{b]" "\"[a{b]\"")
            ("[a}b]" "\"[a}b]\""))
      "writes the argument hint ~S as ~S"
      (hint expected)
    (expect (render (format nil "(command \"c\" :argument-hint ~S :description \"d\" \"Body.\")" hint))
            :to-satisfy (lambda (text) (search (format nil "argument-hint: ~A~%" expected) text))))

  (it "puts a command's argument hint first and leaves a bracketed hint plain"
    (expect (render "(command \"ask\" :argument-hint \"[question]\" :description \"Answer: briefly.\"
  :claude-code ((\"disable-model-invocation\" :true)) \"Body.\")")
            :to-equal "---
argument-hint: [question]
description: \"Answer: briefly.\"
disable-model-invocation: true
---

Body.
"))

  (it "uses an agent's :name in place of its id"
    (expect (render "(agent \"explore\" :name \"Explore\" :description \"Find things.\" \"Body.\")")
            :to-equal "---
name: Explore
description: Find things.
---

Body.
"))

  (it "writes a reference title as a level-one heading and instructions without frontmatter"
    (expect (render "(reference \"review/tests\" :title \"Tests\" \"Check tests.\")")
            :to-equal "# Tests

Check tests.
")
    (expect (render "(instructions \"CLAUDE\" (section \"rules\" \"Be brief.\"))")
            :to-equal "## rules

Be brief.
")))

(describe "yaml-scalar"
  (it-each (("plain text" "plain text")
            ("[question]" "\"[question]\"")
            ("a: b" "\"a: b\"")
            ("trailing:" "\"trailing:\"")
            ("x #y" "\"x #y\"")
            ("-x" "\"-x\"")
            ("4.1.0" "\"4.1.0\"")
            ("true" "\"true\"")
            ("say \"hi\": now" "\"say \\\"hi\\\": now\"")
            ("[WIP] fix it" "\"[WIP] fix it\"")
            ("12:30" "\"12:30\"")
            ("0x1F" "\"0x1F\"")
            (".inf" "\".inf\"")
            ("Y" "\"Y\"")
            ("a
b" "\"a\\nb\""))
      "writes ~S as ~S"
      (value expected)
    (expect (yaml-scalar value) :to-equal expected))

  (it "escapes a carriage return and a tab, which YAML would read as a break or separator"
    (expect (yaml-scalar (format nil "a~Cb" #\Return)) :to-equal "\"a\\u000Db\"")
    (expect (yaml-scalar (format nil "tab~C: x" #\Tab)) :to-equal "\"tab\\u0009: x\""))

  (it-each ((:true "true") (:false "false") (3 "3"))
      "writes ~S as ~S"
      (value expected)
    (expect (yaml-scalar value) :to-equal expected))

  (it-property "reads back every string it writes"
      ((value (gen-string :min-length 1 :max-length 12
                          :alphabet (format nil "ab1.: #\"\\-[]~C~C~C" #\Newline #\Return #\Tab))))
    (let ((text (yaml-scalar value)))
      (expect (yaml-decode text) :to-equal value)
      (expect (find-if (lambda (char) (member char '(#\Newline #\Return #\Tab))) text) :to-be nil)
      (when (string= text value)
        (expect (search ": " text) :to-be nil)
        (expect (search " #" text) :to-be nil)
        (expect (find (char text 0) "[]{}-0123456789.") :to-be nil)))))

(describe "section headings"
  (it-property "follow the source tree in order and at its depth"
      ((tree (gen-list (gen-list (gen-string :min-length 1 :max-length 6 :alphabet "abc d")
                                 :min-length 0 :max-length 3)
                       :min-length 1 :max-length 4)))
    (let* ((source (format nil "(instructions \"X\" ~{(section \"top~D\" \"Text.\" ~{(section ~S)~})~})"
                           (loop for children in tree
                                 for index from 0
                                 append (list index children))))
           (expected (loop for children in tree
                           for index from 0
                           collect (format nil "## top~D" index)
                           append (mapcar (lambda (title) (format nil "### ~A" title)) children)))
           (headings (remove-if-not (lambda (line) (and (plusp (length line)) (char= (char line 0) #\#)))
                                    (uiop:split-string (render source) :separator '(#\Newline)))))
      (expect headings :to-equal expected))))
