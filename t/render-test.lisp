(in-package #:prompt-generator/test)

(defun yaml-decode (text)
  "Read back a scalar written by YAML-SCALAR: unescape a double-quoted string, else keep it."
  (if (and (plusp (length text)) (char= (char text 0) #\"))
      (with-output-to-string (out)
        (loop with escaped = nil
              for char across (subseq text 1 (1- (length text)))
              do (cond (escaped (write-char char out) (setf escaped nil))
                       ((char= char #\\) (setf escaped t))
                       (t (write-char char out)))))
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

  (it "puts a command's argument hint first and leaves a bracketed hint plain"
    (expect (render "(command \"ask\" :argument-hint \"[question]\" :description \"Answer: briefly.\"
  :frontmatter ((\"disable-model-invocation\" :true)) \"Body.\")")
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
            ("[question]" "[question]")
            ("a: b" "\"a: b\"")
            ("trailing:" "\"trailing:\"")
            ("x #y" "\"x #y\"")
            ("-x" "\"-x\"")
            ("4.1.0" "\"4.1.0\"")
            ("true" "\"true\"")
            ("say \"hi\": now" "\"say \\\"hi\\\": now\""))
      "writes ~S as ~S"
      (value expected)
    (expect (yaml-scalar value) :to-equal expected))

  (it-each ((:true "true") (:false "false") (3 "3"))
      "writes ~S as ~S"
      (value expected)
    (expect (yaml-scalar value) :to-equal expected))

  (it-property "reads back every string it writes"
      ((value (gen-string :min-length 1 :max-length 12 :alphabet "ab1.: #\"\\-[]")))
    (let ((text (yaml-scalar value)))
      (expect (yaml-decode text) :to-equal value)
      (when (string= text value)
        (expect (search ": " text) :to-be nil)
        (expect (search " #" text) :to-be nil)))))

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
