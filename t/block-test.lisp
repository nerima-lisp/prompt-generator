(in-package #:prompt-generator/test)

(defun body (text)
  "The rendered body of an instructions document whose body is TEXT."
  (string-right-trim '(#\Newline) (render (format nil "(instructions \"C\" ~A)" text))))

(describe "lists"
  (it "renders a bulleted list, indenting continuation lines under the marker"
    (expect (body "\"Intro:\" (ul \"one
wrapped\" (item \"see \" (ref :skill \"s\" \"T\"))) \"After.\"")
            :to-equal (format nil "Intro:~%~%- one~%  wrapped~%- see \"T\"~%~%After.")))

  (it "numbers an ordered list from :start and indents by each marker's width"
    (expect (body "(ol :start 9 \"a
b\" \"c
d\")")
            :to-equal (format nil "9. a~%   b~%10. c~%    d")))

  (it "nests blocks inside an item"
    (expect (body "(ul (item \"Run:\" (code-block :language \"sh\" \"make
make check\") (ol \"first\")))")
            :to-equal (format nil "- Run:~%  ```sh~%  make~%  make check~%  ```~%  1. first")))

  (it-property "renders every item on its own marker, numbered consecutively"
      ((items (gen-list (gen-string :min-length 1 :max-length 6) :min-length 1 :max-length 12))
       (start (gen-integer :min 0 :max 120)))
    (let* ((words (mapcar (lambda (word) (format nil "w~A" word)) items))
           (lines (uiop:split-string
                   (body (format nil "(ol :start ~D ~{~S ~})" start words))
                   :separator '(#\Newline))))
      (expect lines :to-equal (loop for word in words
                                    for number from start
                                    collect (format nil "~D. ~A" number word)))))

  (it-each (("(ul)" "needs at least one item")
            ("(ul :start 2 \"a\")" "unknown option :START")
            ("(ol :start -1 \"a\")" "needs a non-negative integer")
            ("(ul 42)" "list item 42")
            ("(ul (item (ul \"a\")))" "needs text before its blocks")
            ("(ul (item \"a\" (ul \"b\") \"c\"))" "text after a block")
            ("(ul (item \"a\" (section \"S\")))" "cannot hold a section")
            ("(ul \"a\") (ul \"b\")" "directly follows a list of the same kind")
            ("(ol \"a\") (ol :start 5 \"b\")" "directly follows a list of the same kind")
            ("(ul (item \"p\" (ul \"a\") (ul \"b\")))" "directly follows a list of the same kind")
            ("(ul (item \"p\" (ol :start 5 \"a\")))" "does not start at 1")
            ("(ul (item \"p\" (ol :start 0 \"a\")))" "does not start at 1")
            ("(ul (item \"p\" (table :columns (\"A\")) (table :columns (\"B\"))))" "directly after a table")
            ("(ul (item \"p\" (ul \"a\") (table :columns (\"B\"))))" "directly after a list")
            ("(ul (item \"p\" (ul \"a\") (ol :start 3 \"b\")))" "does not start at 1")
            ("(ol :start 999999999 \"a\" \"b\")" "within 9 digits"))
      "rejects ~A"
      (text fragment)
    (let ((condition (source-condition (format nil "(instructions \"C\" ~A)" text))))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil)))

  (it "keeps lists of different kinds, and lists split by text, apart"
    (expect (body "(ul \"a\") (ol \"b\") \"Text.\" (ol :start 5 \"c\") (ul (item \"p\" (ul \"d\") (ol \"e\")))")
            :to-equal (format nil "- a~%~%1. b~%~%Text.~%~%5. c~%~%- p~%  - d~%  1. e")))

  (it "accepts an ol from any number, or a table, after a code block in an item"
    (expect (body "(ul (item \"p\" (code-block \"z\") (ol :start 5 \"a\") (code-block \"y\") (table :columns (\"A\"))))")
            :to-equal (format nil "- p~%  ```~%  z~%  ```~%  5. a~%  ```~%  y~%  ```~%  | A |~%  |---|")))

  (it "numbers up to the largest nine-digit marker"
    (expect (body "(ol :start 999999998 \"a\" \"b\")")
            :to-equal (format nil "999999998. a~%999999999. b")))

  (it "rejects a blank line inside an item"
    (expect (problems "(instructions \"C\" (ul \"a

b\"))")
            :to-satisfy (mentions "list item 1 has a blank line"))))

(describe "code blocks"
  (it "fences code with backticks and the language"
    (expect (body "(code-block :language \"lisp\" \"(+ 1 2)\")")
            :to-equal (format nil "```lisp~%(+ 1 2)~%```")))

  (it "lengthens the fence past the longest run of backticks in the code"
    (expect (body "(code-block \"````
nested
````\")")
            :to-equal (format nil "`````~%````~%nested~%````~%`````")))

  (it-each (("(code-block)" "needs one non-empty string")
            ("(code-block \"a\" \"b\")" "needs one non-empty string")
            ("(code-block :language \"emacs lisp\" \"x\")" "must be one word")
            ("(code-block :language \"x`\" \"x\")" "must be one word"))
      "rejects ~A"
      (text fragment)
    (let ((condition (source-condition (format nil "(instructions \"C\" ~A)" text))))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil)))

  (it "rejects code that starts with a line break"
    (expect (problems "(instructions \"C\" (code-block \"
x\"))")
            :to-satisfy (mentions "code block is empty or starts or ends with a line break"))))

(describe "tables"
  (it "renders a header, a delimiter row, and rows, escaping pipes in cells"
    (expect (body "(table :columns (\"Name\" (cell \"Use \" (fact \"f\"))) (row \"a|b\" \"c\"))")
            :to-equal (format nil "| Name | Use <undefined fact f> |~%|---|---|~%| a\\|b | c |")))

  (it "renders an empty cell as one space"
    (expect (body "(table :columns (\"A\" \"B\") (row \"a\" \"\"))")
            :to-equal (format nil "| A | B |~%|---|---|~%| a | |")))

  (it-each (("(table (row \"a\"))" "needs :columns")
            ("(table :columns (\"A\" \"B\") (row \"a\"))" "has 1 cells for 2 columns")
            ("(table :columns (\"A\") (\"a\"))" "must be (row cell ...)")
            ("(table :columns (\"A\") (row 7))" "table cell 7"))
      "rejects ~A"
      (text fragment)
    (let ((condition (source-condition (format nil "(instructions \"C\" ~A)" text))))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil)))

  (it "rejects a cell that is not one line"
    (expect (problems "(instructions \"C\" (table :columns (\"A\") (row \"a
b\")))")
            :to-satisfy (mentions "table cell \"a
b\" is not one line"))))

(describe "links"
  (it "renders a URL link"
    (expect (body "\"See \" (link \"https://example.com/a_(b)\" \"the guide\") \".\"")
            :to-equal "See [the guide](https://example.com/a_(b))."))

  (it-each (("(skill \"s\" :description \"d\" (link (:reference \"s/notes\") \"notes\"))"
             "skills/s/SKILL.md" "[notes](references/notes.md)")
            ("(reference \"s/notes\" (link (:skill \"t\") \"t\"))"
             "skills/s/references/notes.md" "[t](../../t/SKILL.md)")
            ("(instructions \"C\" (link (:agent \"a\") \"a\"))"
             "instructions/C.md" "[a](../agents/a.md)"))
      "renders a document link relative to ~*~A"
      (text path expected)
    (expect (document-layout-path (source text)) :to-equal path)
    (expect (search expected (render text)) :not :to-be nil))

  (it "rejects a link to a missing document"
    (expect (problems "(instructions \"C\" (link (:skill \"gone\") \"x\"))")
            :to-satisfy (mentions "link to missing skill \"gone\"")))

  (it "checks refs inside link text, list items, and table cells"
    (expect (length (problems "(instructions \"C\" (link \"https://e.com\" (ref :skill \"a\" \"T\"))
                                 (ul (ref :skill \"b\" \"T\"))
                                 (table :columns ((ref :skill \"c\" \"T\"))))"))
            :to-be 3))

  (it-each (("(link \"ftp://e.com\" \"x\")" "needs an http(s) URL")
            ("(link \"https://e.com/a b\" \"x\")" "needs an http(s) URL")
            ("(link \"https://e.com/(\" \"x\")" "needs an http(s) URL")
            ("(link \"https://e.com/a\\\\\" \"x\")" "needs an http(s) URL")
            ("(link (:pamphlet \"x\") \"x\")" "needs an http(s) URL")
            ("(link \"https://e.com\")" "needs text")
            ("(link \"https://e.com\" (link \"https://e.com\" \"x\"))" "needs text"))
      "rejects ~A"
      (text fragment)
    (let ((condition (source-condition (format nil "(instructions \"C\" ~A)" text))))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil))))

(describe "Markdown block syntax in text"
  (it-each (("- item" "a list item")
            ("* item" "a list item")
            ("01. item" "a numbered item")
            ("+ item" "a list item")
            ("-	item" "a list item")
            ("1.	item" "a numbered item")
            ("1) item" "a numbered item")
            ("```sh" "a code fence")
            ("~~~" "a code fence")
            ("```" "a code fence")
            ("````" "a code fence")
            ("--|:--" "a table row")
            ("#	Title" "a heading")
            ("=" "a heading underline")
            ("--" "a heading underline")
            ("___" "a thematic break")
            ("* * *" "a list item")
            ("| a | b |" "a table row")
            ("## Title" "a heading")
            ("> quoted" "a block quote")
            ("<!-- note -->" "an HTML comment")
            ("  indented" "an indented line")
            ("---" "a thematic break"))
      "rejects a line that starts ~A"
      (line fragment)
    (expect (problems (format nil "(instructions \"C\" (section \"S\" ~S))"
                              (format nil "Intro.~%~A" line)))
            :to-satisfy (mentions fragment)))

  (it-each (("*emphasis* first") ("-flag first") ("2024 was a year") ("#hashtag") ("1.5 is a number")
            ("a | b in prose") ("2024. was a year") ("```code``` at the start") ("a = b") ("-> arrow"))
      "accepts the ordinary line ~S"
      (line)
    (expect (problems (format nil "(instructions \"C\" ~S)" (format nil "Intro.~%~A" line)))
            :to-equal '())))

(describe "Markdown block syntax at the start of a block"
  (it-each (("(instructions \"C\" \"2024. was a year\")" "line \"2024. was a year\" would render as a numbered item")
            ("(instructions \"C\" \"x

3. foo\")" "line \"3. foo\" would render as a numbered item")
            ("(instructions \"C\" (ul \"2. b\"))" "list item 1: line \"2. b\" would render as a numbered item")
            ("(instructions \"C\" (ul (item \"a\" \"
- b\")))" "list item 1: line \"- b\" would render as a list item")
            ("(instructions \"C\" \"# Title\" (section \"S\" \"x\"))" "the text before the first section: line \"# Title\""))
      "rejects ~A"
      (text fragment)
    (expect (problems text) :to-satisfy (mentions fragment))))

(describe "sections"
  (it "accepts a level-6 heading"
    (expect (problems "(instructions \"C\" (section \"2\" (section \"3\" (section \"4\"
                         (section \"5\" (section \"6\" \"Deep.\"))))))")
            :to-equal '()))

  (it "rejects a heading deeper than level 6"
    (expect (problems "(instructions \"C\" (section \"2\" (section \"3\" (section \"4\"
                         (section \"5\" (section \"6\" (section \"7\" \"Deep.\")))))))")
            :to-satisfy (mentions "section \"7\" is a level-7 heading")))

  (it "rejects sibling sections with the same title"
    (expect (problems "(instructions \"C\" (section \"A\" \"x\") (section \"A\" \"y\"))")
            :to-satisfy (mentions "two sibling sections are titled \"A\""))))
