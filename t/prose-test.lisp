(in-package #:prompt-generator/test)

(describe "bilingual similarity options"
  (it "accepts character thresholds and rejects invalid values"
    (expect (location-error "(project :similar-sentence-chars 4 :similar-sentence-percent 60 :shared-phrase-chars 4)" "project.lisp") :to-equal nil)
    (expect (location-error "(project :similar-sentence-chars 1 :similar-sentence-percent 60)" "project.lisp") :to-equal nil)
    (dolist (form '("(project :similar-sentence-chars 0)"
                    "(project :similar-sentence-chars nil)"
                    "(project :similar-sentence-chars \"4\")"
                    "(project :shared-phrase-chars 3)"
                    "(project :shared-phrase-chars nil)"
                    "(project :shared-phrase-chars \"4\")"
                    "(project :similar-sentence-percent 60)"))
      (expect (location-error form "project.lisp") :not :to-be nil))))

(describe "bilingual authored prose"
  (it "keeps opening punctuation with the next sentence"
    (dolist (marks '(("“" "”") ("(" ")") ("「" "」") ("‘" "’")))
      (let* ((body (format nil "“Alpha beta.”~%~AGamma delta.~A" (first marks) (second marks)))
             (document (location-source (format nil "(agent \"a\" :description \"A.\"~%~S)" body) "agents/a.lisp"))
             (sentences (prompt-generator::similarity-sentences document)))
        (expect (mapcar #'prompt-generator::similarity-sentence-text sentences)
                :to-equal (list "“Alpha beta.”" (format nil "~AGamma delta.~A" (first marks) (second marks))))
        (expect (mapcar #'prompt-generator::similarity-sentence-line sentences) :to-equal '(2 3)))))
  (it "keeps symmetric quote marks with their own sentence"
    (dolist (mark '(#\" #\'))
      (let* ((body (format nil "~CAlpha beta.~C~%~CGamma delta.~C" mark mark mark mark))
             (document (location-source (format nil "(agent \"a\" :description \"A.\"~%~S)" body) "agents/a.lisp"))
             (sentences (prompt-generator::similarity-sentences document)))
        (expect (mapcar #'prompt-generator::similarity-sentence-text sentences)
                :to-equal (list (format nil "~CAlpha beta.~C" mark mark)
                                (format nil "~CGamma delta.~C" mark mark)))
        (expect (mapcar #'prompt-generator::similarity-sentence-line sentences) :to-equal '(2 3)))))
  (it "preserves opening punctuation and its source line without changing tokens"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%\"“~%Hello world.”\")") "agents/a.lisp"))
           (sentence (first (prompt-generator::similarity-sentences document))))
      (expect (prompt-generator::similarity-sentence-text sentence) :to-equal (format nil "“~%Hello world.”"))
      (expect (prompt-generator::similarity-sentence-line sentence) :to-equal 2)
      (expect (prompt-generator::similarity-sentence-tokens sentence) :to-equal '("hello" "world"))))
  (it "does not split sentence punctuation inside an identifier"
    (let* ((document (location-source "(agent \"a\" :description \"A.\" \"Use `a. B` now.\")" "agents/a.lisp"))
           (sentences (prompt-generator::similarity-sentences document)))
      (expect (mapcar #'prompt-generator::similarity-sentence-text sentences) :to-equal '("Use a. B now."))))
  (it "matches Japanese script range boundaries"
    (dolist (range '((#x3040 #x30ff) (#x31f0 #x31ff) (#x3400 #x4dbf) (#x4e00 #x9fff)
                     (#xff66 #xff9f) (#x1aff0 #x1afff) (#x1b000 #x1b16f)
                     (#x20000 #x2a6df) (#x2a700 #x2ee5f) (#x30000 #x3347f)))
      (expect (prompt-generator::japanese-script-p (code-char (first range))) :to-be t)
      (expect (prompt-generator::japanese-script-p (code-char (second range))) :to-be t)
      (unless (= (first range) #x1b000)
        (expect (prompt-generator::japanese-script-p (code-char (1- (first range)))) :to-be nil))
      (unless (= (second range) #x1afff)
        (expect (prompt-generator::japanese-script-p (code-char (1+ (second range)))) :to-be nil))))
  (it "does not report an unassigned CJK gap as Japanese"
    (let* ((project (location-source "(project :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"𪛠𪛠𪛠𪛠\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"𪛠𪛠𪛠𪛠\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b) project)) :to-equal 0)))
  (it "includes shared character runs exactly at the minimum"
    (let* ((project (location-source "(project :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"日本語で\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"日本語で\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b) project)) :to-equal 1)))
  (it "excludes Japanese sentences below the character minimum"
    (let* ((project (location-source "(project :similar-sentence-chars 6 :similar-sentence-percent 50)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"日本語です\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"日本語でし\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search "% similar" s)) (validate (list a b) project)) :to-equal 0)))
  (it "excludes newlines from the shared character minimum"
    (let* ((project (location-source "(project :shared-phrase-chars 4)" "project.lisp"))
           (text (format nil "日本~%語"))
           (a (location-source (format nil "(agent \"a\" :description \"A.\" ~S)" (concatenate 'string "x" text)) "agents/a.lisp"))
           (b (location-source (format nil "(agent \"b\" :description \"B.\" ~S)" (concatenate 'string "y" text)) "agents/b.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b) project)) :to-equal 0)))
  (it "extracts authored link labels and code identifiers, splitting around references"
    (let* ((document (location-source "(agent \"a\" :description \"A.\" \"Use \" (link \"https://example.org/hidden\" \"the guide\") \" with `tool_name`. Before \" (ref :agent \"b\" \"Hidden title\") \" after.\")" "agents/a.lisp"))
           (sentences (prompt-generator::similarity-sentences document))
           (texts (mapcar #'prompt-generator::similarity-sentence-text sentences)))
      (expect texts :to-equal '("Use the guide with tool_name." "Before" "after."))))
  (it "splits Japanese sentences and keeps the first occurrence"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%\"最初の文章です。\"~%\"次の文章です！』\"~%\"最初の文章です。\")") "agents/a.lisp"))
           (sentences (prompt-generator::similarity-sentences document)))
      (expect (mapcar #'prompt-generator::similarity-sentence-text sentences)
              :to-equal '("最初の文章です。" "次の文章です！』"))
      (expect (prompt-generator::similarity-sentence-line (first sentences)) :to-equal 2)))
  (it "locates a sentence inside a multiline source string"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%\"First sentence.~%Second sentence.\")") "agents/a.lisp"))
           (sentences (prompt-generator::similarity-sentences document)))
      (expect (mapcar #'prompt-generator::similarity-sentence-line sentences) :to-equal '(2 3))))
  (it "omits table cells and walks list items and blockquotes"
    (let* ((document (location-source "(agent \"a\" :description \"A.\" (table :columns (\"Secret header\") (row \"Secret cell\")) (ul \"First list sentence.\") (blockquote \"Quoted sentence.\"))" "agents/a.lisp"))
           (texts (mapcar #'prompt-generator::similarity-sentence-text
                          (prompt-generator::similarity-sentences document))))
      (expect texts :to-equal '("First list sentence." "Quoted sentence."))))
  (it "excludes raw Markdown headings, fenced blocks, and tables"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\" ~S)"
                                              (format nil "# Heading~%~%Authored sentence.~%~%```lisp~%hidden code~%```~%~%Name | Value~%--- | ---~%hidden | value"))
                                      "agents/a.lisp"))
           (texts (mapcar #'prompt-generator::similarity-sentence-text
                          (prompt-generator::similarity-sentences document))))
      (expect texts :to-equal '("Authored sentence."))))
  (it "does not close a fenced block with a shorter fence"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\" ~S)"
                                              (format nil "````~%```~%hidden~%````~%Visible sentence."))
                                      "agents/a.lisp"))
           (texts (mapcar #'prompt-generator::similarity-sentence-text
                          (prompt-generator::similarity-sentences document))))
      (expect texts :to-equal '("Visible sentence."))))
  (it "does not close a fenced block with a different fence"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\" ~S)"
                                              (format nil "````~%~~~~~~ text~%hidden~%````~%Visible sentence."))
                                      "agents/a.lisp"))
           (texts (mapcar #'prompt-generator::similarity-sentence-text
                          (prompt-generator::similarity-sentences document))))
      (expect texts :to-equal '("Visible sentence."))))
  (it "treats Markdown link labels as authored text and omits destinations"
    (let* ((document (location-source "(agent \"a\" :description \"A.\" \"Read [the guide](https://example.org/manual_(draft)) now.\")" "agents/a.lisp"))
           (texts (mapcar #'prompt-generator::similarity-sentence-text
                          (prompt-generator::similarity-sentences document))))
      (expect texts :to-equal '("Read the guide now."))))
  (it "treats inline code as a single identifier when scoring"
    (let* ((project (location-source "(project :unique-sentence-words 3 :similar-sentence-percent 60)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"Process `foo/bar` securely.\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"Process `foo/baz` securely.\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search "% similar" s)) (validate (list a b) project)) :to-equal 0)))
  (it "treats mixed-script inline code as one identifier when scoring"
    (let* ((project (location-source "(project :similar-sentence-chars 4 :similar-sentence-percent 85)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"処理 `日本語/foo` 完了。\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"処理 `日本語/bar` 完了。\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search "% similar" s)) (validate (list a b) project)) :to-equal 0)))
  (it "extracts text inside rule bodies"
    (let* ((document (location-source "(agent \"a\" :description \"A.\" (rule \"read\" :action :read :verdict :allow \"Read the file.\"))" "agents/a.lisp"))
           (texts (mapcar #'prompt-generator::similarity-sentence-text
                          (prompt-generator::similarity-sentences document))))
      (expect texts :to-equal '("Read the file."))))
  (it "ignores headings and code that are the only shared text"
    (let* ((project (location-source "(project :similar-sentence-chars 4 :similar-sentence-percent 50 :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" (section \"共通の見出しです\" (code-block \"共通のコードです\")))" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" (section \"共通の見出しです\" (code-block \"共通のコードです\")))" "agents/b.lisp"))
           (messages (validate (list a b) project)))
      (expect (count-if (lambda (s) (or (search "% similar" s) (search " shares " s))) messages) :to-equal 0)))
  (it "ignores identical link destinations"
    (let* ((project (location-source "(project :similar-sentence-chars 4 :similar-sentence-percent 50 :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" (link \"https://example.org/shared\" \"猫\"))" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" (link \"https://example.org/shared\" \"犬\"))" "agents/b.lisp")))
      (expect (count-if (lambda (s) (or (search "% similar" s) (search " shares " s)))
                        (validate (list a b) project)) :to-equal 0)))
  (it "ignores shared generated reference titles"
    (let* ((project (location-source "(project :similar-sentence-chars 4 :similar-sentence-percent 50 :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" (ref :agent \"target\" \"共通の参照タイトル\"))" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" (ref :agent \"target\" \"共通の参照タイトル\"))" "agents/b.lisp")))
      (expect (count-if (lambda (s) (or (search "% similar" s) (search " shares " s)))
                        (validate (list a b) project)) :to-equal 0)))
  (it "reports similar Japanese sentences at the original source"
    (let* ((project (location-source "(project :similar-sentence-chars 6 :similar-sentence-percent 50)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"設定ファイルを読み込みます。\")" "agents/a.lisp"))
           (b (location-source (format nil "(agent \"b\" :description \"B.\"~%~%\"設定ファイルを読み込んでください。\")") "agents/b.lisp"))
           (message (find-if (lambda (s) (search "% similar" s)) (validate (list a b) project))))
      (expect message :not :to-be nil)
      (when message
        (expect (search "agents/b.lisp:3:" message) :not :to-be nil)
        (expect (search "設定ファイルを読み込んでください。" message) :not :to-be nil))))
  (it "exposes the original sentence and source of both diagnostic endpoints"
    (let* ((project (location-source "(project :similar-sentence-chars 6 :similar-sentence-percent 50)" "project.lisp"))
           (a (location-source (format nil "(agent \"a\" :description \"A.\"~%\"設定ファイルを読み込みます。\")") "agents/a.lisp"))
           (b (location-source (format nil "(agent \"b\" :description \"B.\"~%~%\"設定ファイルを読み込んでください。\")") "agents/b.lisp"))
           (diagnostic (first (prompt-generator::similarity-diagnostics (list a b) project)))
           (first (and diagnostic (prompt-generator::similarity-diagnostic-first diagnostic)))
           (second (and diagnostic (prompt-generator::similarity-diagnostic-second diagnostic))))
      (expect diagnostic :not :to-be nil)
      (when diagnostic
        (expect (prompt-generator::similarity-sentence-text first) :to-equal "設定ファイルを読み込みます。")
        (expect (prompt-generator::similarity-sentence-line first) :to-equal 2)
        (expect (prompt-generator::similarity-sentence-text second) :to-equal "設定ファイルを読み込んでください。")
        (expect (prompt-generator::similarity-sentence-line second) :to-equal 3))))
  (it "reports shared Japanese character runs"
    (let* ((project (location-source "(project :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"設定ファイルを読みます。\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"設定ファイルを保存します。\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b) project)) :to-equal 1)))
  (it "locates shared character runs beginning inside both documents"
    (let* ((project (location-source "(project :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"aa日本語で\")" "agents/a.lisp"))
           (b (location-source (format nil "(agent \"b\" :description \"B.\"~%\"before~%bb日本語で\")") "agents/b.lisp"))
           (errors (prompt-generator::shared-character-errors (list a b) project)))
      (expect (length errors) :to-equal 1)
      (expect (search "agents/b.lisp:3:" (first errors)) :not :to-be nil)
      (expect (search "日本語で" (first errors)) :not :to-be nil)))
  (it "distinguishes source strings with the same offset"
    (let ((first (copy-seq "source")) (second (copy-seq "source")))
      (expect (prompt-generator::same-source-position-p (cons first 1) (cons second 1)) :to-be nil)))
  (it "counts non-whitespace characters and requires Japanese script in a character run"
    (let* ((project (location-source "(project :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"日本 語 abcdef\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"日本 語 abcdef\")" "agents/b.lisp"))
           (c (location-source "(agent \"c\" :description \"C.\" \"abcdef\")" "agents/c.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b c) project)) :to-equal 1)
      (let ((strict (location-source "(project :shared-phrase-chars 10)" "project.lisp")))
        (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b c) strict)) :to-equal 0))))
  (it "distinguishes a line break from a space in character runs"
    (let* ((project (location-source "(project :shared-phrase-chars 5)" "project.lisp"))
           (a (location-source (format nil "(agent \"a\" :description \"A.\" ~S)" (format nil "共通表現~%の続き")) "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"共通表現 の続き\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b) project)) :to-equal 0)))
  (it "suppresses a character run with the exact same endpoints as a word run"
    (let* ((project (location-source "(project :shared-phrase-words 4 :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"日本語 alpha beta gamma\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"日本語 alpha beta gamma\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b) project)) :to-equal 1)))
  (it "keeps a character run whose source range differs from a word run"
    (let* ((project (location-source "(project :shared-phrase-words 4 :shared-phrase-chars 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"日本語 alpha beta gamma!\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"日本語 alpha beta gamma!\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b) project)) :to-equal 2)))
  (it "does not use the word limit for short Japanese sentences when a character limit is set"
    (let* ((project (location-source "(project :unique-sentence-words 1 :similar-sentence-chars 20 :similar-sentence-percent 50)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"設定します。\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"設定できます。\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search "% similar" s)) (validate (list a b) project)) :to-equal 0)))
  (it "includes Japanese sentences exactly at the character minimum"
    (let* ((project (location-source "(project :similar-sentence-chars 6 :similar-sentence-percent 99)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"日本語です。\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"日本語です！\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search "% similar" s)) (validate (list a b) project)) :to-equal 1)))
  (it "does not apply the character limit to English sentences"
    (let* ((project (location-source "(project :similar-sentence-chars 4 :similar-sentence-percent 50)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"Check settings and verify state.\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"Check settings and verify status.\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search "% similar" s)) (validate (list a b) project)) :to-equal 0))))

(defvar *reached* (make-hash-table :test #'equal)
  "How often each named input class was generated by the properties in this file.")

(defun reach (class)
  (incf (gethash class *reached* 0)))

(defun reached (class)
  (gethash class *reached* 0))

(defun messages-with (fragment messages)
  (count-if (lambda (message) (search fragment message)) messages))

(defparameter *mention-titles* '("Alpha" "beta_gamma" "Delta Echo" "omega_x"))

(defun mention-piece (form index upcase)
  (let* ((title (nth index *mention-titles*))
         (written (if upcase (string-upcase title) title)))
    (ecase form
      (0 (format nil "~S" (format nil "See \"~A\" now. " written)))
      (1 (format nil "~S" (format nil "See “~A” now. " written)))
      (2 (format nil "~S" (format nil "See ~A now. " written)))
      (3 (format nil "~S" (format nil "See `~A` now. " written)))
      (4 (format nil "\"See \" (ref :skill \"t\" ~S) \" now. \"" title)))))

(describe "plain section mentions"
  (it "reports a quoted title and a bare title with an underscore, naming the ref to write"
    (expect (problems "(instructions \"main\" (section \"hard_rules\" \"Ask.\"))"
                      "(agent \"a\" :description \"d\" \"Follow hard_rules and \\\"hard_rules\\\".\")")
            :to-equal
            (list "names section \"hard_rules\" of instructions \"main\" in plain text; write (ref :instructions \"main\" \"hard_rules\")"
                  "names section \"hard_rules\" of instructions \"main\" in plain text; write (ref :instructions \"main\" \"hard_rules\")")))

  (it-each (("a quoted string no section has" "\"See \\\"Nothing here\\\".\"")
            ("a title in a code span" "\"See `hard_rules` and `Commits`.\"")
            ("a title without an underscore written bare" "\"Write the Commits first.\"")
            ("a title inside a longer word" "\"See hard_rules_extra.\"")
            ("a ref" "(ref :instructions \"main\" \"Commits\")"))
      "does not report ~A"
      (label body)
    (declare (ignore label))
    (expect (problems "(instructions \"main\" (section \"hard_rules\" \"Ask.\") (section \"Commits\" \"C.\"))"
                      (format nil "(agent \"a\" :description \"d\" ~A)" body))
            :to-equal '()))

  (it "prefers the mentioning document's own section"
    (expect (problems "(skill \"s\" :description \"d\" (section \"Notes\" \"See \\\"Steps\\\".\") (section \"Steps\" \"x\"))"
                      "(skill \"t\" :description \"d\" (section \"Steps\" \"y\"))")
            :to-satisfy (mentions "of skill \"s\" in plain text")))

  (it-property "reports exactly the quoted titles and the bare titles with an underscore that a section has"
      ((present (gen-integer :min 0 :max 15))
       (pieces (gen-list (gen-tuple (gen-integer :min 0 :max 4) (gen-integer :min 0 :max 3)
                                    (gen-member '(nil t)))
                         :max-length 6)))
    (let* ((titles (loop for title in *mention-titles* for bit from 0
                         when (logbitp bit present) collect title))
           (pieces (remove-if (lambda (piece)
                                (and (= (first piece) 4)
                                     (not (member (nth (second piece) *mention-titles*) titles
                                                  :test #'string=))))
                              pieces))
           (expected (loop for (form index) in pieces
                           for title = (nth index *mention-titles*)
                           for has = (member title titles :test #'string=)
                           do (reach (cond ((and has (<= form 1)) "quoted title")
                                           ((and has (= form 2) (find #\_ title)) "bare underscore title")
                                           ((and has (= form 2)) "bare ordinary title")
                                           ((= form 3) "code span")
                                           ((= form 4) "ref")
                                           (t "no such section")))
                           count (and has (or (<= form 1) (and (= form 2) (find #\_ title)))))))
      (expect (messages-with "in plain text"
                             (problems (format nil "(skill \"t\" :description \"d\" ~{(section ~S \"x\")~})" titles)
                                       (format nil "(agent \"a\" :description \"d\" ~{~A ~})"
                                               (loop for (form index upcase) in pieces
                                                     collect (mention-piece form index upcase)))))
              :to-be expected)))

  (it-each (("quoted title") ("bare underscore title") ("bare ordinary title") ("code span") ("ref")
            ("no such section"))
      "reached the input class ~A"
      (class)
    (expect (plusp (reached class)) :to-be-truthy)))
(describe "shared phrases and content similarity"
  (it "reports a run across adjacent strings at the later document's first word"
    (let* ((project (location-source "(project :shared-phrase-words 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"alpha beta gamma delta\")" "agents/a.lisp"))
           (b (location-source (format nil "(agent \"b\" :description \"B.\"~%~%\"alpha beta \"~%\"gamma delta\")") "agents/b.lisp"))
           (message (find-if (lambda (s) (search " shares " s)) (validate (list a b) project))))
      (expect message :to-equal "agents/b.lisp:3: agent \"b\" shares 1 run of 4 words with agent \"a\", such as \"alpha beta gamma delta\"; keep the text in one document and refer to it from the other")))
  (it "does not join words across a ref or a code span"
    (let* ((project (location-source "(project :shared-phrase-words 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"alpha beta gamma delta\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"alpha beta \" (ref :agent \"a\" \"S\") \" gamma delta\")" "agents/b.lisp"))
           (c (location-source "(agent \"c\" :description \"C.\" \"alpha beta `hidden` gamma delta\")" "agents/c.lisp")))
      (expect (count-if (lambda (s) (search " shares " s)) (validate (list a b c) project)) :to-equal 0)))
  (it "reports whole copied sentences independently of the repeated-sentence check"
    (let* ((project (location-source "(project :shared-phrase-words 4 :unique-sentence-words 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"Alpha beta gamma delta.\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"Alpha beta gamma delta.\")" "agents/b.lisp"))
           (messages (validate (list a b) project)))
      (expect (count-if (lambda (s) (search " shares " s)) messages) :to-equal 1)
      (expect (count-if (lambda (s) (search "repeats a sentence" s)) messages) :to-equal 1)))
  (it "reports inflections within a document at the later sentence"
    (let* ((project (location-source "(project :unique-sentence-words 3 :similar-sentence-percent 60)" "project.lisp"))
           (document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%\"Cats guard doors daily. \"~%\"Cat guards door daily.\")") "agents/a.lisp"))
           (message (find-if (lambda (s) (search "two sentences" s)) (validate (list document) project))))
      (expect (subseq message 0 16) :to-equal "agents/a.lisp:4:")
      (expect (search "100% similar" message) :not :to-be nil)))
  (it "does not compare sentences that share only stopwords"
    (let* ((project (location-source "(project :unique-sentence-words 3 :similar-sentence-percent 60)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"The cat can run.\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"The dog can swim.\")" "agents/b.lisp")))
      (expect (count-if (lambda (s) (search "% similar" s)) (validate (list a b) project)) :to-equal 0)))
  (it "requires a shared phrase floor of at least four"
    (expect (location-error "(project :shared-phrase-words 4)" "project.lisp") :to-equal nil)
    (dolist (value '("3" "\"4\""))
      (let ((message (location-error (format nil "(project~%~% :shared-phrase-words ~A)" value) "project.lisp")))
        (expect (subseq message 0 15) :to-equal (if (string= value "3") "project.lisp:1:" "project.lisp:3:"))))))

(defparameter *ref-names* '("alpha" "beta-x" "gamma" "delta"))

(defparameter *kind-phrases* '("skill's" "skill," "command's" "agent's" "'s" ""))

(describe "document names before a ref"
  (it "reports a skill name that differs from the ref's id"
    (expect (problems "(skill \"testing\" :description \"d\" (section \"Choosing\" \"x\"))"
                      "(skill \"review\" :description \"d\" (section \"Choosing\" \"x\"))"
                      "(agent \"a\" :description \"d\" \"Use the review skill's \" (ref :skill \"testing\" \"Choosing\") \".\")")
            :to-equal
            (list "calls the skill of ref \"Choosing\" \"review skill's\"; the ref names skill \"testing\"")))

  (it-each (("the matching name" "\"Use the testing skill's \"")
            ("a name split by a line break" "\"Use the testing
skill’s \"")
            ("no name" "\"Use \"")
            ("a possessive that names no document" "\"Use Kent's \""))
      "accepts ~A"
      (label before)
    (declare (ignore label))
    (expect (problems "(skill \"testing\" :description \"d\" (section \"Choosing\" \"x\"))"
                      (format nil "(agent \"a\" :description \"d\" ~A (ref :skill \"testing\" \"Choosing\") \".\")"
                              before))
            :to-equal '()))

  (it-property "reports a name exactly when it differs from the ref's id or names another kind"
      ((pieces (gen-list (gen-tuple (gen-integer :min 0 :max 3) (gen-integer :min 0 :max 5)
                                    (gen-integer :min 0 :max 2) (gen-member '(nil t))
                                    (gen-member '(nil t)))
                         :max-length 5)))
    (let ((expected
            (loop for (name-index phrase-index target-index curly wrapped) in pieces
                  for name = (nth name-index *ref-names*)
                  for phrase = (nth phrase-index *kind-phrases*)
                  for target = (nth target-index *ref-names*)
                  for report = (cond ((string= phrase "") nil)
                                     ((string= phrase "'s")
                                      (and (string/= name "delta") (string/= name target)))
                                     ((member phrase '("skill's" "skill,") :test #'string=)
                                      (string/= name target))
                                     (t t))
                  do (reach (cond ((string= phrase "") "no name")
                                  (report "mismatch")
                                  (t "match")))
                  count report))
          (caller (format nil "(agent \"a\" :description \"d\" ~{~A ~})"
                          (loop for (name-index phrase-index target-index curly wrapped) in pieces
                                for phrase = (nth phrase-index *kind-phrases*)
                                for text = (cond ((string= phrase "") "Then ")
                                                 ((string= phrase "'s")
                                                  (format nil "Then ~A's " (nth name-index *ref-names*)))
                                                 (t (format nil "Then the ~A~:[ ~;~%~]~A "
                                                            (nth name-index *ref-names*) wrapped phrase)))
                                collect (format nil "~S (ref :skill ~S \"S\") \". \""
                                                (if curly (substitute #\’ #\' (coerce text '(vector character))) text)
                                                (nth target-index *ref-names*))))))
      (expect (messages-with "the ref names"
                             (apply #'problems caller
                                    (loop for name in (butlast *ref-names*)
                                          collect (format nil "(skill ~S :description \"d\" (section \"S\" \"x\"))" name))))
              :to-be expected)))

  (it-each (("no name") ("mismatch") ("match"))
      "reached the input class ~A"
      (class)
    (expect (plusp (reached class)) :to-be-truthy)))
(describe "reference paths and instructions filenames"
  (it "reports plain and code-span paths at their source string and skips link text"
    (let* ((a (location-source (format nil "(agent \"a\" :description \"A.\"~%~%\"See references/rendering.md and `references/gone.md`.\"~%(link (:reference \"ui/rendering\") \"references/rendering.md\"))") "agents/a.lisp"))
           (reference (location-source "(reference \"ui/rendering\" \"Text.\")" "skills/ui/references/rendering.lisp"))
           (skill (location-source "(skill \"ui\" :description \"UI.\" \"Text.\")" "skills/ui/SKILL.lisp"))
           (messages (remove-if-not (lambda (s) (search "names references/" s)) (validate (list a reference skill)))))
      (expect messages :to-equal
              (list "agents/a.lisp:3: names references/rendering.md in plain text; write (link (:reference \"ui/rendering\") ...)"
                    "agents/a.lisp:3: names references/gone.md, which no reference generates"))))
  (it "lists every reference with a dotted filename"
    (let* ((a (location-source (format nil "(agent \"a\" :description \"A.\"~%~%\"See references/render.v2.md.\")") "agents/a.lisp"))
           (r1 (location-source "(reference \"ui/render.v2\" \"Text.\")" "skills/ui/references/render.v2.lisp"))
           (r2 (location-source "(reference \"other/render.v2\" \"Text.\")" "skills/other/references/render.v2.lisp"))
           (messages (remove-if-not (lambda (s) (search "names references/" s)) (validate (list a r1 r2)))))
      (expect messages :to-equal
              (list "agents/a.lisp:3: names references/render.v2.md in plain text; write (link (:reference \"ui/render.v2\") ...) or (link (:reference \"other/render.v2\") ...)"))))
  (it "reports an instructions filename at the string for targets that write the document"
    (let* ((project (location-source "(project :targets ((:codex \"codex\")))" "project.lisp"))
           (instructions (location-source "(instructions \"main\" (section \"hard_rules\" \"Text.\"))" "instructions/main.lisp"))
           (a (location-source (format nil "(agent \"a\" :description \"A.\"~%~%\"Read CLAUDE.md \"~%(ref :instructions \"main\" \"hard_rules\"))") "agents/a.lisp"))
           (messages (remove-if-not (lambda (s) (search "before ref" s)) (validate (list a instructions) project))))
      (expect messages :to-equal (list "agents/a.lisp:3: writes CLAUDE.md before ref \"hard_rules\", but target \"codex\" writes the instructions as AGENTS.md; drop the file name"))
      (expect (remove-if-not (lambda (s) (search "before ref" s)) (validate (list a instructions))) :to-equal nil))))
(describe "G5 and G6 regression boundaries"
  (it "ignores an instructions filename in a document excluded from the codex target"
    (let* ((project (location-source "(project :targets ((:claude-code \"claude-code\") (:codex \"codex\")))" "project.lisp"))
           (doc (location-source "(agent \"a\" :description \"A.\" :targets (\"claude-code\") \"CLAUDE.md \" (ref :instructions \"main\" \"Rules\"))" "agents/a.lisp")))
      (expect (remove-if-not (lambda (s) (search "before ref" s)) (validate (list doc) project)) :to-equal nil)))
  (it "ignores a filename before a ref to a skill"
    (let* ((project (location-source "(project :targets ((:codex \"codex\")))" "project.lisp"))
           (doc (location-source "(agent \"a\" :description \"A.\" \"CLAUDE.md \" (ref :skill \"s\" \"Rules\"))" "agents/a.lisp")))
      (expect (remove-if-not (lambda (s) (search "before ref" s)) (validate (list doc) project)) :to-equal nil)))
  (it "finds a reference path in a later string of the run"
    (let* ((doc (location-source (format nil "(agent \"e\" :description \"E.\"~%\"First \"~%\"references/gone.md\")") "agents/e.lisp"))
           (message (find-if (lambda (s) (search "names references/" s)) (validate (list doc)))))
      (expect message :to-equal "agents/e.lisp:3: names references/gone.md, which no reference generates")))
  (it "locates a shared phrase in a later string of the run"
    (let* ((project (location-source "(project :shared-phrase-words 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"alpha beta gamma delta\")" "agents/a.lisp"))
           (d (location-source (format nil "(agent \"d\" :description \"D.\"~%\"extra \"~%\"alpha beta gamma delta\")") "agents/d.lisp"))
           (message (find-if (lambda (s) (search " shares " s)) (validate (list a d) project))))
      (expect message :to-equal "agents/d.lisp:3: agent \"d\" shares 1 run of 4 words with agent \"a\", such as \"alpha beta gamma delta\"; keep the text in one document and refer to it from the other")))
  (it "does not count link text as shared prose"
    (let* ((project (location-source "(project :shared-phrase-words 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"alpha beta gamma delta\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" (link \"https://example.org\" \"alpha beta gamma delta\"))" "agents/b.lisp")))
      (expect (remove-if-not (lambda (s) (search " shares " s)) (validate (list a b) project)) :to-equal nil)))
  (it "quotes the first of multiple shared runs"
    (let* ((project (location-source "(project :shared-phrase-words 4)" "project.lisp"))
           (a (location-source "(agent \"a\" :description \"A.\" \"alpha beta gamma delta `x` red green blue gold\")" "agents/a.lisp"))
           (b (location-source "(agent \"b\" :description \"B.\" \"alpha beta gamma delta `x` red green blue gold\")" "agents/b.lisp"))
           (message (find-if (lambda (s) (search " shares " s)) (validate (list a b) project))))
      (expect message :to-equal "agents/b.lisp:1: agent \"b\" shares 2 runs of 4 words with agent \"a\", such as \"alpha beta gamma delta\"; keep the text in one document and refer to it from the other")))
  (it "recognizes a newline between an instructions filename and ref"
    (let* ((project (location-source "(project :targets ((:codex \"codex\")))" "project.lisp"))
           (doc (location-source (format nil "(agent \"a\" :description \"A.\"~%~%\"CLAUDE.md~%\" (ref :instructions \"main\" \"Rules\"))") "agents/a.lisp"))
           (message (find-if (lambda (s) (search "before ref" s)) (validate (list doc) project))))
      (expect message :to-equal "agents/a.lisp:3: writes CLAUDE.md before ref \"Rules\", but target \"codex\" writes the instructions as AGENTS.md; drop the file name")))
  (it "ignores paths with invalid reference filename segments"
    (let* ((doc (location-source "(agent \"a\" :description \"A.\" \"references/-bad.md references/bad!name.md\")" "agents/a.lisp")))
      (expect (remove-if-not (lambda (s) (search "names references/" s)) (validate (list doc))) :to-equal nil))))
