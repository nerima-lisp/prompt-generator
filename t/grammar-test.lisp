(in-package #:prompt-generator/test)

(defun generated (&rest paths-and-texts)
  "The files the sources PATHS-AND-TEXTS generate as (path . text), and the problems that block
them, or the source error as the only problem."
  (handler-case
      (multiple-value-bind (documents project)
          (prompt-generator::parse-sources
           (source-entries (loop for (path text) on paths-and-texts by #'cddr
                                 collect (cons path (q text)))))
        (let ((problems (validate documents project)))
          (values (and (null problems) (prompt-generator::outputs documents project)) problems)))
    (source-error (condition) (values '() (list (princ-to-string condition))))))

(defun generated-file (path &rest paths-and-texts)
  (multiple-value-bind (outputs problems) (apply #'generated paths-and-texts)
    (expect problems :to-equal '())
    (cdr (assoc path outputs :test #'string=))))

(defun generated-problems (&rest paths-and-texts)
  (nth-value 1 (apply #'generated paths-and-texts)))

(defun line-of (text line)
  (find line (uiop:split-string text :separator '(#\Newline)) :test #'string=))

(defparameter *story-template*
  "(template 'story' :kind :section :fields ((:state :label 'State' :required :true :one-of ('current' 'retired'))) :status :state :current ('current'))")

(describe "link text and section links"
  (it "renders the target page's title when a link has no text"
    (expect (line-of (generated-file "docs/a.md"
                                     "docs/a.lisp" "(page 'docs/a' :title 'A' (link (:page 'docs/sub/b')) '.')"
                                     "docs/sub/b.lisp" "(page 'docs/sub/b' :title 'B title' 'b')")
                     "[B title](sub/b.md).")
            :to-be-truthy))

  (it-each (("(page 'docs/b' 'b')" "link to page \"docs/b\" has no text, and the page has no :title")
            ("(page 'docs/b' :title 'B [x]' 'b')" "cannot use the title of page \"docs/b\" as link text: it contains [ or ]"))
      "reports a link without text to ~A"
      (target message)
    (expect (generated-problems "docs/a.lisp" "(page 'docs/a' :title 'A' (link (:page 'docs/b')) '.')"
                                "docs/b.lisp" target)
            :to-satisfy (mentions message)))

  (it "links to a section with GitHub's anchor, numbering repeated headings"
    (expect (line-of (generated-file "docs/a.md"
                                     "docs/a.lisp" "(page 'docs/a' :title 'A' (link (:page 'docs/b' 'AB-1')) ' ' (link (:page 'docs/b' '入らない（F1）') 'x') '.')"
                                     "docs/b.lisp" "(page 'docs/b' :title 'AB' (section 'AB' 's') (section 'AB-1' 's') (section '入らない（F1）' 's'))")
                     "[\"AB-1\"](b.md#ab-1-1) [x](b.md#入らないf1).")
            :to-be-truthy))

  (it-each (("1.3 Results" "13-results")
            ("A5 Pro を買う" "a5-pro-を買う")
            ("Ⓐ and Σ" "ⓐ-and-σ")
            ("C++ & Go: notes!" "c--go-notes"))
      "slugs ~S as ~S"
      (title anchor)
    (expect (prompt-generator::heading-slug title) :to-equal anchor))

  (it-each (("Nope" "link to missing section \"Nope\" in page \"docs/b\"")
            ("Same" "link to section \"Same\" is ambiguous: 2 sections in page \"docs/b\"")
            ("a_b" "cannot link to section \"a_b\" of page \"docs/b\": its title has Markdown markup characters")
            (" x" "cannot link to section \" x\" of page \"docs/b\": its title starts or ends with whitespace"))
      "reports a link to section ~S"
      (title message)
    (expect (generated-problems "docs/a.lisp" (format nil "(page 'docs/a' :title 'A' (link (:page 'docs/b' '~A')) '.')" title)
                                "docs/b.lisp" "(page 'docs/b' :title 'B' (section 'P' (section 'Same' 's') (section 'a_b' 's') (section ' x' 's')) (section 'Q' (section 'Same' 's')))")
            :to-satisfy (mentions message))))

(defparameter *area-adr*
  "(template 'adr' :kind :page :directory 'docs/d' :fields ((:status :label 'Status' :required :true :one-of ('accepted' 'proposed')) (:area :label 'Area' :required :true :one-of ('Input' 'Business'))) :status :status :current ('accepted'))")

(defun area-adrs ()
  (list "templates/adr.lisp" *area-adr*
        "docs/d/0002-b.lisp" "(adr '0002-b' :title '0002 B' :status 'proposed' :area 'Input' 'b')"
        "docs/d/0001-a.lisp" "(adr '0001-a' :title '0001 A' :status 'accepted' :area 'Input' 'a')"
        "docs/d/0003-c.lisp" "(adr '0003-c' :status 'accepted' :area 'Business' 'c')"))

(describe "index"
  (it "renders one row per selected use in id order, linking a use that is not current"
    (let ((text (apply #'generated-file "docs/d/README.md"
                       "docs/d/README.lisp" "(page 'docs/d/README' :title 'Decisions' (section 'Input' (index 'adr' :where ((:area 'Input')) :columns ((:title 'Title') (:status 'Status')))) (section 'Business' (index 'adr' :where ((:area 'Business')) :columns ((:title 'Title') (:id 'Id')))))"
                       (area-adrs))))
      (expect (search (format nil "| Title | Status |~%|---|---|~%| [0001 A](0001-a.md) | accepted |~%| [0002 B](0002-b.md) | proposed |")
                      text)
              :to-be-truthy)
      (expect (search "| [0003-c](0003-c.md) | 0003-c |" text) :to-be-truthy)))

  (it "reports a use that no index selects and an index that selects nothing"
    (let ((problems (apply #'generated-problems
                           "docs/d/README.lisp" "(page 'docs/d/README' :title 'D' (index 'adr' :where ((:area 'Input') (:status 'accepted')) :columns ((:id 'Id'))) (index 'adr' :where ((:area 'Business') (:status 'proposed')) :columns ((:id 'Id'))))"
                           (area-adrs))))
      (expect problems :to-satisfy (mentions "adr \"0002-b\" appears in no (index \"adr\"); widen a :where or add an index"))
      (expect problems :to-satisfy (mentions "(index \"adr\") selects no use; check :where"))))

  (it-each (("((:area 'Nope'))" "(index \"adr\") :where :AREA has \"Nope\"; expected one of \"Input\", \"Business\"")
            ("((:title 'x'))" ":where names :TITLE, which is not a :text or :list field"))
      "rejects :where ~A"
      (where message)
    (expect (apply #'generated-problems
                   "docs/d/README.lisp" (format nil "(page 'docs/d/README' :title 'D' (index 'adr' :where ~A :columns ((:id 'Id'))))" where)
                   (area-adrs))
            :to-satisfy (mentions message))))

(describe "repeated sentences counted in characters"
  (let ((a "(page 'docs/a' :title 'A' '最初の文書だけにある文です。同じ文をここに書いて、二つの文書で繰り返す。')")
        (b "(page 'docs/b' :title 'B' '二つ目の文書だけにある文です。同じ文をここに書いて、二つの文書で繰り返す。')"))
    (it "reports a sentence of at least N characters that two documents share"
      (expect (generated-problems "project.lisp" "(project :unique-sentence-chars 20)" "docs/a.lisp" a "docs/b.lisp" b)
              :to-satisfy (mentions "page \"docs/b\" shares a sentence with page \"docs/a\": \"同じ文をここに書いて、二つの文書で繰り返す。\"")))

    (it-each (("(project :unique-sentence-chars 50)") ("(project :unique-sentence-words 3)"))
        "reports nothing with ~A"
        (project)
      (expect (generated-problems "project.lisp" project "docs/a.lisp" a "docs/b.lisp" b) :to-equal '()))))

(describe "plain links to a declared source"
  (it-each (("https://example.com/pricing/") ("https://example.com/pricing"))
      "reports a plain link to ~A"
      (url)
    (expect (generated-problems "project.lisp" "(project :principles (('Pricing' 'https://example.com/pricing')))"
                                "docs/a.lisp" (format nil "(page 'docs/a' (principle 'Pricing') ' and ' (link '~A' 'p') '.')" url))
            :to-equal (list (format nil "docs/a.lisp:1: links to ~S, the source of principle \"Pricing\"; write (principle \"Pricing\")" url))))

  (it "passes a citation of the principle"
    (expect (generated-problems "project.lisp" "(project :principles (('Pricing' 'https://example.com/pricing')))"
                                "docs/a.lisp" "(page 'docs/a' (principle 'Pricing') '.')")
            :to-equal '())))

(describe "label lists"
  (it "joins labels with :label-list-separator and no conjunction"
    (expect (line-of (generated-file "docs/a.md"
                                     "project.lisp" "(project :label-list-separator '、' :label-sets (('v' ('OK' '注意' 'NG')) ('p' ('あり' 'なし'))))"
                                     "docs/a.lisp" "(page 'docs/a' (labels 'v') ' と ' (labels 'p') '。')")
                     "OK、注意、NG と あり、なし。")
            :to-be-truthy)))

(describe "exceptions to guarded facts"
  (let ((project "(project :facts (('outlet' '1500W')) :guarded-facts (('outlet' :except ((:page 'docs/q' 'Quotes the source.')))))"))
    (it "passes a copy in the excepted page and reports one elsewhere"
      (expect (generated-problems "project.lisp" project
                                  "docs/a.lisp" "(page 'docs/a' 'The limit is 1500W.')"
                                  "docs/q.lisp" "(page 'docs/q' 'Up to 1500W, ' (fact 'outlet') '.')")
              :to-equal '("docs/a.lisp:1: writes \"1500W\", the value of fact \"outlet\"; write (fact \"outlet\") so the two cannot drift apart")))

    (it "reports an exception for a page that no longer writes the value, or that is missing"
      (expect (generated-problems "project.lisp" project "docs/q.lisp" "(page 'docs/q' (fact 'outlet') '.')")
              :to-equal '("project.lisp:1: guarded fact \"outlet\" excepts page \"docs/q\", which no longer writes \"1500W\""))
      (expect (generated-problems "project.lisp" project "docs/a.lisp" "(page 'docs/a' (fact 'outlet') '.')")
              :to-equal '("project.lisp:1: guarded fact \"outlet\" excepts missing page \"docs/q\"")))))

(defparameter *scenario-template*
  "(template 'scenario' :kind :section :label-separator '：' :fields ((:premise :label '前提' :type :inline :required :true) (:note :label 'Note')))")

(describe "section templates"
  (it "renders a use as a heading of its id and title, its fields, and its body"
    (expect (search (format nil "### H5 境目~%~%- 前提：幅は 600mm。~%- Note：n~%~%Body.")
                    (generated-file "docs/s.md"
                                    "templates/scenario.lisp" *scenario-template*
                                    "project.lisp" "(project :facts (('aisle' '600mm')))"
                                    "docs/s.lisp" "(page 'docs/s' (section 'T' (scenario 'H5' :title '境目' :premise ('幅は ' (fact 'aisle') '。') :note 'n' 'Body.')))"))
            :to-be-truthy))

  (it-each (("(page 'docs/s' (scenario 'H5' :title 'x' :premise 'p') (scenario 'h5' :title 'y' :premise 'p'))" "scenario \"h5\" is defined twice; the first is in docs/s.lisp")
            ("(page 'docs/s' (scenario 'H5' :title 'x'))" "scenario \"H5\" is missing the required field :PREMISE")
            ("(page 'docs/s' (scenario 'H5' :premise 'p'))" "scenario \"H5\" needs :title")
            ("(page 'docs/s' (link (:page 'docs/s' 'H5 x')) (scenario 'H5' :title 'x' :premise 'p'))" nil))
      "checks the uses in ~A"
      (page message)
    (let ((problems (generated-problems "templates/scenario.lisp" *scenario-template* "docs/s.lisp" page)))
      (if message
          (expect problems :to-satisfy (mentions message))
          (expect problems :to-equal '()))))

  (it "reports a section use outside a page"
    (expect (generated-problems "templates/scenario.lisp" *scenario-template*
                                "skills/s/SKILL.lisp" "(skill 's' :description 'd' (scenario 'H1' :title 'x' :premise 'p'))")
            :to-satisfy (mentions "section template \"scenario\" is used in skill \"s\"; section templates are for pages")))

  (it-each (("(template 'index' :kind :page :directory 'd')" "template name \"index\" is reserved: it is a form name")
            ("(template 'link' :kind :section)" "template name \"link\" is reserved: it is a form name")
            ("(template 's' :kind :section :directory 'd')" "section template \"s\" takes no :directory")
            ("(template 's' :kind :section :fields ((:p :label 'P' :type :inline :one-of ('a'))))" "field :P of template \"s\" has type :inline, which cannot take :one-of")
            ("(template 's' :kind :section :fields ((:p :label 'P' :type :inline :disjoint :q) (:q :label 'Q')))" "field :P of template \"s\" has type :inline, which cannot take :disjoint")
            ("(template 's' :kind :section :fields ((:p :label 'P' :type :inline :retires ('x'))))" "field :P of template \"s\" has type :inline, which cannot take :retires"))
      "rejects ~A"
      (template message)
    (expect (generated-problems "templates/t.lisp" template) :to-satisfy (mentions message)))

  (it "reads :inline values, and not :text values, for guarded facts"
    (expect (generated-problems "templates/scenario.lisp" *scenario-template*
                                "project.lisp" "(project :facts (('aisle' '600mm')) :guarded-facts :all)"
                                "docs/s.lisp" "(page 'docs/s' (fact 'aisle') (scenario 'H1' :title 'x' :premise '600mm 以上' :note '600mm'))")
            :to-equal '("docs/s.lisp:1: writes \"600mm\", the value of fact \"aisle\"; write (fact \"aisle\") so the two cannot drift apart"))))

(describe "uses across templates"
  (let ((stories "(page 'docs/stories' (section 'A' (story 'A1' :title 'one' :state 'current' 's') (story 'A2' :title 'two' :state 'retired' 'See ' (use 'story' 'A3') '.') (story 'A3' :title 'three' :state 'retired' 's')))"))
    (it "renders a use as a link to the heading of the use"
      (expect (line-of (generated-file "docs/poc.md" "templates/story.lisp" *story-template* "docs/stories.lisp" stories
                                       "docs/poc.lisp" "(page 'docs/poc' (use 'story' 'A1') '.')")
                       "[A1](stories.md#a1-one).")
              :to-be-truthy))

    (it "reports a link from a current page to a use that is not current, but not one between retired uses"
      (expect (generated-problems "templates/story.lisp" *story-template* "docs/stories.lisp" stories
                                  "docs/poc.lisp" "(page 'docs/poc' (use 'story' 'A2') '.')")
              :to-equal '("docs/poc.lisp:1: links to story \"A2\", whose status is \"retired\"")))

    (it-each (("(page 'docs/poc' (use 'story' 'A9') '.')" "use names missing story \"A9\"")
              ("(page 'docs/poc' (link (:page 'docs/stories') (use 'story' 'A1')))" "holds a use, which is a link itself"))
        "reports ~A"
        (page message)
      (expect (generated-problems "templates/story.lisp" *story-template* "docs/stories.lisp" stories "docs/poc.lisp" page)
              :to-satisfy (mentions message))))

  (it "reports a :refs value that names no use of the other template"
    (expect (generated-problems "templates/story.lisp" *story-template*
                                "templates/check.lisp" "(template 'check' :kind :section :fields ((:verifies :label 'Verifies' :type :refs :template 'story')))"
                                "docs/stories.lisp" "(page 'docs/stories' (story 'A1' :title 'one' :state 'current' 's') (check 'C1' :title 'c' :verifies ('A1' 'A7')))")
            :to-satisfy (mentions "check field :VERIFIES names \"A7\", which is not a use of template \"story\""))))

(describe "coverage of template uses"
  (let ((templates (list "templates/check.lisp" "(template 'check' :kind :section :fields ((:verifies :label 'Verifies' :type :refs :template 'req')))"
                         "templates/req.lisp" "(template 'req' :kind :section :covered-by ((:page 'docs/poc') (:refs 'check' :verifies :except (('I2' 'Not testable yet.')))))")))
    (it "reports a current use that a :covered-by entry does not name"
      (expect (apply #'generated-problems
                     "docs/items.lisp" "(page 'docs/items' (req 'I1' :title 'a') (req 'I2' :title 'b') (req 'I3' :title 'c') (check 'C1' :title 'c' :verifies ('I1')))"
                     "docs/poc.lisp" "(page 'docs/poc' (use 'req' 'I1') (use 'req' 'I2'))"
                     templates)
              :to-equal '("docs/items.lisp:1: req \"I3\" is not named in page \"docs/poc\" (template \"req\", :covered-by)"
                          "docs/items.lisp:1: req \"I3\" is not named in :VERIFIES of any check (template \"req\", :covered-by)")))

    (it "reports an exception for a use that is named anyway"
      (expect (apply #'generated-problems
                     "docs/items.lisp" "(page 'docs/items' (req 'I1' :title 'a') (req 'I2' :title 'b') (check 'C1' :title 'c' :verifies ('I1' 'I2')))"
                     "docs/poc.lisp" "(page 'docs/poc' (use 'req' 'I1') (use 'req' 'I2'))"
                     templates)
              :to-satisfy (mentions "req :covered-by excepts \"I2\", which check :VERIFIES already names")))))

(describe "template names and index titles"
  (it "finds uses whatever the case of the template name in :template and use"
    (expect (generated-problems "templates/story.lisp" *story-template*
                                "templates/check.lisp" "(template 'check' :kind :section :fields ((:verifies :label 'Verifies' :type :refs :template 'Story')))"
                                "docs/stories.lisp" "(page 'docs/stories' (story 'A1' :title 'one' :state 'current' 's') (check 'C1' :title 'c' :verifies ('A1')))"
                                "docs/poc.lisp" "(page 'docs/poc' (use 'Story' 'A1') '.')")
            :to-equal '()))

  (it "accepts a template named constraint, as v0.2.0 did"
    (expect (generated-problems "templates/constraint.lisp" "(template 'constraint' :kind :page :directory 'docs/c')"
                                "docs/c/one.lisp" "(constraint 'one' :title 'One' 'x')")
            :to-equal '()))

  (it "reports a title with [ or ] that an index would use as link text"
    (expect (apply #'generated-problems
                   "docs/d/README.lisp" "(page 'docs/d/README' :title 'D' (index 'adr' :columns ((:title 'Title'))))"
                   (append (area-adrs) (list "docs/d/0004-d.lisp" "(adr '0004-d' :title 'A [draft]' :status 'accepted' :area 'Input' 'd')")))
            :to-satisfy (mentions "cannot use the title of adr \"0004-d\" as link text: it contains [ or ]"))))

(describe "mutants of the new checks"
  (it-each (("repeated-chars-sentence" "shares a sentence"
             (("project.lisp" . "(project :unique-sentence-chars 20)")
              ("docs/a.lisp" . "(page \"docs/a\" \"最初の文書にだけ書いてある、二十字を超える長さの文です。\")")
              ("docs/b.lisp" . "(page \"docs/b\" \"二つ目の文書にだけ書いてある、二十字を超える長さの文です。\")")))
            ("plain-source-link" "the source of principle"
             (("project.lisp" . "(project :principles ((\"Pricing\" \"https://example.com/pricing\")))")
              ("docs/a.lisp" . "(page \"docs/a\" \"See \" (principle \"Pricing\") \".\")"))))
      "catches ~A mutants, which survive without their check"
      (class fragment sources)
    (let ((caught (assoc class (mutant-rows :sources sources) :test #'string=))
          (missed (assoc class (mutant-rows :sources sources :validator (without-messages fragment)) :test #'string=)))
      (expect (list (third caught) (plusp (fourth caught)) (fifth caught)) :to-equal '(t t nil))
      (expect (length (fifth missed)) :to-equal (fourth missed)))))
