(in-package #:prompt-generator/test)

(defun q (text)
  "TEXT with each ' replaced by a double quote, so a source reads without escapes."
  (substitute #\" #\' text))

(defparameter *adr-template*
  (q "(template 'adr' :kind :page :directory 'docs/decisions' :separator '、'
  :fields ((:status :label '状態' :required :true :one-of ('承認' '置き換え済み' '却下'))
           (:date :label '日付' :type :date :required :true)
           (:supersedes :label '置き換える決定' :type :refs :retires ('置き換え済み'))
           (:decides :label '論点' :type :list :unique :true)
           (:excludes :label '対象外' :type :list :disjoint :covers)
           (:covers :label '対象' :type :list))
  :status :status :current ('承認')
  :sections ('背景' '決定'))"))

(defun adr (id &rest options-and-body)
  "The source path and text of an ADR use whose options and body are the texts in OPTIONS-AND-BODY."
  (list (format nil "docs/decisions/~A.lisp" id)
        (q (format nil "(adr '~A' ~{~A~^ ~})" id options-and-body))))

(defparameter *adr-sections*
  (q "(section '背景' '理由がある。') (section '決定' '決めた。')"))

(defun sources-problems (&rest paths-and-texts)
  "Validation messages, or the source error, for the sources PATHS-AND-TEXTS, read with paths."
  (handler-case
      (multiple-value-bind (documents project)
          (prompt-generator::parse-sources
           (source-entries (loop for (path text) on paths-and-texts by #'cddr
                                 collect (cons path text))))
        (validate documents project))
    (source-error (condition) (list (princ-to-string condition)))))

(defun adr-problems (&rest uses)
  "Problems of the ADR template with the USES, each a list from ADR."
  (apply #'sources-problems "templates/adr.lisp" *adr-template* (apply #'append uses)))

(defun accepted (id &rest more)
  (apply #'adr id (q ":status '承認' :date '2026-12-15'") (append more (list *adr-sections*))))

(defun superseded (id)
  (adr id (q ":status '置き換え済み' :date '2026-12-01'") *adr-sections*))

(describe "templates"
  (it "expands a use into a page that opens with its fields, and generates and checks it"
    (with-project (source output)
      (apply #'write-sources source
             "templates/adr.lisp" *adr-template*
             (append (superseded "0001-old")
                     (adr "0002-new" (q ":title '0002 新しい決定' :status '承認' :date '2026-12-15'
  :supersedes ('0001-old') :decides ('aisle' 'price')") *adr-sections*)))
      (multiple-value-bind (changes problems) (generate-tree source output)
        (expect problems :to-equal '())
        (expect changes :to-equal '((:write "docs/decisions/0001-old.md")
                                    (:write "docs/decisions/0002-new.md"))))
      (expect (read-file output "docs/decisions/0002-new.md")
              :to-equal (format nil "# 0002 新しい決定~%~%- 状態: 承認~%- 日付: 2026-12-15~%~
- 置き換える決定: [0001-old](0001-old.md)~%- 論点: aisle、price~%~%## 背景~%~%理由がある。~%~%## 決定~%~%決めた。~%"))
      (expect (check-tree source output) :to-equal '())))

  (it "reads a use that comes before its template in path order"
    (expect (sources-problems "a/0001.lisp" (q "(note '0001' :topic 'x' 'Text.')")
                              "z/note.lisp" (q "(template 'note' :kind :page :directory 'a'
  :fields ((:topic :label 'Topic')))"))
            :to-equal '()))

  (it-each ((":status '承認'" "missing the required field :DATE")
            (":status '承認' :date '2026-02-30'" "needs a YYYY-MM-DD date, got \"2026-02-30\"")
            (":status '承認' :date '-026-12-15'" "needs a YYYY-MM-DD date, got \"-026-12-15\"")
            (":status '承認' :date '２０２６-12-15'" "needs a YYYY-MM-DD date, got \"２０２６-12-15\"")
            (":status '承認' :date '2026-12-15' :excludes :decides :covers ('a')" "adr field :EXCLUDES needs a non-empty list")
            (":status '保留' :date '2026-12-15'" "field :STATUS has \"保留\"; expected one of")
            (":status '承認' :date '2026-12-15' :owner 'me'" "unknown option :OWNER")
            (":status '承認' :date '2026-12-15' :supersedes '0001'" "needs a non-empty list of distinct adr ids")
            (":status '承認' :date '2026-12-15' :decides ('a' 'a')" "needs a non-empty list of distinct strings"))
      "rejects a use with ~A"
    (options message)
    (expect (adr-problems (adr "0003-x" options *adr-sections*)) :to-satisfy (mentions message)))

  (it "reports a field error at the line of the value in the use's source"
    (expect (adr-problems (adr "0003-x" (q ":status '承認'
  :date '2026-13-01'") *adr-sections*))
            :to-satisfy (mentions "docs/decisions/0003-x.lisp:2: adr field :DATE needs a YYYY-MM-DD date")))

  (it "rejects a use that lacks a required section or has them out of order"
    (expect (adr-problems (adr "0003-x" (q ":status '承認' :date '2026-12-15' (section '決定' 'x') (section '背景' 'y')")))
            :to-satisfy (mentions "needs the sections \"背景\", \"決定\" in this order; \"決定\" is missing or out of order")))

  (it-each (("(template 'a' :kind :skill :directory 'd')" "needs :kind :page")
            ("(template 'skill' :kind :page :directory 'd')" "takes the name of a built-in form")
            ("(template 'a' :kind :page :directory 'd/../e')" "needs a :directory of page id segments")
            ("(template 'a' :kind :page :directory 'd' :fields ((:title :label 'T')))" "field :title is reserved")
            ("(template 'a' :kind :page :directory 'd' :fields ((:x :label 'X') (:x :label 'Y')))" "declares field :X twice")
            ("(template 'a' :kind :page :directory 'd' :fields ((:x :type :number :label 'X')))" "has :type :NUMBER")
            ("(template 'a' :kind :page :directory 'd' :fields ((:x :label 'X')) :status :x)" "needs a required :text field with :one-of")
            ("(template 'a' :kind :page :directory 'd' :fields ((:s :label 'S' :required :true :one-of ('a'))) :current ('a'))" ":current needs :status")
            ("(template 'a' :kind :page :directory 'd' :fields ((:s :label 'S' :required :true :one-of ('a'))) :status :s)" ":status needs :current")
            ("(template 'a' :kind :page :directory 'd' :fields ((:s :label 'S' :required :true :one-of ('a'))) :status :s :current ('b'))" ":current needs distinct values")
            ("(template 'a' :kind :page :directory 'd' :fields ((:x :label 'X' :retires ('a'))))" ":retires needs a :refs field")
            ("(template 'a' :kind :page :directory 'd' :fields ((:x :label 'X' :type :refs :retires ('a'))))" ":retires needs :status")
            ("(template 'a' :kind :page :directory 'd' :fields ((:x :label 'X' :disjoint :y)))" ":disjoint :Y names no other")
            ("(template 'a' :kind :page :directory 'd' :fields ((:x :label 'X' :type :refs :unique :true)))" ":unique applies to"))
      "rejects the template ~A"
    (text message)
    (expect (sources-problems "t.lisp" (q text)) :to-satisfy (mentions message)))

  (it "rejects two templates with the same name, ignoring case"
    (expect (sources-problems "a.lisp" (q "(template 'note' :kind :page :directory 'a')")
                              "b.lisp" (q "(template 'Note' :kind :page :directory 'b')"))
            :to-satisfy (mentions "b.lisp:1: template \"Note\" is defined twice; the first is in a.lisp")))

  (it "treats a use of an undefined template as an unknown form"
    (expect (sources-problems "a/x.lisp" (q "(memo 'x' 'Text.')"))
            :to-satisfy (mentions "expected a document form"))))

(describe "template consistency"
  (it "accepts decisions whose statuses and supersessions agree"
    (expect (adr-problems (superseded "0001-old")
                          (accepted "0002-new" (q ":supersedes ('0001-old')")))
            :to-equal '()))

  (it "reports a retired decision whose status says it is still current"
    (expect (adr-problems (accepted "0001-old")
                          (accepted "0002-new" (q ":supersedes ('0001-old')")))
            :to-satisfy (mentions "docs/decisions/0002-new.lisp:1: adr \"docs/decisions/0002-new\" retires \"0001-old\" in :SUPERSEDES, but its status is \"承認\"")))

  (it "reports a decision marked replaced that no decision retires"
    (expect (adr-problems (superseded "0001-old"))
            :to-satisfy (mentions "has status \"置き換え済み\", but no adr names it in :SUPERSEDES")))

  (it "reports a ref to a page that is not a use of the template"
    (expect (adr-problems (list "docs/decisions/notes.lisp" (q "(page 'docs/decisions/notes' 'Text.')"))
                          (accepted "0002-new" (q ":supersedes ('notes')")))
            :to-satisfy (mentions "adr field :SUPERSEDES names \"notes\", which is not a use of template \"adr\"")))

  (it "reports a decision that names itself in a :refs field"
    (expect (adr-problems (accepted "0001-a" (q ":supersedes ('0001-a')")))
            :to-satisfy (mentions "adr field :SUPERSEDES names the document itself")))

  (it "reports a current page that links to a retired decision, naming its replacement"
    (let ((problems (adr-problems (superseded "0001-old")
                                  (accepted "0002-new" (q ":supersedes ('0001-old')"))
                                  (accepted "0003-other" (q "'See ' (link (:page 'docs/decisions/0001-old') 'the old rule') '.'"))
                                  (list "docs/guide.lisp" (q "(page 'docs/guide' (link (:page 'docs/decisions/0001-old') 'old'))")))))
      (expect problems :to-satisfy (mentions "docs/decisions/0003-other.lisp:1: links to adr \"docs/decisions/0001-old\", whose status is \"置き換え済み\"; link \"docs/decisions/0002-new\" instead"))
      (expect problems :to-satisfy (mentions "docs/guide.lisp:1: links to adr \"docs/decisions/0001-old\""))
      (expect (length problems) :to-equal 2)))

  (it "lets a retired decision link to another retired decision"
    (expect (adr-problems (superseded "0001-old")
                          (adr "0002-mid" (q ":status '置き換え済み' :date '2026-12-02' :supersedes ('0001-old')
  'See ' (link (:page 'docs/decisions/0001-old') 'it') '.'") *adr-sections*)
                          (accepted "0003-new" (q ":supersedes ('0002-mid')")))
            :to-equal '()))

  (it "reports a :unique claim that two current decisions state, but not one a retired decision states"
    (expect (adr-problems (accepted "0001-a" (q ":decides ('aisle')"))
                          (accepted "0002-b" (q ":decides ('price' 'aisle')")))
            :to-satisfy (mentions "adr \"docs/decisions/0001-a\" and adr \"docs/decisions/0002-b\" both state \"aisle\" in :DECIDES"))
    (expect (adr-problems (adr "0001-a" (q ":status '置き換え済み' :date '2026-12-01' :decides ('aisle')") *adr-sections*)
                          (accepted "0002-b" (q ":decides ('aisle') :supersedes ('0001-a')")))
            :to-equal '()))

  (it "reports a value one current decision excludes and another covers"
    (expect (adr-problems (accepted "0001-a" (q ":excludes ('wheelchair')"))
                          (accepted "0002-b" (q ":covers ('wheelchair')")))
            :to-satisfy (mentions "adr \"docs/decisions/0001-a\" states \"wheelchair\" in :EXCLUDES, but adr \"docs/decisions/0002-b\" states it in :COVERS"))))

(defun fact-problems (project &rest texts)
  "Problems of the PROJECT text with one page per text in TEXTS."
  (apply #'sources-problems "project.lisp" (q project)
         (loop for text in texts for index from 0
               append (list (format nil "notes/~D.lisp" index)
                            (q (format nil "(page 'notes/~D' ~A)" index text))))))

(describe "fact checks"
  (it "reports a guarded fact's value written out, at the line of the text"
    (expect (fact-problems "(project :facts (('aisle' '400')) :guarded-facts ('aisle'))"
                           "(fact 'aisle')"
                           "'Keep it at
400mm.'")
            :to-equal '("notes/1.lisp:1: writes \"400\", the value of fact \"aisle\"; write (fact \"aisle\") so the two cannot drift apart")))

  (it-each (("'about 4000 items'") ("'in code `400` only'") ("'version 1.400'") ("'v400'"))
      "does not report ~A"
    (text)
    (expect (fact-problems "(project :facts (('aisle' '400')) :guarded-facts :all)" "(fact 'aisle')" text)
            :to-equal '()))

  (it "checks every item of a list fact and section titles with :all"
    (expect (fact-problems "(project :facts (('plans' ('Free' 'Pro'))) :guarded-facts :all)"
                           "(fact 'plans')" "(section 'Pro plan' 'Text.')")
            :to-satisfy (mentions "writes \"Pro\", the value of fact \"plans\"")))

  (it "reads string options such as a title or a description"
    (expect (fact-problems "(project :facts (('price' '$19')) :guarded-facts :all)"
                           ":title 'Pro at $19' (fact 'price')")
            :to-satisfy (mentions "notes/0.lisp:1: writes \"$19\""))
    (expect (sources-problems "project.lisp" (q "(project :facts (('price' '$19')) :guarded-facts :all)")
                              "agents/a.lisp" (q "(agent 'a' :description 'Use when it costs $19.' (fact 'price'))"))
            :to-satisfy (mentions "writes \"$19\"")))

  (it "does not read the field list of a template use, which cannot hold a fact"
    (expect (sources-problems "project.lisp" (q "(project :facts (('word' 'accepted')) :guarded-facts :all)")
                              "t.lisp" (q "(template 'note' :kind :page :directory 'n' :fields ((:state :label 'State')))")
                              "n/a.lisp" (q "(note 'a' :state 'accepted' (fact 'word'))"))
            :to-equal '()))

  (it "rejects :guarded-facts that names an undefined fact"
    (expect (fact-problems "(project :facts (('a' '1')) :guarded-facts ('b'))" "(fact 'a')")
            :to-satisfy (mentions ":guarded-facts names fact \"b\", which :facts does not define")))

  (it "accepts fact relations that hold, reading one number in each value"
    (expect (fact-problems "(project :facts (('ng' '400 mm') ('caution' '1,200 mm') ('fee' '¥980'))
  :fact-relations ((< 'ng' 'caution') (<= 'fee' 1000) (/= 'ng' 400.5)))"
                           "(fact 'ng') (fact 'caution') (fact 'fee')")
            :to-equal '()))

  (it "compares a decimal written in the relation at its precision, and reads a leading minus sign"
    (expect (fact-problems "(project :facts (('rate' '0.1') ('low' '-5 °C') ('day' '2026-12-15') ('pi' '3.14159') ('big' '1234.5678'))
  :fact-relations ((= 'rate' 0.1) (>= 'rate' 0.1) (< 'low' 0)
                   (= 'pi' 3.14159) (>= 'pi' 3.14159) (= 'big' 1234.5678)))"
                           "(fact 'rate') (fact 'low') (fact 'day') (fact 'pi') (fact 'big')")
            :to-equal '()))

  (it "reads only ASCII digits as numbers"
    (expect (prompt-generator::numbers-in "５ and 7") :to-equal '(7)))

  (it "reports a decimal relation that fails because the values are equal"
    (expect (fact-problems "(project :facts (('pi' '3.14159')) :fact-relations ((/= 'pi' 3.14159)))" "(fact 'pi')")
            :to-satisfy (mentions "fact relation (/= \"pi\" 3.14159) does not hold for \"3.14159\" and 3.14159")))

  (it-each (("(> 'ng' 'caution')" "fact relation (> \"ng\" \"caution\") does not hold for \"400 mm\" and \"1,200 mm\"")
            ("(< 'ng' 'missing')" "names fact \"missing\", which :facts does not define")
            ("(< 'range' 1)" "needs fact \"range\" to hold exactly one number")
            ("(< 'version' 5)" "needs fact \"version\" to hold exactly one number")
            ("(< 'ng')" "needs one of < <= = /= > >= and two operands")
            ("(~ 'ng' 'caution')" "needs one of"))
      "reports the relation ~A"
    (relation message)
    (expect (fact-problems (format nil "(project :facts (('ng' '400 mm') ('caution' '1,200 mm') ('range' '1 to 2') ('version' 'v1.2.3'))
  :fact-relations (~A))" relation)
                           "(fact 'ng') (fact 'caution') (fact 'range') (fact 'version')")
            :to-satisfy (mentions message))))

(describe "template mutants"
  (it "renames a section of a template use that a ref targets, unless the template requires it"
    (let ((rows (mutant-rows :sources (list (cons "templates/adr.lisp" *adr-template*)
                                            (cons "docs/decisions/0001-a.lisp"
                                                  (second (accepted "0001-a" (q "(section 'Notes' 'Text.')"))))
                                            (cons "docs/guide.lisp"
                                                  (q "(page 'docs/guide' (ref :page 'docs/decisions/0001-a' 'Notes') ' and '
  (ref :page 'docs/decisions/0001-a' '背景') '.')"))))))
      (expect (assoc "renamed-section" rows :test #'string=)
              :to-equal '("renamed-section" "ref to missing section" t 1 ())))))

(describe "copied-fact mutants"
  (it "writes each guarded fact's value into a document, and the fact check catches it"
    (let ((rows (mutant-rows :sources (list (cons "project.lisp" (q "(project :facts (('aisle' '400mm') ('plan' 'Pro')) :guarded-facts ('aisle'))"))
                                            (cons "notes/a.lisp" (q "(page 'notes/a' (fact 'aisle') ' wide on the ' (fact 'plan') ' plan.')"))))))
      (expect (find "copied-fact" rows :key #'first :test #'string=)
              :to-equal '("copied-fact" "the value of fact" t 1 ())))))

