(in-package #:prompt-generator/test)

(defun location-source (text path)
  (prompt-generator:parse-form
   (first (with-input-from-string (stream text)
            (prompt-generator::read-forms stream path)))
   path))

(defun location-error (text &optional (path "agents/a.lisp"))
  (handler-case (progn (location-source text path) nil)
    (source-error (condition) (princ-to-string condition))))
(describe "additional validation locations"
  (it "reports a missing fact reference"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%(fact \"missing\"))") "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "fact \"missing\" is not defined" message)) (validate (list document)))))
      (expect problem :to-equal "agents/a.lisp:3: fact \"missing\" is not defined in the project")))
  (it "reports an undeclared label form"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%(label \"missing\" \"value\"))") "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "uses undeclared label set" message)) (validate (list document)))))
      (expect problem :to-equal "agents/a.lisp:3: agent \"a\" uses undeclared label set \"missing\"")))
  (it "reports a rule with an undeclared action"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%(rule \"r\" :action :missing :verdict :allow \"Text.\"))") "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "names unknown action" message)) (validate (list document)))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: rule \"r\" " problem) :to-be-truthy)))
  (it "reports a constraint violation at the document"
    (let* ((project (location-source "(project :constraints ((constraint \"c\" :kinds (:agent) :verdict :require :subject (:section \"Use\") \"Why.\")))" "project.lisp"))
           (document (location-source (format nil "~%~%(agent \"a\" :description \"A.\")") "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "lacks section" message)) (validate (list document) project))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: " problem) :to-be-truthy))))
(describe "validation locations"
  (it "reports the missing ref form"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%(ref :agent \"missing\" \"S\"))") "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "ref to missing" message)) (validate (list document)))))
      (expect problem :to-equal "agents/a.lisp:3: ref to missing agent \"missing\"")))
  (it "reports the missing link form"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%(link (:agent \"missing\") \"text\"))") "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "link to missing" message)) (validate (list document)))))
      (expect problem :to-equal "agents/a.lisp:3: link to missing agent \"missing\"")))
  (it "reports the unused fact entry"
    (let* ((project (location-source (format nil "(project :facts (~%~%(\"f\" \"value\")))") "project.lisp"))
           (problem (find-if (lambda (message) (search "not used by any document" message)) (validate nil project))))
      (expect problem :to-equal "project.lisp:3: fact \"f\" is not used by any document")))
  (it "reports the text where a plain section mention begins"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%\"See \\\"Example\\\".\"~%(section \"Example\" \"Text.\"))") "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "names section" message)) (validate (list document)))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: " problem) :to-be-truthy))))

(describe "source locations"
  (it-each ((1) (2) (3) (4))
      "reports a malformed ref at line ~D" (line)
    (let ((text (format nil "(agent \"a\" :description \"A.\"~A(ref :agent \"missing\"))"
                        (make-string (1- line) :initial-element #\Newline))))
      (expect (location-error text)
              :to-satisfy (lambda (message)
                            (and message
                                 (uiop:string-prefix-p (format nil "agents/a.lisp:~D: " line)
                                                       message))))))
  (it "reports the rejected option string"
    (let ((message (location-error
                    (format nil "(agent \"a\"~% :description~% \"bad~%value\")"))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: " message) :to-be-truthy)))
  (it "reports a malformed table row"
    (let ((message (location-error
                    (format nil "(agent \"a\" :description \"A.\"~% (table :columns (\"H\")~%  (row \"x\" \"y\")))"))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: " message) :to-be-truthy)))
  (it "reports where a read failure stops"
    (let ((message (location-error
                    (format nil "(agent \"a\" :description \"A.\"~%  #.(+ 1 1))"))))
      (expect (uiop:string-prefix-p "agents/a.lisp:2: " message) :to-be-truthy)))
  (it "retains the old format without a path"
    (let ((message (location-error
                    (format nil "(agent \"a\" :description \"A.\"~% (ref :agent \"bad\"))")
                    nil)))
      (expect (uiop:string-prefix-p "malformed ref" message) :to-be-truthy)))
  (it "reports a whole-document source path problem at the document"
    (let* ((document (location-source (format nil "~%~%(agent \"a\" :description \"A.\")")
                                      "wrong.lisp"))
           (problem (find-if (lambda (message) (search "source path should" message))
                             (validate (list document)))))
      (expect (uiop:string-prefix-p "wrong.lisp:3: " problem) :to-be-truthy)))
  (it "reports a duplicate at the later document"
    (let* ((first (location-source "(agent \"a\" :description \"A.\")" "agents/a.lisp"))
           (second (location-source (format nil "~%~%(agent \"a\" :description \"A.\")")
                                    "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "also defined" message))
                             (validate (list first second)))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: " problem) :to-be-truthy)))
  (it "reports a description budget problem at the project"
    (let* ((document (location-source "(agent \"a\" :description \"A.\")" "agents/a.lisp"))
           (project (location-source (format nil "~%~%(project :description-budget 1)") "project.lisp"))
           (problem (find-if (lambda (message) (search "over :description-budget" message))
                             (validate (list document) project))))
      (expect (uiop:string-prefix-p "project.lisp:3: " problem) :to-be-truthy)))
  (it "keeps parsed equality and Markdown unchanged by blank lines"
    (let ((first (location-source "(agent \"a\" :description \"A.\" (section \"S\" \"Text.\"))" "agents/a.lisp"))
          (second (location-source (format nil "~%~%(agent \"a\" :description \"A.\"~% (section \"S\" \"Text.\"))")
                                   "agents/a.lisp")))
      (expect (equalp first second) :to-be-truthy)
      (expect (render-document first) :to-equal (render-document second))))
  (it "prints the source line on the command line"
    (with-temporary-directory (root)
      (write-file root "agents/a.lisp"
                  (format nil "(agent \"a\" :description \"A.\"~% (section \"S\"~%  (ref :agent \"bad\")))"))
      (let ((out (make-string-output-stream)) (err (make-string-output-stream)))
        (expect (run (list "generate" (namestring root) (namestring root)) :stdout out :stderr err) :to-be 1)
        (expect (uiop:string-prefix-p "agents/a.lisp:3: " (get-output-stream-string err)) :to-be-truthy)))) (it "reports the outer fact reference for a repeated sentence"
  (let* ((project (location-source "(project :unique-sentence-words 2 :facts ((\"f\" \"A shared sentence.\")))" "project.lisp"))
         (first (location-source (format nil "(agent \"a\" :description \"A.\"~%~%(fact \"f\"))") "agents/a.lisp"))
         (second (location-source (format nil "(agent \"b\" :description \"B.\"~%~%(fact \"f\")~% \" Other a shared sentence.\")") "agents/b.lisp"))
         (problem (find-if (lambda (message) (search "repeats a sentence" message))
                           (validate (list first second) project))))
    (expect problem :to-equal "agents/b.lisp:3: agent \"b\" repeats a sentence of agent \"a\": \"a shared sentence.\"; keep it in one document and refer to it from the other"))))

(describe "reviewed source locations"
  (it "locates split sentences"
    (let* ((project (location-source "(project :max-sentence-words 2)" "project.lisp"))
           (document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%\"See e.g. *one two three*. Next four five.\")") "agents/a.lisp"))
           (messages (remove-if-not (lambda (s) (search "has a sentence of" s)) (validate (list document) project))))
      (expect (length messages) :to-equal 2)
      (dolist (message messages) (expect (subseq message 0 16) :to-equal "agents/a.lisp:3:"))))
  (it "locates a preamble error"
    (let* ((document (location-source (format nil "~%~%(agent \"a\" :description \"A.\" \"# Bad\")") "agents/a.lisp"))
           (message (find-if (lambda (s) (search "would render as" s)) (validate (list document)))))
      (expect (subseq message 0 16) :to-equal "agents/a.lisp:3:")))
  (it "locates a substitution"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%(argument))") "agents/a.lisp"))
           (message (find-if (lambda (s) (search "replaced only in" s)) (validate (list document)))))
      (expect (subseq message 0 16) :to-equal "agents/a.lisp:3:")))
  (it "locates a shell substitution"
    (let* ((document (location-source (format nil "(skill \"s\" :description \"S.\" \"Run\"~%~%(shell \"ls\"))") "skills/s/SKILL.lisp"))
           (message (find-if (lambda (s) (search "follows other text" s)) (validate (list document)))))
      (expect (subseq message 0 22) :to-equal "skills/s/SKILL.lisp:3:")))
  (it "locates a missing required phrase"
    (let* ((project (location-source (format nil "(project :require (~%~%(:agent \"a\" \"missing\")))") "project.lisp"))
           (document (location-source "(agent \"a\" :description \"A.\")" "agents/a.lisp"))
           (message (find-if (lambda (s) (search "required phrase" s)) (validate (list document) project))))
      (expect (subseq message 0 15) :to-equal "project.lisp:3:")))
  (it "locates an invalid exhaustive scope"
    (let* ((project (location-source (format nil "(project :actions (:push) :dimensions ((:owner :own)) :exhaustive (~%~%(:push (:owner :other))))") "project.lisp"))
           (message (find-if (lambda (s) (search "is not a value" s)) (validate nil project))))
      (expect (subseq message 0 15) :to-equal "project.lisp:3:")))
  (it "locates an uncovered exhaustive kind"
    (let* ((project (location-source (format nil "(project :exhaustive-kinds~%~%(:agent))") "project.lisp"))
           (message (find-if (lambda (s) (search "no constraint covers" s)) (validate nil project))))
      (expect (subseq message 0 15) :to-equal "project.lisp:3:")))
  (it "locates a blank required phrase"
    (let ((message (location-error (format nil "(project :require ((:agent \"a\"~%~%\" \")))") "project.lisp")))
      (expect (subseq message 0 15) :to-equal "project.lisp:3:")))
  (it "locates a malformed exhaustive entry"
    (let ((message (location-error (format nil "(project :actions (:push) :exhaustive (~%~%(:push 42)))") "project.lisp")))
      (expect (subseq message 0 15) :to-equal "project.lisp:3:")))
  (it "retains positions in another thread"
    (let* ((document (location-source (format nil "(agent \"a\" :description \"A.\"~%~%~%~%(fact \"missing\"))") "agents/a.lisp"))
           (messages (sb-thread:join-thread (sb-thread:make-thread (lambda () (validate (list document))))))
           (message (find-if (lambda (s) (search "is not defined" s)) messages)))
      (expect (subseq message 0 16) :to-equal "agents/a.lisp:5:")))
  (it "locates a Claude reference at the document"
    (let* ((document (location-source (format nil "~%~%(agent \"a\" :description \"A.\" :claude-code ((\"skills\" (\"missing\"))))") "agents/a.lisp"))
           (message (find-if (lambda (s) (search "names missing skill" s)) (validate (list document)))))
      (expect (subseq message 0 16) :to-equal "agents/a.lisp:3:")))

  (it "locates a similar sentence in the diagnosed document"
    (let* ((project (location-source "(project :unique-sentence-words 3 :similar-sentence-percent 50)" "project.lisp"))
           (first (location-source "(agent \"a\" :description \"A.\" \"The quick brown fox jumps.\")" "agents/a.lisp"))
           (second (location-source (format nil "(agent \"b\" :description \"B.\"~%~%\"The quick brown fox walks.\")") "agents/b.lisp"))
           (message (find-if (lambda (s) (search "similar to one in" s)) (validate (list first second) project))))
      (expect (subseq message 0 16) :to-equal "agents/b.lisp:3:")))

  (it-each ((":description-budget \"x\"") (":unique-sentence-words \"x\"")
            (":max-sentence-words \"x\"") (":similar-sentence-percent \"x\"")
            (":forbid (1)") (":facts (1)") (":label-sets (1)")
            (":require (1)") (":exhaustive (1)") (":actions (:push) :exhaustive (:push 42)")
            (":require ((:agent \"a\" \"ok\") 7)"))
      "locates the project value ~A" (option)
    (let ((message (location-error (format nil "(project~%~%~%~%~% ~A)" option) "project.lisp")))
      (expect (subseq message 0 15) :to-equal "project.lisp:6:")))
  (it "locates a multiline exhaustive list with a bare value"
    (let ((message (location-error (format nil "(project :actions (:push)~%~% :exhaustive (:push~% 42))") "project.lisp")))
      (expect (subseq message 0 15) :to-equal "project.lisp:3:")))
  (it "locates documents constraints at each constraint"
    (let* ((project (location-source (format nil "(project :constraints (~%~%(constraint \"need-b\" :kinds (:agent) :verdict :require :subject (:documents \"b\") \"Need b.\")~%(constraint \"no-a\" :kinds (:agent) :verdict :forbid :subject (:documents \"a\") \"No a.\")))") "project.lisp"))
           (document (location-source "(agent \"a\" :description \"A.\")" "agents/a.lisp"))
           (messages (validate (list document) project)))
      (dolist (fragment '("no agent \"b\" exists" "agent \"a\" is not one of"))
        (let ((message (find-if (lambda (s) (search fragment s)) messages)))
          (expect (subseq message 0 15) :to-equal "project.lisp:3:")))
      (let ((message (find-if (lambda (s) (search "agent \"a\" exists" s)) messages)))
        (expect (subseq message 0 15) :to-equal "project.lisp:4:"))))
  (it "locates missing rules at the exhaustive entry"
    (let* ((project (location-source (format nil "(project :actions (:push :merge) :dimensions ((:owner :own)) :exhaustive (~%~%(:push (:owner :own))~% :merge))") "project.lisp"))
           (messages (validate nil project))
           (push-message (find-if (lambda (s) (search ":PUSH has no rule" s)) messages))
           (merge-message (find-if (lambda (s) (search ":MERGE has no rule" s)) messages)))
      (expect (subseq push-message 0 15) :to-equal "project.lisp:3:")
      (expect (subseq merge-message 0 15) :to-equal "project.lisp:1:")))
  (it "renders provenance identically for representative documents"
    (let* ((project (location-source "(project :facts ((\"f\" \"Fact text.\")))" "project.lisp"))
           (documents
             (list
              (location-source "(reference \"s/notes\" :title \"Notes\" \"Intro.\" (ol :start 9 (item \"Parent\" (ul \"Child\") (code-block :language \"sh\" \"echo ok\")) \"Next\") (table :columns (\"Name\" \"Value\") (row \"A\" \"B\")))" "skills/s/references/notes.lisp")
              (location-source "(agent \"a\" :description \"A.\" \"See \" (link \"https://example.com\" \"guide\") \". \" (fact \"f\") (section \"Rules\" (rule \"r\" :action :push :verdict :allow \"Push carefully.\")))" "agents/a.lisp"))))
      (prompt-generator::with-project-values (project)
        (dolist (document documents)
          (expect (prompt-generator::document-provenance document)
                  :to-equal (render-document document :frontmatter nil)))))))
