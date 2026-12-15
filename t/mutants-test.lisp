(in-package #:prompt-generator/test)

(defparameter *mutant-sources*
  '(("agents/alpha.lisp" . "(agent \"alpha\" :description \"Alpha.\"
  (section \"Steps\" \"Read the input files before you change any of them. \"
    (rule \"alpha-push\" :action :push :verdict :ask \"Ask before you push.\")
    \" Mark claims \" (label \"verdicts\" \"refuted\") \".\")
  (section \"Output\" \"Return \" (labels \"verdicts\") \" for each claim.\"))")
    ("agents/beta.lisp" . "(agent \"beta\" :description \"Beta.\"
  (section \"Work\" \"Check every file that the change touches. Follow the alpha agent's \"
    (ref :agent \"alpha\" \"Steps\") \" section. Mark findings \" (label \"findings\" \"refuted\") \". Grade them \"
    (labels \"findings\") \". \"
    (rule \"beta-delete\" :action :delete :verdict :forbid \"Never delete files.\")))")
    ("project.lisp" . "(project :actions (:push :delete) :unique-sentence-words 7 :shared-phrase-words 8 :max-sentence-words 20
  :forbid ((\"smallest diff\" :reason \"Name the bound.\"))
  :label-sets ((\"verdicts\" (\"refuted\" \"survived\"))
               (\"findings\" (\"proven\" \"refuted\") :avoid ((\"disproved\" \"Say refuted.\")))))"))
  "Sources in which every targeted mutant class has mutants.")

(defun source-entries (sources)
  (loop for (label . text) in sources
        collect (cons label (with-input-from-string (stream text)
                              (first (prompt-generator::read-forms stream label))))))

(defun mutant-rows (&key (sources *mutant-sources*) (limit 50) (validator #'validate))
  (multiple-value-bind (baseline rows)
      (prompt-generator::run-mutants (source-entries sources) :limit limit :validator validator)
    (expect baseline :to-equal '())
    rows))

(defun without-messages (fragment)
  "A validator that reports every problem whose message contains FRAGMENT as one another check found."
  (lambda (documents project)
    (substitute-if "an unrelated problem" (lambda (message) (search fragment message))
                   (validate documents project))))

(defun run-mutants-on (sources &rest arguments)
  "Write SOURCES to a directory and run the mutants command on it with ARGUMENTS."
  (with-temporary-directory (root)
    (loop for (path . text) in sources do (write-file root path text))
    (apply #'run-captured "mutants" (namestring root) arguments)))

(defvar *mutants-reached* (make-hash-table :test #'equal))

(defun generated-mutant-sources (agents forbid)
  "Sources of AGENTS, each (ref capitalized rule verdict), where agent I may refer to the next agent's
section and may hold a rule on its own action."
  (let ((count (length agents)) (actions '(:push :delete :merge)))
    (append
     (loop for (ref capitalized rule verdict) in agents
           for index from 0
           for next = (mod (1+ index) count)
           collect (cons (format nil "agents/a~D.lisp" index)
                         (format nil "(agent \"a~D\" :description \"A.\" (section \"Part~D\" \"Read the files of agent number ~D before you edit them. \"~@[ ~A~]~@[ ~A~]))"
                                 index index index
                                 (and ref (format nil "\"~:[See the a~D~;Note. A~D~] agent's \" (ref :agent \"a~D\" \"Part~D\") \" section. \""
                                                  capitalized next next next))
                                 (and rule (format nil "(rule \"r~D\" :action ~S :verdict ~S \"Act.\")"
                                                   index (nth index actions) verdict)))))
     (list (cons "project.lisp"
                 (format nil "(project~@[ :actions ~S~] :unique-sentence-words 7 :max-sentence-words 30~:[~; :forbid ((\"smallest diff\" :reason \"Name it.\"))~])"
                         (loop for (nil nil rule) in agents
                               for action in actions
                               when rule collect action)
                         forbid))))))

(describe "mutants"
  (it "builds mutants of each enabled targeted class and the checks catch all of them"
    (let ((rows (mutant-rows)))
      (expect (mapcar #'first (remove-if-not #'second rows))
              :to-equal '("renamed-section" "plain-mention" "wrong-ref-name" "plain-reference-path"
                          "contradicting-rule" "repeated-sentence" "repeated-chars-sentence"
                          "plain-source-link" "shared-phrase" "forbidden-phrase"
                          "avoided-alias" "unmarked-shared-label" "long-sentence" "copied-fact"))
      (loop for (name targeted enabled count survivors) in rows
            when (and targeted enabled)
              do (expect (list name enabled (plusp count) survivors) :to-equal (list name t t '())))))
  (it "catches reference path mutants and lets them survive when their check is missing"
    (let* ((sources (list '("agents/a.lisp" . "(agent \"a\" :description \"A.\" (link (:reference \"ui/rendering\") \"Rendering\"))")
                          '("skills/ui/SKILL.lisp" . "(skill \"ui\" :description \"UI.\" \"Text.\")")
                          '("skills/ui/references/rendering.lisp" . "(reference \"ui/rendering\" \"Text.\")")))
           (caught (assoc "plain-reference-path" (mutant-rows :sources sources) :test #'string=))
           (missed (assoc "plain-reference-path" (mutant-rows :sources sources :validator (without-messages "names references/")) :test #'string=)))
      (expect (list (third caught) (fourth caught) (fifth caught)) :to-equal '(t 1 nil))
      (expect (length (fifth missed)) :to-equal 1)))

  (it-each (("renamed-section" "ref to missing section")
            ("plain-mention" "in plain text; write (ref")
            ("wrong-ref-name" "; the ref names ")
            ("contradicting-rule" "disagree on")
            ("repeated-sentence" "repeats a sentence")
            ("shared-phrase" " shares ")
            ("forbidden-phrase" "contains the forbidden phrase")
            ("avoided-alias" "which label set")
            ("unmarked-shared-label" "in plain text, a label of the sets")
            ("long-sentence" "over :max-sentence-words"))
      "lets every ~A mutant survive when the check it targets is missing"
      (class fragment)
    (let ((row (assoc class (mutant-rows :validator (without-messages fragment)) :test #'string=)))
      (expect (plusp (fourth row)) :to-be-truthy)
      (expect (length (fifth row)) :to-be (fourth row))))

  (it "exits 1 and names the survivors when a check misses its class"
    (multiple-value-bind (status stdout)
        (with-temporary-directory (root)
          (loop for (path . text) in *mutant-sources* do (write-file root path text))
          (let ((stdout (make-string-output-stream)))
            (values (run (list "mutants" (namestring root))
                         :stdout stdout :stderr (make-broadcast-stream)
                         :validator (without-messages "contains the forbidden phrase"))
                    (get-output-stream-string stdout))))
      (expect status :to-be 1)
      (expect (search (format nil "survived forbidden-phrase in agents/alpha.lisp: wrote \"smallest diff\"~%")
                      stdout)
              :to-be-truthy)))

  (it "prints a row per class, with - for a class whose checks are off, and exits 0"
    (multiple-value-bind (status stdout)
        (run-mutants-on (list (first *mutant-sources*) (second *mutant-sources*)
                              '("project.lisp" . "(project :actions (:push :delete)
  :label-sets ((\"verdicts\" (\"refuted\" \"survived\")) (\"findings\" (\"proven\" \"refuted\"))))")))
      (expect status :to-be 0)
      (expect stdout :to-equal (format nil "class mutants caught survived~@
renamed-section 1 1 0~@
plain-mention 1 1 0~@
wrong-ref-name 1 1 0~@
plain-reference-path - - -~@
contradicting-rule 2 2 0~@
repeated-sentence - - -~@
repeated-chars-sentence - - -~@
plain-source-link - - -~@
shared-phrase - - -~@
forbidden-phrase - - -~@
avoided-alias - - -~@
unmarked-shared-label 2 2 0~@
long-sentence - - -~@
copied-fact - - -~@
negated-sentence 0 0 0~@
dropped-condition 0 0 0~@
rule-text-changed 2 0 2~%"))))

  (it "exits 1 when an enabled targeted class has no mutants"
    (multiple-value-bind (status stdout)
        (run-mutants-on (list '("agents/alpha.lisp" . "(agent \"alpha\" :description \"Alpha.\" \"Quote x.\")")
                              '("project.lisp" . "(project :forbid ((\"x\" :reason \"R.\" :except ((:agent \"alpha\" \"It quotes x.\")))))")))
      (expect status :to-be 1)
      (expect (search "forbidden-phrase has no mutants" stdout) :to-be-truthy)))

  (it "exits 1 with the problems of sources that fail validation before any mutant"
    (multiple-value-bind (status stdout stderr)
        (run-mutants-on (list '("agents/alpha.lisp" . "(agent \"alpha\" :description \"Alpha.\" (ref :agent \"gone\" \"S\"))")))
      (expect status :to-be 1)
      (expect stdout :to-equal "")
      (expect (search "ref to missing agent \"gone\"" stderr) :to-be-truthy)))

  (it "counts a mutant whose sources no longer parse as caught"
    (expect (prompt-generator::mutant-messages
             (source-entries '(("agents/alpha.lisp" . "(agent \"alpha\")")))
             #'validate)
            :to-satisfy (mentions "missing the required option :DESCRIPTION")))

  (it-each (("(agent \"a\" :description \"d\" (section \"S\" \"Text.\") (section \"T\" \"More.\"))"
             "(agent \"a\" :description \"d\" (section \"S\" \"Text.\" \"

\" \"New.\") (section \"T\" \"More.\"))")
            ("(agent \"a\" :description \"d\" (section \"S\" (ul (item \"x\")) (section \"U\" \"Sub.\")))"
             "(agent \"a\" :description \"d\" (section \"S\" (ul (item \"x\")) \"New.\" (section \"U\" \"Sub.\")))")
            ("(agent \"a\" :description \"d\" \"Preamble.\")"
             "(agent \"a\" :description \"d\" \"Preamble.\" \"

\" \"New.\")"))
      "inserts a paragraph into ~A"
      (before after)
    (flet ((form (text) (with-input-from-string (stream text)
                          (first (prompt-generator::read-forms stream nil)))))
      (expect (prompt-generator::insert-paragraph (form before) (list "New."))
              :to-equal (form after))))

  (it-property "changes the sources in every mutant, and validate catches every targeted one"
      ((agents (gen-list (gen-tuple (gen-member '(nil t)) (gen-member '(nil t)) (gen-member '(nil t))
                                    (gen-member '(:allow :ask :forbid)))
                         :min-length 2 :max-length 3))
       (forbid (gen-member '(nil t))))
    (let* ((sources (generated-mutant-sources agents forbid))
           (entries (source-entries sources)))
      (expect (prompt-generator::mutant-messages entries #'validate) :to-equal '())
      (multiple-value-bind (documents project) (prompt-generator::parse-sources entries)
        (prompt-generator::with-project-values (project)
          (dolist (class (prompt-generator::mutant-classes))
            (when (funcall (prompt-generator::mutant-class-enabled class) documents project)
              (dolist (mutant (funcall (prompt-generator::mutant-class-build class) entries documents project 50))
                (incf (gethash (first mutant) *mutants-reached* 0))
                (when (and (string= (first mutant) "wrong-ref-name") (search "Note. A" (cdr (assoc (second mutant) sources :test #'string=))))
                  (incf (gethash "capitalized name" *mutants-reached* 0)))
                (expect (equal (fourth mutant) entries) :to-be nil))))))
      (loop for (name targeted nil nil survivors) in (mutant-rows :sources sources)
            when targeted do (expect (list name survivors) :to-equal (list name '())))))

  (it-each (("renamed-section") ("plain-mention") ("wrong-ref-name") ("contradicting-rule")
            ("repeated-sentence") ("forbidden-phrase") ("long-sentence") ("capitalized name"))
      "reaches ~A in the generated sources"
      (key)
    (expect (plusp (gethash key *mutants-reached* 0)) :to-be-truthy))

  (it "limits each class to --limit mutants"
    (loop for (nil nil enabled count) in (mutant-rows :limit 1)
          when enabled do (expect (<= count 1) :to-be-truthy)))

  (it-each ((("--limit"))
            (("--limit" "0"))
            (("--limit" "x"))
            (("src" "other")))
      "exits 2 for the arguments ~S"
      (arguments)
    (expect (apply #'run-captured "mutants" arguments) :to-be 2))
  (it "preserves rows and output across worker counts"
    (let* ((entries (source-entries *mutant-sources*))
           (rows (multiple-value-list (prompt-generator::run-mutants entries :jobs 1)))
           (expected (multiple-value-list (run-mutants-on *mutant-sources* "--jobs" "1"))))
      (dolist (jobs '(2 4 20))
        (expect (multiple-value-list (prompt-generator::run-mutants entries :jobs jobs))
                :to-equal rows)
        (expect (multiple-value-list (run-mutants-on *mutant-sources* "--jobs" (write-to-string jobs)))
                :to-equal expected))))
  (it "propagates a worker error"
    (let ((parent sb-thread:*current-thread*))
      (expect (handler-case
                  (progn (prompt-generator::run-mutants
                          (source-entries *mutant-sources*) :jobs 4
                          :validator (lambda (documents project)
                                       (if (eq parent sb-thread:*current-thread*)
                                           (validate documents project)
                                           (error "worker failure"))))
                         nil)
                (error (condition) (search "worker failure" (princ-to-string condition))))
              :to-be-truthy)))
  (it-each ((("--jobs")) (("--jobs" "0")) (("--jobs" "-1")) (("--jobs" "x")))
      "rejects invalid jobs ~S" (args)
    (expect (nth-value 0 (apply #'run-mutants-on *mutant-sources* args)) :to-be 2))
  (it "validates the same mutant inputs with each worker count"
    (let ((entries (source-entries *mutant-sources*)) (expected '()))
      (multiple-value-bind (documents project) (prompt-generator::parse-sources entries)
        (push (list documents project) expected)
        (prompt-generator::with-project-values (project)
          (dolist (class (prompt-generator::mutant-classes))
            (when (funcall (prompt-generator::mutant-class-enabled class) documents project)
              (dolist (mutant (funcall (prompt-generator::mutant-class-build class)
                                       entries documents project 50))
                (handler-case
                    (multiple-value-bind (mutant-documents mutant-project)
                        (prompt-generator::parse-sources (fourth mutant))
                      (push (list mutant-documents mutant-project) expected))
                  (prompt-generator:source-error () nil)))))))
      (dolist (jobs '(1 2 4 20))
        (let ((actual '()) (lock (sb-thread:make-mutex)))
          (prompt-generator::run-mutants
           entries :jobs jobs
           :validator (lambda (documents project)
                        (sb-thread:with-mutex (lock) (push (list documents project) actual))
                        (validate documents project)))
          (expect (length actual) :to-be (length expected))
          (dolist (item expected)
            (expect (count item actual :test #'equalp)
                    :to-be (count item expected :test #'equalp))))))))
