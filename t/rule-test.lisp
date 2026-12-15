(in-package #:prompt-generator/test)

(defparameter *vocabulary*
  "(project :actions (:push) :dimensions ((:owner :own :other) (:branch :default :topic)))")

(defun rule-problems (&rest rules)
  "Validation messages for an instructions document holding RULES, under *VOCABULARY*."
  (validate (list (source (format nil "(instructions \"C\" ~{~A~^ \" \" ~})" rules)))
            (source *vocabulary*)))

(defun push-rule (id verdict &optional (conditions "()") (overrides "()"))
  (format nil "(rule ~S :action :push :when ~A :verdict ~S :overrides ~A \"Text.\")"
          id conditions verdict overrides))

(describe "rule"
  (it "renders its text in place"
    (expect (render "(instructions \"C\" \"Then \" (rule \"r\" :action :push :verdict :allow \"push freely\") \".\")")
            :to-equal (format nil "Then push freely.~%")))

  (it "checks the refs and facts inside its text"
    (expect (rule-problems "(rule \"r\" :action :push :verdict :allow (ref :skill \"gone\" \"T\") (fact \"f\"))")
            :to-satisfy (lambda (messages)
                          (and (funcall (mentions "ref to missing skill \"gone\"") messages)
                               (funcall (mentions "fact \"f\" is not defined") messages)))))

  (it-each (("(rule \"r\" :verdict :allow \"t\")" "needs :action")
            ("(rule \"r\" :action :push \"t\")" "needs :verdict")
            ("(rule \"r\" :action :push :verdict :maybe \"t\")" "needs :verdict")
            ("(rule \"r\" :action :push :verdict :allow)" "has no text")
            ("(rule \"r s\" :action :push :verdict :allow \"t\")" "needs an id")
            ("(rule \"r\" :action :push :verdict :allow :when (:owner :own) \"t\")" ":when needs")
            ("(rule \"r\" :action :push :verdict :allow :when ((:owner :own) (:owner :other)) \"t\")" ":when needs")
            ("(rule \"r\" :action :push :verdict :allow :when ((:owner)) \"t\")" ":when needs")
            ("(rule \"r\" :action :push :verdict :allow :overrides \"q\" \"t\")" ":overrides needs")
            ("(rule \"r\" :action :push :verdict :allow :overrides (\"q\" \"q\") \"t\")" ":overrides needs")
            ("(rule \"r\" :action :push :verdict :allow (rule \"q\" :action :push :verdict :ask \"t\"))" "inside a rule")
            ("(rule \"r\" :action :push :verdict :allow :size 1 \"t\")" "unknown option :SIZE"))
      "rejects the malformed rule ~A"
      (rule fragment)
    (let ((condition (source-condition (format nil "(instructions \"C\" ~A)" rule))))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil)))

  (it-each (("(project :actions push)" ":actions needs")
            ("(project :actions (:push :push))" ":actions needs")
            ("(project :dimensions (:owner :own))" ":dimensions needs")
            ("(project :dimensions ((:owner :own) (:owner :other)))" ":dimensions needs"))
      "rejects the vocabulary ~A"
      (text fragment)
    (let ((condition (source-condition text)))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil)))

  (it-each (("(rule \"r\" :action :merge :verdict :allow \"t\")" "unknown action :MERGE")
            ("(rule \"r\" :action :push :when ((:repo :own)) :verdict :allow \"t\")" "unknown dimension :REPO")
            ("(rule \"r\" :action :push :when ((:owner :mine)) :verdict :allow \"t\")" ":MINE, which is not a value of :OWNER"))
      "rejects vocabulary the project does not declare in ~A"
      (rule fragment)
    (expect (rule-problems rule) :to-satisfy (mentions fragment)))

  (it "rejects an action no rule uses"
    (expect (validate (list (source "(instructions \"C\" \"Body.\")")) (source *vocabulary*))
            :to-satisfy (mentions "action :PUSH is not used by any rule")))

  (it "rejects two rules with the same id"
    (expect (rule-problems (push-rule "r" :allow) (push-rule "r" :allow))
            :to-satisfy (mentions "rule \"r\" is defined twice")))

  (it-each (("(\"gone\")" "overrides missing rule \"gone\"")
            ("(\"b\")" "overrides rule \"b\", but the two never apply together"))
      "rejects :overrides ~A"
      (overrides fragment)
    (expect (rule-problems (push-rule "a" :ask "((:owner :own))" overrides)
                           (push-rule "b" :allow "((:owner :other))"))
            :to-satisfy (mentions fragment)))

  (it "rejects :overrides on a rule for another action"
    (expect (validate (list (source (format nil "(instructions \"C\" ~A ~A)"
                                            (push-rule "a" :ask "()" "(\"b\")")
                                            "(rule \"b\" :action :merge :verdict :allow \"t\")")))
                      (source "(project :actions (:push :merge))"))
            :to-satisfy (mentions "overrides rule \"b\", which is about :MERGE")))

  (it "rejects a cycle of overrides"
    (expect (rule-problems (push-rule "a" :ask "()" "(\"b\")")
                           (push-rule "b" :allow "()" "(\"c\")")
                           (push-rule "c" :ask "()" "(\"a\")"))
            :to-satisfy (mentions "overrides form a cycle: \"a\", \"b\", \"c\"")))

  (it "rejects two rules that give different verdicts in one situation"
    (expect (rule-problems (push-rule "own-push" :allow "((:owner :own))")
                           (push-rule "default-push" :ask "((:branch :default))"))
            :to-equal
            '("rules \"own-push\" (allow) and \"default-push\" (ask) disagree on :PUSH when owner=own, branch=default; give the one that should win :overrides")))

  (it-each (("disjoint conditions" "((:owner :own))" "((:owner :other))" "()")
            ("an override" "()" "((:branch :default))" "(\"general\")"))
      "accepts overlapping rules with ~A"
      (label general specific overrides)
    (declare (ignore label))
    (expect (rule-problems (push-rule "general" :allow general)
                           (push-rule "specific" :ask specific overrides))
            :to-equal '()))

  (it "rejects a rule that repeats the verdict of a broader rule"
    (expect (rule-problems (push-rule "general" :allow)
                           (push-rule "specific" :allow "((:branch :topic))"))
            :to-equal
            '("rule \"specific\" repeats rule \"general\", which already gives allow wherever \"specific\" does; remove it or refer to that rule")))

  (it "reports only the later of two rules with the same verdict and conditions"
    (expect (rule-problems (push-rule "first" :ask "((:owner :other))")
                           (push-rule "second" :ask "((:owner :other))"))
            :to-satisfy (lambda (messages)
                          (and (= (length messages) 1)
                               (funcall (mentions "rule \"second\" repeats rule \"first\"") messages)))))

  (it "accepts a narrower rule with the same verdict where an override makes it the only winner"
    ;; In owner=own, branch=default, "ask" overrides "general"; "own-default" overrides "ask".
    (expect (rule-problems (push-rule "general" :allow)
                           (push-rule "ask" :ask "((:branch :default))" "(\"general\")")
                           (push-rule "own-default" :allow "((:owner :own) (:branch :default))" "(\"ask\")"))
            :to-equal '()))

  (it "names the overrides that must move when the repeating rule carries some"
    (expect (rule-problems (push-rule "q2" :allow "((:branch :topic))")
                           (push-rule "t" :ask)
                           (push-rule "r" :allow "((:branch :topic))" "(\"t\")"))
            :to-equal
            '("rule \"r\" repeats rule \"q2\", which already gives allow wherever \"r\" does; remove it or refer to that rule, moving its :overrides to the rule that stays")))

  (it "reports each rule that one broader rule covers, and not the broader rule"
    (expect (rule-problems (push-rule "all" :allow)
                           (push-rule "o" :allow "((:owner :own))")
                           (push-rule "p" :allow "((:owner :other))"))
            :to-equal
            '("rule \"o\" repeats rule \"all\", which already gives allow wherever \"o\" does; remove it or refer to that rule"
              "rule \"p\" repeats rule \"all\", which already gives allow wherever \"p\" does; remove it or refer to that rule")))

  (it "leaves a rule with an undeclared value to the vocabulary check"
    (expect (rule-problems (push-rule "a" :allow "((:owner :bogus))"))
            :to-equal '("rule \"a\" names :BOGUS, which is not a value of :OWNER")))

  (it "rejects a rule overridden wherever it applies"
    (expect (rule-problems (push-rule "narrow" :ask "((:owner :own))")
                           (push-rule "wide" :allow "()" "(\"narrow\")"))
            :to-equal
            '("rule \"narrow\" is overridden wherever it applies, so it decides nothing")))

  (it "reports a conflict that an override reaches only through a rule that does not apply"
    ;; c overrides b and b overrides a, but where b does not apply, c meets a directly.
    (expect (rule-problems (push-rule "a" :allow)
                           (push-rule "b" :ask "((:owner :own))" "(\"a\")")
                           (push-rule "c" :forbid "((:branch :default))" "(\"b\")"))
            :to-satisfy (mentions "\"a\" (allow) and \"c\" (forbid) disagree on :PUSH when owner=other, branch=default")))

  (it-property "reports exactly the overlapping pairs with different verdicts"
      ((rules (gen-list (gen-tuple (gen-member '("()" "((:owner :own))" "((:owner :other))"
                                                 "((:branch :default))" "((:owner :own) (:branch :topic))"
                                                 "((:owner :own :other) (:branch :topic))"))
                                   (gen-member '(:allow :ask :forbid)))
                        :min-length 1 :max-length 5)))
    ;; The reference model intersects each pair's allowed values per dimension instead of
    ;; enumerating situations.
    (let* ((allowed (lambda (conditions dimension values)
                      (let ((entry (assoc dimension (read-from-string conditions))))
                        (if entry (rest entry) values))))
           (overlap (lambda (a b)
                      (every (lambda (dimension)
                               (let ((values (rest (assoc dimension '((:owner :own :other)
                                                                      (:branch :default :topic))))))
                                 (intersection (funcall allowed a dimension values)
                                               (funcall allowed b dimension values))))
                             '(:owner :branch))))
           (expected (loop for ((a-when a-verdict) . rest) on rules
                           for i from 0
                           append (loop for (b-when b-verdict) in rest
                                        for j from (1+ i)
                                        when (and (not (eq a-verdict b-verdict))
                                                  (funcall overlap a-when b-when))
                                          collect (format nil "rules \"r~D\" (~(~A~)) and \"r~D\" (~(~A~))"
                                                          i a-verdict j b-verdict))))
           (all (apply #'rule-problems
                          (loop for (conditions verdict) in rules
                                for index from 0
                                collect (push-rule (format nil "r~D" index) verdict conditions))))
           (actual (remove-if-not (lambda (message) (search " disagree on " message)) all)))
      (expect (every (lambda (message)
                       (or (search " disagree on " message) (search " repeats rule " message)
                           (search " is overridden wherever it applies" message)))
                     all)
              :to-be t)
      (expect (length actual) :to-be (length expected))
      (expect (every (lambda (pair) (funcall (mentions pair) actual)) expected) :to-be t))))

(describe ":exhaustive"
  (it "reports each situation where an exhaustive action has no verdict"
    (expect (validate (list (source (format nil "(instructions \"C\" ~A)"
                                            (push-rule "own" :allow "((:owner :own))"))))
                      (source "(project :actions (:push) :exhaustive (:push)
                                 :dimensions ((:owner :own :other) (:branch :default :topic)))"))
            :to-equal '(":PUSH has no rule when owner=other")))

  (it "accepts an exhaustive action that every situation reaches"
    (expect (validate (list (source (format nil "(instructions \"C\" ~A \" \" ~A)"
                                            (push-rule "own" :allow "((:owner :own))")
                                            (push-rule "other" :ask "((:owner :other))"))))
                      (source "(project :actions (:push) :exhaustive (:push)
                                 :dimensions ((:owner :own :other) (:branch :default :topic)))"))
            :to-equal '()))

  (it "rejects an exhaustive action that is not declared"
    (let ((condition (source-condition "(project :actions (:push) :exhaustive (:merge))")))
      (expect condition :not :to-be nil)
      (expect (search ":exhaustive names" (source-error-message condition)) :not :to-be nil))))

(defparameter *phrase-documents*
  '("(skill \"s\" :description \"d\" \"Check the  invariants
with TLC.\")"
    "(agent \"a\" :description \"d\" \"Body.\")"))

(defun phrase-problems (project)
  (validate (mapcar #'source *phrase-documents*) (source project)))

(describe "phrases"
  (it "accepts a required phrase ignoring case and the width of whitespace"
    (expect (phrase-problems "(project :require ((:skill \"s\" \"check the invariants with tlc\")))")
            :to-equal '()))

  (it-each (("(project :require ((:skill \"s\" \"with TLA+\")))"
             "skill \"s\" does not contain the required phrase \"with TLA+\"")
            ("(project :require ((:skill \"gone\" \"x\")))" "requires a phrase in missing skill \"gone\"")
            ("(project :forbid (\"BODY\"))" "agent \"a\" contains the forbidden phrase \"BODY\""))
      "reports ~A"
      (project fragment)
    (expect (phrase-problems project) :to-satisfy (mentions fragment)))

  (it-each (("(project :require ((:skill \"s\")))" ":require needs")
            ("(project :require ((:pamphlet \"s\" \"x\")))" ":require needs")
            ("(project :forbid \"x\")" ":forbid needs")
            ("(project :forbid (\"\"))" ":forbid needs")
            ("(project :forbid (\"  \"))" ":forbid needs")
            ("(project :require ((:skill \"s\" \" \")))" ":require needs"))
      "rejects the malformed ~A"
      (project fragment)
    (let ((condition (source-condition project)))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil))))

;;; The phrase "as needed" occurs at word boundaries in "do it as needed." and inside a word in
;;; "she has needed it."
(defparameter *forbid-pieces* '("Do it as needed." "She has needed it." "Do it."))

(defvar *forbid-reached* (make-hash-table :test #'equal))

(describe ":forbid entries with reasons and exceptions"
  (it "repeats the reason and skips an excepted document"
    (expect (validate (mapcar #'source '("(skill \"s\" :description \"d\" \"Retry as needed.\")"
                                         "(agent \"a\" :description \"d\" \"Retry as needed.\")"))
                      (source "(project :forbid ((\"as needed\" :reason \"State the condition.\"
                                                  :except ((:agent \"a\" \"Left to the agent.\")))))"))
            :to-equal '("skill \"s\" contains the forbidden phrase \"as needed\": State the condition.")))

  (it-each (("(:skill \"gone\" \"r\")" "the forbidden phrase \"as needed\" excepts missing skill \"gone\"")
            ("(:agent \"a\" \"r\")" "excepts agent \"a\", which no longer contains it; remove the exception"))
      "reports the stale exception ~A"
      (exception fragment)
    (expect (validate (list (source "(agent \"a\" :description \"d\" \"Body.\")"))
                      (source (format nil "(project :forbid ((\"as needed\" :reason \"r\" :except (~A))))"
                                      exception)))
            :to-satisfy (mentions fragment)))

  (it-each (("only" "Use it commonly." nil)
            ("only" "Use it only once." t)
            ("—" "One—two." t)
            ("e.g." "Use tools, e.g. jq." t))
      "matches ~S in ~S only at word boundaries: ~S"
      (phrase text reported)
    (expect (validate (list (source (format nil "(agent \"a\" :description \"d\" ~S)" text)))
                      (source (format nil "(project :forbid (~S))" phrase)))
            :to-equal (if reported
                          (list (format nil "agent \"a\" contains the forbidden phrase ~S" phrase))
                          '())))

  (it-each (("(project :forbid ((\"x\")))" "needs :reason")
            ("(project :forbid ((\"x\" :reason \" \")))" "needs :reason")
            ("(project :forbid ((\" \" :reason \"r\")))" "needs a phrase")
            ("(project :forbid ((\"x\" :reason \"r\" :except ((:skill \"s\")))))" ":except needs")
            ("(project :forbid ((\"x\" :reason \"r\" :except ((:pamphlet \"s\" \"r\")))))" ":except needs")
            ("(project :forbid ((\"x\" :reason \"r\" :except ((:skill \"s\" \"\")))))" ":except needs")
            ("(project :forbid ((\"x\" :reason \"r\" :except ((:skill \"s\" \"a\") (:skill \"s\" \"b\")))))" "excepts a document twice")
            ("(project :forbid ((\"x\" :reason \"r\" :other 1)))" "unknown option"))
      "rejects the malformed ~A"
      (project fragment)
    (let ((condition (source-condition project)))
      (expect condition :not :to-be nil)
      (expect (search fragment (source-error-message condition)) :not :to-be nil)))

  (it-property "reports exactly the unexcepted documents with a boundary match, and stale exceptions"
      ((bodies (gen-list (gen-list (gen-integer :min 0 :max 2) :min-length 1 :max-length 3)
                         :min-length 1 :max-length 4))
       (excepted (gen-list (gen-integer :min 0 :max 4) :max-length 3)))
    (let* ((excepted (remove-duplicates excepted))
           (count (length bodies))
           (hits (loop for body in bodies collect (and (member 0 body) t)))
           (expected (+ (loop for hit in hits for index from 0
                              count (and hit (not (member index excepted))))
                        (loop for index in excepted
                              count (or (>= index count) (not (nth index hits)))))))
      (loop for body in bodies for index from 0
            for hit = (nth index hits)
            do (incf (gethash (cond ((and hit (member index excepted)) "excepted")
                                    (hit "boundary hit")
                                    ((member 1 body) "embedded hit")
                                    (t "no hit"))
                              *forbid-reached* 0)))
      (when (some (lambda (index) (or (>= index count) (not (nth index hits)))) excepted)
        (incf (gethash "stale exception" *forbid-reached* 0)))
      (expect (length (validate (loop for body in bodies for index from 0
                                      collect (source (format nil "(skill \"s~D\" :description \"d\" ~S)"
                                                              index
                                                              (format nil "~{~A~^ ~}"
                                                                      (mapcar (lambda (piece) (nth piece *forbid-pieces*))
                                                                              body)))))
                                (source (format nil "(project :forbid ((\"as needed\" :reason \"r\" :except (~{(:skill \"s~D\" \"r\")~}))))"
                                                excepted))))
              :to-be expected)))

  (it-each (("boundary hit") ("embedded hit") ("excepted") ("stale exception"))
      "reached the input class ~A"
      (class)
    (expect (plusp (gethash class *forbid-reached* 0)) :to-be-truthy)))

(describe ":exhaustive with a scope"
  (it "requires a rule only in the situations the scope admits"
    (let ((documents (list (source (format nil "(instructions \"C\" ~A)"
                                           (push-rule "other-default" :ask
                                                      "((:owner :other) (:branch :default))"))))))
      (expect (validate documents
                        (source "(project :actions (:push) :exhaustive ((:push (:owner :other)))
                                   :dimensions ((:owner :own :other) (:branch :default :topic)))"))
              :to-equal '(":PUSH has no rule when owner=other, branch=topic"))
      (expect (validate documents
                        (source "(project :actions (:push) :exhaustive ((:push (:owner :other) (:branch :default)))
                                   :dimensions ((:owner :own :other) (:branch :default :topic)))"))
              :to-equal '()))))

(describe ":exhaustive vocabulary"
  (it-each (("((:push (:owner :othr)))" ":exhaustive scope for :PUSH names :OTHR, which is not a value of :OWNER")
            ("((:push (:repo :x)))" ":exhaustive scope for :PUSH names unknown dimension :REPO"))
      "rejects the scope ~A"
      (scope fragment)
    (expect (validate (list (source (format nil "(instructions \"C\" ~A)"
                                            (push-rule "own" :allow "((:owner :own))"))))
                      (source (format nil "(project :actions (:push) :exhaustive ~A
                                            :dimensions ((:owner :own :other)))" scope)))
            :to-satisfy (mentions fragment)))

  (it "reports an exhaustive action with no rule and no dimensions without naming a situation"
    (expect (validate (list (source (format nil "(instructions \"C\" ~A)"
                                            (push-rule "own" :allow))))
                      (source "(project :actions (:push :release) :exhaustive (:release))"))
            :to-equal '("action :RELEASE is not used by any rule" ":RELEASE has no rule"))))
