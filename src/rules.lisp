(in-package #:prompt-generator)

;;; A situation is an alist of (dimension . value), one value for each dimension the rules of an
;;; action mention. Two rules disagree in a situation they both admit when their verdicts differ
;;; and neither is overridden there by a rule that also applies.

(defun rule-entries (documents)
  "Every rule in DOCUMENTS as (rule . document), in document order."
  (loop for document in documents
        append (loop for part in (document-parts document)
                     when (rule-p part) collect (cons part document))))

(defun entry-id (entry)
  (rule-id (car entry)))

(defun entry-label (entry)
  (format nil "~S~@[ in ~A~]" (entry-id entry) (document-source-path (cdr entry))))

(defun rule-message (entry control &rest arguments)
  (format nil "~@[~A: ~]rule ~S ~?" (source-location (document-source-path (cdr entry)) (car entry)) (entry-id entry) control arguments))

(defun condition-errors (conditions project)
  "Messages for the dimensions and values in CONDITIONS that PROJECT does not declare."
  (loop for (dimension . values) in conditions
        for declared = (assoc dimension (project-dimensions project))
        if (null declared)
          collect (format nil "names unknown dimension ~S" dimension)
        else
          append (loop for value in values
                       unless (member value (rest declared))
                         collect (format nil "names ~S, which is not a value of ~S" value dimension))))

(defun vocabulary-errors (entry project)
  (let ((rule (car entry)))
    (mapcar (lambda (message) (rule-message entry "~A" message))
            (append
             (unless (member (rule-action rule) (project-actions project))
               (list (format nil "names unknown action ~S" (rule-action rule))))
             (condition-errors (rule-conditions rule) project)))))

(defun scope-errors (project)
  "Messages for :exhaustive scopes that name undeclared dimensions or values, which would
otherwise admit no situation and silently require nothing."
  (loop for scope in (project-exhaustive project)
        for (action . conditions) = scope
        append (mapcar (lambda (message)
                         (format nil "~@[~A: ~]:exhaustive scope for ~S ~A"
                                 (source-location (project-source-path project) scope) action message))
                       (condition-errors conditions project))))

(defun rules-overlap-p (a b)
  "True when some situation admits both A and B."
  (every (lambda (condition)
           (let ((other (assoc (first condition) (rule-conditions b))))
             (or (null other) (intersection (rest condition) (rest other)))))
         (rule-conditions a)))

(defun override-errors (entry entries)
  (let ((rule (car entry)))
    (loop for id in (rule-overrides rule)
          for target = (find id entries :key #'entry-id :test #'string=)
          append (cond ((null target)
                        (list (rule-message entry "overrides missing rule ~S" id)))
                       ((not (eq (rule-action (car target)) (rule-action rule)))
                        (list (rule-message entry "overrides rule ~S, which is about ~S"
                                            id (rule-action (car target)))))
                       ((not (rules-overlap-p rule (car target)))
                        (list (rule-message entry "overrides rule ~S, but the two never apply together"
                                            id)))))))

(defun override-cycle-errors (entries)
  "One message for each cycle in the :overrides relation, which leaves no rule to win."
  (let ((reported '()) (errors '()))
    (labels ((visit (entry path)
               (let ((start (position (entry-id entry) path :test #'string=)))
                 (if start
                     (let* ((cycle (subseq path start))
                            (key (sort (copy-list cycle) #'string<)))
                       (unless (member key reported :test #'equal)
                         (push key reported)
                         (push (format nil "~@[~A: ~]overrides form a cycle: ~{~S~^, ~}" (source-location (document-source-path (cdr entry)) (car entry)) cycle)
                               errors)))
                     (dolist (id (rule-overrides (car entry)))
                       (let ((target (find id entries :key #'entry-id :test #'string=)))
                         (when target
                           (visit target (append path (list (entry-id entry)))))))))))
      (dolist (entry entries)
        (visit entry '())))
    (nreverse errors)))

(defun situations (dimensions)
  "Every combination of one value for each of DIMENSIONS, as alists in declaration order."
  (if (null dimensions)
      (list '())
      (destructuring-bind ((dimension . values) . rest) dimensions
        (loop for value in values
              append (mapcar (lambda (situation) (acons dimension value situation))
                             (situations rest))))))

(defun situation-text (situation)
  (if situation
      (format nil "when ~{~(~A~)=~(~A~)~^, ~}"
              (loop for (dimension . value) in situation collect dimension collect value))
      "in every situation"))

(defun conditions-admit-p (conditions situation)
  (every (lambda (condition)
           (member (cdr (assoc (first condition) situation)) (rest condition)))
         conditions))

(defun action-errors (action entries project)
  "Disagreements among the rules for ACTION, and, when ACTION is exhaustive, the situations no
rule reaches."
  (let* ((own (remove-if-not (lambda (entry) (eq (rule-action (car entry)) action)) entries))
         (scopes (remove action (project-exhaustive project) :key #'first :test-not #'eq))
         (dimensions (remove-if-not (lambda (dimension)
                                      (or (some (lambda (entry)
                                                  (assoc (first dimension) (rule-conditions (car entry))))
                                                own)
                                          (some (lambda (scope) (assoc (first dimension) (rest scope)))
                                                scopes)))
                                    (project-dimensions project)))
         (reported '())
         (errors '())
         (wins (mapcar #'list own))
         (applied '()))
    (dolist (situation (situations dimensions))
      (let* ((applicable (remove-if-not (lambda (entry) (conditions-admit-p (rule-conditions (car entry)) situation)) own))
             (winners (remove-if (lambda (entry)
                                   (some (lambda (other)
                                           (member (entry-id entry) (rule-overrides (car other))
                                                   :test #'string=))
                                         applicable))
                                 applicable)))
        (dolist (entry winners)
          (push situation (rest (assoc entry wins))))
        (setf applied (union applied applicable))
        (let ((scope (and (null applicable)
                          (find-if (lambda (entry) (conditions-admit-p (rest entry) situation)) scopes))))
          (when scope
            (push (format nil "~@[~A: ~]~S has no rule~@[ ~A~]"
                          (source-location (project-source-path project) scope) action
                          (and situation (situation-text situation)))
                  errors)))
        (loop for (a . rest) on winners
              do (dolist (b rest)
                   (unless (or (eq (rule-verdict (car a)) (rule-verdict (car b)))
                               (member (cons a b) reported :test #'equal))
                     (push (cons a b) reported)
                     (push (format nil "~@[~A: ~]rules ~A (~(~A~)) and ~A (~(~A~)) disagree on ~S ~A; give ~
the one that should win :overrides" (source-location (document-source-path (cdr b)) (car b)) (entry-label a) (rule-verdict (car a)) (entry-label b) (rule-verdict (car b)) action (situation-text situation))
                           errors))))))
    (append (nreverse errors)
            (idle-rule-errors (remove-if-not (lambda (win) (member (car win) applied)) wins)))))

(defun idle-rule-errors (wins)
  "Messages for rules that decide nothing: overridden wherever they apply, or giving the verdict
another rule already gives in every situation where they win. WINS pairs each rule entry that
applies somewhere with the situations it wins, in document order."
  (loop for (entry . won) in wins
        for verdict = (rule-verdict (car entry))
        for cover = (and won
                         (find-if (lambda (other)
                                    (and (not (eq (car other) entry))
                                         (eq (rule-verdict (car (car other))) verdict)
                                         (subsetp won (rest other) :test #'equal)
                                         (or (not (subsetp (rest other) won :test #'equal))
                                             (< (position other wins) (position entry wins :key #'car)))))
                                  wins))
        when (null won)
          collect (rule-message entry "is overridden wherever it applies, so it decides nothing")
        when cover
          collect (rule-message entry "repeats rule ~A, which already gives ~(~A~) wherever ~S does; ~
remove it or refer to that rule~:[~;, moving its :overrides to the rule that stays~]"
                                (entry-label (car cover)) verdict (entry-id entry)
                                (rule-overrides (car entry)))))

(defun rule-errors (documents project)
  "Every problem with the rules in DOCUMENTS under the vocabulary PROJECT declares."
  (let* ((project (or project (make-project)))
         (entries (rule-entries documents)))
    (append
     (loop for (entry . rest) on entries
           for twin = (find (entry-id entry) rest :key #'entry-id :test #'string=)
           when twin
             collect (rule-message twin "is defined twice~@[; the first is in ~A~]"
                                   (document-source-path (cdr entry))))
     (loop for entry in entries
           append (vocabulary-errors entry project)
           append (override-errors entry entries))
     (override-cycle-errors entries)
     (scope-errors project)
     (loop for action in (project-actions project)
           unless (find action entries :key (lambda (entry) (rule-action (car entry))))
             collect (format nil "~@[~A: ~]action ~S is not used by any rule" (source-location (project-source-path project) (project-actions project)) action)
           append (action-errors action entries project)))))
