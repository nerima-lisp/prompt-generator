(in-package #:prompt-generator)

;;; A constraint declares what the documents of some kinds must or must not contain. The checker
;;; reports constraints that cannot be met together or that ask for something Claude Code does not
;;; read, kinds no constraint covers, and documents that break a constraint.

(defparameter *generated-fields*
  '((:skill "name" "description")
    (:command "argument-hint" "description")
    (:agent "name" "description")
    (:output-style "name" "description"))
  "Fields the generator writes for every document of a kind, which a constraint cannot forbid.")

(defun constraint-label (constraint project)
  (format nil "constraint ~S~@[ in ~A~]" (constraint-id constraint) (project-source-path project)))

(defun subject-text (subject)
  (ecase (first subject)
    (:frontmatter (format nil "frontmatter field ~{~A~^.~}" (rest subject)))
    (:section (format nil "section ~S" (second subject)))
    (:section-order (format nil "section order ~{~S~^, ~}" (rest subject)))
    (:preamble "text before the first section")
    (:documents (format nil "documents ~{~S~^, ~}" (rest subject)))))

(defun path-type (kind path)
  "The field type at PATH in a KIND document's frontmatter, :any inside a free-form map, or NIL
when Claude Code does not read that path."
  (let ((type (field-type kind (first path))))
    (loop for key in (rest path)
          do (setf type (cond ((eq type :any) :any)
                              ((eq type :map) :any)
                              ((and (consp type) (eq (first type) :map))
                               (second (assoc key (rest type) :test #'string=)))
                              (t nil))))
    type))

(defun declaration-errors (constraint)
  "Why CONSTRAINT asks for something no document of its kinds can hold."
  (let ((subject (constraint-subject constraint))
        (values (constraint-values constraint)))
    (append
     (when (and values (not (eq (first subject) :frontmatter)))
       (list ":values applies only to a frontmatter subject"))
     (when (and (member (first subject) '(:section-order))
                (eq (constraint-verdict constraint) :forbid))
       (list (format nil "~(~S~) can only be required" (first subject))))
     (when (and (eq (first subject) :documents) (constraint-ids constraint))
       (list ":ids does not apply to a documents subject, which names the ids itself"))
     (when (eq (first subject) :frontmatter)
       (loop for kind in (constraint-kinds constraint)
             for type = (path-type kind (rest subject))
             append (cond ((null type)
                           (list (format nil "names ~A, which Claude Code does not read in a ~(~A~) (~A)"
                                         (subject-text subject) kind
                                         (or (cdr (assoc kind *claude-docs*)) "it has no frontmatter"))))
                          ((and (eq (constraint-verdict constraint) :forbid) (null values)
                                (null (rest (rest subject)))
                                (member (second subject) (cdr (assoc kind *generated-fields*))
                                        :test #'string=))
                           (list (format nil "forbids ~A, which the generator writes for every ~(~A~)"
                                         (subject-text subject) kind)))
                          ((not (eq type :any))
                           (loop for value in values
                                 for error = (field-value-error type value)
                                 when error
                                   collect (format nil "value ~S for a ~(~A~) ~A" value kind error)))))))))

(defun scopes-overlap-p (a b)
  (and (intersection (constraint-kinds a) (constraint-kinds b))
       (or (null (constraint-ids a)) (null (constraint-ids b))
           (intersection (constraint-ids a) (constraint-ids b) :test #'string=))))

(defun constraint-conflict (a b)
  "Why A and B cannot both hold for a document in both their scopes, or NIL."
  (let ((sa (constraint-subject a)) (sb (constraint-subject b))
        (va (constraint-verdict a)) (vb (constraint-verdict b))
        (xa (constraint-values a)) (xb (constraint-values b)))
    (flet ((set-equal (x y) (and (subsetp x y :test #'equal) (subsetp y x :test #'equal))))
      (case (first sa)
        (:section-order
         (when (eq (first sb) :section-order)
           (loop for (first . later) on (rest sa)
                 thereis (loop for second in later
                               thereis (let ((p (position first (rest sb) :test #'string=))
                                             (q (position second (rest sb) :test #'string=)))
                                         (and p q (> p q)
                                              (format nil "orders ~S and ~S the other way" first second)))))))
        (:documents
         (when (eq (first sb) :documents)
           (cond ((and (eq va :require) (eq vb :require)
                       (equal (constraint-kinds a) (constraint-kinds b))
                       (not (set-equal (rest sa) (rest sb))))
                  "requires a different set of documents")
                 ((and (not (eq va vb))
                       (intersection (rest sa) (rest sb) :test #'string=)
                       (subsetp (constraint-kinds (if (eq va :require) a b))
                                (constraint-kinds (if (eq va :forbid) a b))))
                  (format nil "~:[forbids~;requires~] ~{~S~^, ~}, which the other ~:[requires~;forbids~]"
                          (eq va :require) (intersection (rest sa) (rest sb) :test #'string=)
                          (eq va :require))))))
        (t
         (when (equal sa sb)
           (cond ((and (eq va :require) (eq vb :require))
                  (when (and xa xb (null (intersection xa xb :test #'equal)))
                    "requires values that the other excludes"))
                 ((eq va vb) nil)
                 (t (let ((required (if (eq va :require) xa xb))
                          (forbidden (if (eq va :forbid) xa xb)))
                      (cond ((null forbidden) "requires what the other forbids")
                            ((and required (subsetp required forbidden :test #'equal))
                             "requires only values that the other forbids")))))))))))

(defun constraint-errors (project)
  "Problems with the constraints themselves: duplicate ids, impossible declarations, pairs that
cannot hold together, and kinds that :exhaustive-kinds leaves uncovered."
  (let ((constraints (project-constraints project))
        (prefix (project-source-path project)))
    (append
     (loop for (constraint . rest) on constraints
           when (find (constraint-id constraint) rest :key #'constraint-id :test #'string=)
             collect (format nil "~@[~A: ~]constraint ~S is declared twice" (source-location prefix constraint) (constraint-id constraint)))
     (loop for constraint in constraints
           append (mapcar (lambda (message)
                            (format nil "~@[~A: ~]constraint ~S ~A" (source-location prefix constraint) (constraint-id constraint) message))
                          (declaration-errors constraint)))
     (loop for (a . rest) on constraints
           append (loop for b in rest
                        for conflict = (and (scopes-overlap-p a b) (constraint-conflict a b))
                        when conflict
                          collect (format nil "~@[~A: ~]constraints ~S and ~S cannot both hold: one ~
~A, and both apply to some document" (source-location prefix b) (constraint-id a) (constraint-id b) conflict)))
     (loop for kind in (project-exhaustive-kinds project)
           unless (find-if (lambda (constraint)
                             (and (member kind (constraint-kinds constraint))
                                  (null (constraint-ids constraint))))
                           constraints)
             collect (format nil "~@[~A: ~]:exhaustive-kinds lists ~(~S~), but no constraint covers ~
every ~(~A~)" (source-location prefix (project-exhaustive-kinds project)) kind kind)))))

(defun path-value (entries path)
  "The value at PATH in the frontmatter ENTRIES, and whether it is present."
  (loop for (key . rest) on path
        for entry = (and (map-value-p entries) (assoc key entries :test #'string=))
        do (cond ((null entry) (return (values nil nil)))
                 ((null rest) (return (values (second entry) t)))
                 (t (setf entries (second entry))))))

(defun section-titles (document)
  (mapcar #'section-title (document-sections document)))

(defun violation (constraint document project control &rest arguments)
  (format nil "~@[~A: ~]~A ~? (~A: ~A)" (source-location (document-source-path document) document) (document-label document) control arguments (constraint-label constraint project) (constraint-reason constraint)))

(defun document-violations (constraint document project)
  (let ((subject (constraint-subject constraint))
        (required (eq (constraint-verdict constraint) :require))
        (values (constraint-values constraint)))
    (flet ((report (control &rest arguments)
             (list (apply #'violation constraint document project control arguments))))
      (ecase (first subject)
        (:frontmatter
         (if required
             (multiple-value-bind (value present)
                 (path-value (document-frontmatter document) (rest subject))
               (cond ((not present)
                      (report "lacks ~A, which is required" (subject-text subject)))
                     ((and values (not (member value values :test #'equal)))
                      (report "sets ~A to ~S, not one of ~{~S~^, ~}" (subject-text subject) value
                              values))))
             (loop for (block entries) in (list (list :claude-code (document-frontmatter document))
                                                (list :codex (document-option document :codex))
                                                (list :pi (document-option document :pi)))
                   append (multiple-value-bind (value present) (path-value entries (rest subject))
                            (when (and present (or (null values) (member value values :test #'equal)))
                              (report "sets ~A~:[~*~; to ~S~]~:[~*~; in its ~(~S~) block~], which is forbidden"
                                      (subject-text subject) values value
                                      (not (eq block :claude-code)) block))))))
        (:section
         (let ((present (member (second subject) (section-titles document) :test #'string=)))
           (cond ((and required (not present)) (report "lacks ~A, which is required" (subject-text subject)))
                 ((and (not required) present) (report "has ~A, which is forbidden" (subject-text subject))))))
        (:section-order
         (let ((present (remove-if-not (lambda (title) (member title (rest subject) :test #'string=))
                                       (section-titles document))))
           (unless (equal present (remove-if-not (lambda (title) (member title present :test #'string=))
                                                 (rest subject)))
             (report "orders its sections ~{~S~^, ~}, not as ~A" present (subject-text subject)))))
        (:preamble
         (let ((present (document-preamble document)))
           (cond ((and required (not present)) (report "lacks text before the first section, which is required"))
                 ((and (not required) present) (report "has text before the first section, which is forbidden")))))))))

(defun documents-violations (constraint documents project)
  "Violations of a documents subject, which concerns the set of documents rather than one."
  (let* ((kinds (constraint-kinds constraint))
         (ids (rest (constraint-subject constraint)))
         (present (loop for document in documents
                        when (member (document-kind document) kinds)
                          collect (document-id document)))
         (label (format nil "(~A: ~A)" (constraint-label constraint project) (constraint-reason constraint))))
    (if (eq (constraint-verdict constraint) :require)
        (append
         (loop for id in ids
               unless (member id present :test #'string=)
                 collect (format nil "~@[~A: ~]no ~{~(~A~)~^ or ~} ~S exists ~A"
                                 (source-location (project-source-path project) constraint) kinds id label))
         (loop for id in present
               unless (member id ids :test #'string=)
                 collect (format nil "~@[~A: ~]~{~(~A~)~^ or ~} ~S is not one of ~{~S~^, ~} ~A"
                                 (source-location (project-source-path project) constraint) kinds id ids label)))
        (loop for id in present
              when (member id ids :test #'string=)
                collect (format nil "~@[~A: ~]~{~(~A~)~^ or ~} ~S exists ~A"
                                (source-location (project-source-path project) constraint) kinds id label)))))

(defun constraint-violations (documents project)
  (loop for constraint in (project-constraints project)
        append (if (eq (first (constraint-subject constraint)) :documents)
                   (documents-violations constraint documents project)
                   (loop for document in documents
                         when (and (member (document-kind document) (constraint-kinds constraint))
                                   (or (null (constraint-ids constraint))
                                       (member (document-id document) (constraint-ids constraint)
                                               :test #'string=)))
                           append (document-violations constraint document project)))))

(defun uncovered-kind-errors (documents project)
  "Kinds that have documents but that :exhaustive-kinds leaves out, once it is declared."
  (when (project-exhaustive-kinds project)
    (loop for kind in (remove-duplicates (mapcar #'document-kind documents))
          unless (member kind (project-exhaustive-kinds project))
            collect (format nil "~@[~A: ~]~(~A~) documents exist, but :exhaustive-kinds leaves ~
~(~S~) out" (source-location (project-source-path project) (project-exhaustive-kinds project)) kind kind))))

(defun structure-errors (documents project)
  (when project
    (let ((errors (constraint-errors project)))
      (or errors
          (append (uncovered-kind-errors documents project)
                  (constraint-violations documents project))))))
