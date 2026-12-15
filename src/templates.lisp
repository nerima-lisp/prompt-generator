(in-package #:prompt-generator)

;;; Project-defined templates. A (template "<name>" ...) form declares a document form and the
;;; typed fields its uses state; a use (<name> "<id>" :field value ... body) expands into a document
;;; of the template's kind by substitution alone, so a project defines forms without running code.

(defparameter *field-types* '(:text :date :list :refs :inline))

(defparameter *body-form-names*
  '("SECTION" "UL" "OL" "ITEM" "CODE-BLOCK" "SHELL-BLOCK" "TABLE" "ROW" "CELL" "GLOSSARY"
    "BLOCKQUOTE" "INDEX" "REF" "FACT" "PRINCIPLE" "RULE" "LINK" "LABEL" "LABELS" "ARGUMENT"
    "VARIABLE" "SHELL" "IMPORT" "USE" "VALUE")
  "The operators of the forms a document body may hold, and the names reserved for later ones.")

(defun reserved-operator-names ()
  "The operator names a template must not take."
  (append (list "PROJECT" "TEMPLATE") (mapcar #'car *document-operators*)
          *body-form-names*))

(defun distinct-strings-p (list)
  (and (listp list) (every #'phrase-p list)
       (= (length list) (length (remove-duplicates list :test #'string=)))))

(defun page-directory-p (string)
  (and (stringp string) (plusp (length string)) (every #'id-segment-p (split-path string))))

(defun parse-field (path entry)
  (with-source-form (entry)
    (unless (and (consp entry) (keywordp (first entry)))
      (source-fail path "field ~S needs the form (:key :label \"<label>\" option ...)" entry))
    (when (eq (first entry) :title)
      (source-fail path "field :title is reserved for the document title"))
    (multiple-value-bind (options body)
        (split-options path (rest entry) '(:label :type :required :one-of :unique :disjoint :retires
                                           :template))
      (when body
        (source-fail path "field ~S takes only options, got ~S" (first entry) body))
      (destructuring-bind (&key label (type :text) required one-of unique disjoint retires
                             ((:template target)))
          options
        (unless (one-line-text-p label)
          (source-fail path "field ~S needs a one-line :label" (first entry)))
        (unless (member type *field-types*)
          (source-fail path "field ~S has :type ~S; expected one of ~{~S~^, ~}" (first entry) type
                       *field-types*))
        (unless (member required '(nil :true :false))
          (source-fail path "field ~S needs :required :true or :false" (first entry)))
        (setf required (eq required :true))
        (unless (member unique '(nil :true :false))
          (source-fail path "field ~S needs :unique :true or :false" (first entry)))
        (setf unique (eq unique :true))
        (when (and one-of (not (eq type :inline)) (not (and (member type '(:text :list)) (distinct-strings-p one-of))))
          (source-fail path "field ~S: :one-of needs a :text or :list field and a list of distinct ~
values" (first entry)))
        (when (and unique (eq type :refs))
          (source-fail path "field ~S: :unique applies to :text, :date, and :list fields" (first entry)))
        (when (and disjoint (not (eq type :inline)) (not (and (keywordp disjoint) (member type '(:text :list)))))
          (source-fail path "field ~S: :disjoint needs a :text or :list field and names another ~
field" (first entry)))
        (when (and retires (not (eq type :inline)) (not (and (eq type :refs) (distinct-strings-p retires))))
          (source-fail path "field ~S: :retires needs a :refs field and a list of distinct status ~
values" (first entry)))
        (when (and target (not (and (eq type :refs) (stringp target) (id-segment-p target))))
          (source-fail path "field ~S: :template needs a :refs field and a template name" (first entry)))
        (make-field (first entry) label type required one-of unique disjoint retires target)))))

(defun inline-field-errors (template parsed fields path)
  "Reject the options an :inline field cannot take: it holds prose, not a claim to compare."
  (dolist (field parsed)
    (when (eq (field-value-type field) :inline)
      (let ((option (cond ((field-one-of field) :one-of) ((field-unique field) :unique)
                          ((field-disjoint field) :disjoint) ((field-retires field) :retires))))
        (when option
          (with-source-error-form ((nth (position field parsed) fields))
            (source-fail path "field ~S of template ~S has type :inline, which cannot take ~(~S~)"
                         (field-key field) template option)))))))

(defun parse-template (path form)
  (with-source-form (form)
    (let ((name (second form)))
      (unless (and (stringp name) (id-segment-p name))
        (source-fail path "template needs a name of letters, digits, '.', '_', or '-', got ~S" name))
      (when (member (string-upcase name) (reserved-operator-names) :test #'string=)
        (source-fail path "template name ~S is reserved: it is a form name" name))
      (multiple-value-bind (options body)
          (split-options path (cddr form)
                         '(:kind :directory :fields :status :current :sections :separator
                           :label-separator :covered-by))
        (when body
          (source-fail path "template ~S takes only options, got ~S" name body))
        (destructuring-bind (&key kind directory fields status current sections (separator ", ")
                               (label-separator ": ") covered-by)
            options
          (unless (member kind '(:page :section))
            (source-fail path "template ~S needs :kind :page or :kind :section" name))
          (with-source-error-form (directory)
            (if (eq kind :page)
                (unless (page-directory-p directory)
                  (source-fail path "template ~S needs a :directory of page id segments" name))
                (when directory
                  (source-fail path "section template ~S takes no :directory; its uses stand in ~
pages" name))))
          (unless (listp fields)
            (source-fail path "template ~S needs :fields as a list of (:key ...) entries" name))
          (with-source-error-form (label-separator)
            (unless (and (stringp label-separator) (notany #'line-break-or-control-p label-separator))
              (source-fail path "template ~S needs :label-separator as a one-line string" name)))
          (let ((parsed (mapcar (lambda (entry) (parse-field path entry)) fields)))
            (inline-field-errors name parsed fields path)
            (dolist (field parsed)
              (when (and (field-retires field) (field-target field)
                         (string-not-equal (field-target field) name))
                (with-source-error-form ((nth (position field parsed) fields))
                  (source-fail path "field ~S: :retires needs :refs that names uses of template ~S itself"
                               (field-key field) name))))
            (loop for (field . rest) on parsed
                  when (find (field-key field) rest :key #'field-key)
                    do (source-fail path "template ~S declares field ~S twice" name (field-key field)))
            (flet ((find-field (key) (find key parsed :key #'field-key)))
              (dolist (field parsed)
                (with-source-error-form ((nth (position field parsed) fields))
                  (let ((other (and (field-disjoint field) (find-field (field-disjoint field)))))
                    (when (and (field-disjoint field)
                               (or (null other) (eq other field)
                                   (not (member (field-value-type other) '(:text :list)))))
                      (source-fail path "field ~S: :disjoint ~S names no other :text or :list field"
                                   (field-key field) (field-disjoint field))))))
              (with-source-error-form (status)
                (let ((field (and status (find-field status))))
                  (when (and status (not (and field (eq (field-value-type field) :text)
                                              (field-required field) (field-one-of field))))
                    (source-fail path "template ~S: :status ~S needs a required :text field with ~
:one-of" name status))))
              (let ((values (and status (field-one-of (find-field status)))))
                (with-source-error-form (current)
                  (cond ((and current (null status))
                         (source-fail path "template ~S: :current needs :status" name))
                        ((and status (null current))
                         (source-fail path "template ~S: :status needs :current, the status values of a ~
current document" name))
                        ((not (and (distinct-strings-p current)
                                   (subsetp current values :test #'string=)))
                         (source-fail path "template ~S: :current needs distinct values of the ~
:status field" name))))
                (dolist (field parsed)
                  (when (field-retires field)
                    (with-source-error-form ((nth (position field parsed) fields))
                      (unless (and status (subsetp (field-retires field) values :test #'string=))
                        (source-fail path "field ~S: :retires needs :status and values of the ~
:status field" (field-key field))))))))
            (with-source-error-form (sections)
              (unless (or (null sections) (distinct-strings-p sections))
                (source-fail path "template ~S needs :sections as a list of distinct titles" name)))
            (with-source-error-form (separator)
              (unless (and (stringp separator) (plusp (length separator)))
                (source-fail path "template ~S needs a non-empty :separator" name)))
            (make-template name kind (or directory "") parsed status current sections separator path
                           label-separator
                           (with-source-error-form (covered-by)
                             (parse-covered-by path name covered-by)))))))))

(defun parse-covered-by (path name entries)
  "Each entry as (:page \"<id>\" exceptions) or (:refs \"<template>\" :<field> exceptions)."
  (unless (listp entries)
    (source-fail path "template ~S: :covered-by needs a list of (:page \"<id>\") and (:refs ~
\"<template>\" :<field>) entries" name))
  (mapcar (lambda (entry)
            (with-source-form (entry)
              (let* ((kind (and (consp entry) (first entry)))
                     (head (case kind (:page 2) (:refs 3) (t 0))))
                (unless (and (plusp head) (>= (length entry) head)
                             (stringp (second entry))
                             (if (eq kind :page)
                                 (valid-id-p :page (second entry))
                                 (and (id-segment-p (second entry)) (keywordp (third entry)))))
                  (source-fail path "template ~S: :covered-by entry ~S is not (:page \"<id>\") or ~
(:refs \"<template>\" :<field>), each with an optional :except" name entry))
                (multiple-value-bind (options extra) (split-options path (nthcdr head entry) '(:except))
                  (let ((except (getf options :except)))
                    (unless (and (null extra) (listp except)
                                 (every (lambda (exception)
                                          (and (consp exception) (= (length exception) 2)
                                               (stringp (first exception)) (id-segment-p (first exception))
                                               (reason-p (second exception))))
                                        except)
                                 (= (length except)
                                    (length (remove-duplicates except :key #'first :test #'string=))))
                      (source-fail path "template ~S: :except of :covered-by needs a list of (\"<id>\" ~
\"<reason>\") entries, each id once" name))
                    (append (subseq entry 0 head) (list except)))))))
          entries))

(defun ascii-digit-p (char)
  (char<= #\0 char #\9))

(defun date-string-p (value)
  "True when VALUE is a YYYY-MM-DD string naming a real calendar date."
  (and (stringp value) (= (length value) 10)
       (char= (char value 4) #\-) (char= (char value 7) #\-)
       (every (lambda (index) (ascii-digit-p (char value index))) '(0 1 2 3 5 6 8 9))
       (let ((year (parse-integer value :end 4))
             (month (parse-integer value :start 5 :end 7))
             (day (parse-integer value :start 8)))
         (and (<= 1 month 12)
              (<= 1 day (if (= month 2)
                            (if (and (zerop (mod year 4))
                                     (or (plusp (mod year 100)) (zerop (mod year 400))))
                                29 28)
                            (if (member month '(4 6 9 11)) 30 31)))))))

(defun check-field-value (path template field value)
  (with-source-error-form (value)
    (let ((key (field-key field)) (name (template-name template)))
      (ecase (field-value-type field)
        (:text (unless (phrase-p value)
                 (source-fail path "~A field ~S needs a non-blank string" name key)))
        (:date (unless (date-string-p value)
                 (source-fail path "~A field ~S needs a YYYY-MM-DD date, got ~S" name key value)))
        (:list (unless (and value (distinct-strings-p value))
                 (source-fail path "~A field ~S needs a non-empty list of distinct strings" name key)))
        (:refs (unless (and value (distinct-strings-p value) (every #'page-directory-p value))
                 (source-fail path "~A field ~S needs a non-empty list of distinct ~A ids" name key
                              (or (field-target field) name))))
        (:inline (unless (and value (or (phrase-p value) (consp value)))
                   (source-fail path "~A field ~S needs a string or a list of inline parts" name key))))
      (dolist (item (cond ((eq (field-value-type field) :inline) '())
                         ((listp value) value)
                         (t (list value))))
        (when (and (field-one-of field) (not (member item (field-one-of field) :test #'string=)))
          (with-source-error-form (item)
            (source-fail path "~A field ~S has ~S; expected one of ~{~S~^, ~}" name key item
                         (field-one-of field))))))))

(defun source-symbol-named (name)
  (intern name '#:prompt-generator.source))

(defun inline-value-forms (value)
  "The inline forms of an :inline field VALUE: a string, one form, or a list of them."
  (cond ((stringp value) (list value))
        ((and (consp value) (symbolp (first value))) (list value))
        (t value)))

(defun parse-inline-value (path template field value)
  (parse-inline-parts path (inline-value-forms value)
                      (format nil "~A field ~S" (template-name template) (field-key field))))

(defun field-value-for-record (path template field value)
  "VALUE as the record keeps it: an :inline value as its parsed inline parts."
  (if (eq (field-value-type field) :inline)
      (parse-inline-value path template field value)
      value))

(defun refs-as-links-p (template field)
  "True for a :refs field of a page template that names uses of the template itself, which
renders as page links as in v0.2.0; other :refs fields render as (use ...) forms."
  (and (eq (template-kind template) :page)
       (or (null (field-target field)) (string-equal (field-target field) (template-name template)))))

(defun field-item (template field value)
  "The (item ...) form that renders FIELD with VALUE, carrying the lines of the values."
  (let ((separator (template-separator template))
        (head (format nil "~A~A" (field-label field) (template-label-separator template))))
    (remember-source-line
     (cons (source-symbol-named "ITEM")
           (ecase (field-value-type field)
             ((:text :date) (list (remember-source-line (concatenate 'string head value)
                                                        (source-line value))))
             (:list (list (remember-source-line
                           (format nil "~A~{~A~}" head
                                   (loop for (item . rest) on value
                                         collect item when rest collect separator))
                           (source-line value))))
             (:inline (cons head (inline-value-forms value)))
             (:refs (cons head
                          (loop for (ref . rest) on value
                                collect (remember-source-line
                                         (if (refs-as-links-p template field)
                                             (list (source-symbol-named "LINK")
                                                   (list :page (format nil "~A/~A"
                                                                       (template-directory template) ref))
                                                   ref)
                                             (list (source-symbol-named "USE")
                                                   (or (field-target field) (template-name template))
                                                   ref *field-use-marker*))
                                         (or (source-line ref) (source-line value)))
                                when rest collect separator)))))
     (source-line value))))

(defun section-order-error (template sections)
  "The first of the template's sections that SECTIONS lack in the declared order, or NIL."
  (let ((titles (mapcar #'section-title sections)))
    (dolist (title (template-sections template))
      (let ((position (position title titles :test #'string=)))
        (unless position (return title))
        (setf titles (nthcdr (1+ position) titles))))))

(defun expand-template-use (path form template)
  "Parse FORM, a use of TEMPLATE, as the document it expands into."
  (with-source-form (form)
    (let ((id (second form)) (name (template-name template)))
      (unless (and (stringp id) (page-directory-p id))
        (source-fail path "~A needs an id of page id segments, got ~S" name id))
      (multiple-value-bind (options body)
          (split-options path (cddr form)
                         (cons :title (mapcar #'field-key (template-fields template))))
        (let ((items '()) (fields '()))
          (dolist (field (template-fields template))
            (multiple-value-bind (value present) (let ((value (getf options (field-key field) options)))
                                                   (values value (not (eq value options))))
              (cond (present
                     (check-field-value path template field value)
                     (push (field-item template field value) items)
                     (setf fields (append fields (list (field-key field)
                                                       (field-value-for-record path template field
                                                                               value)))))
                    ((field-required field)
                     (source-fail path "~A ~S is missing the required field ~S" name id
                                  (field-key field))))))
          (let* ((title (getf options :title))
                 (expanded (append (list (source-symbol-named "PAGE")
                                         (format nil "~A/~A" (template-directory template) id))
                                   (and title (list :title title))
                                   (and items (list (cons (source-symbol-named "UL") (nreverse items))))
                                   body))
                 (document (parse-document path :page (remember-source-line expanded (source-line form))
                                           :template template :fields fields))
                 (missing (section-order-error template (document-sections document))))
            (when missing
              (source-fail path "~A ~S needs the sections ~{~S~^, ~} in this order; ~S is missing or ~
out of order" name id (template-sections template) missing))
            document))))))

(defun expand-section-use (path form template)
  "Parse FORM, a use of the section template TEMPLATE, as the section it expands into: a heading
\"<id> <title>\", the fields as a list, then the body."
  (with-source-form (form)
    (let ((id (second form)) (name (template-name template)))
      (unless (and (stringp id) (id-segment-p id))
        (source-fail path "~A needs an id of letters, digits, '.', '_', or '-', got ~S" name id))
      (multiple-value-bind (options body)
          (split-options path (cddr form)
                         (cons :title (mapcar #'field-key (template-fields template))))
        (let ((title (getf options :title)) (items '()) (fields '()))
          (unless (one-line-text-p title)
            (source-fail path "~A ~S needs :title, a one-line string" name id))
          (dolist (field (template-fields template))
            (multiple-value-bind (value present) (let ((value (getf options (field-key field) options)))
                                                   (values value (not (eq value options))))
              (cond (present
                     (check-field-value path template field value)
                     (push (field-item template field value) items)
                     (setf fields (append fields (list (field-key field)
                                                       (field-value-for-record path template field
                                                                               value)))))
                    ((field-required field)
                     (source-fail path "~A ~S is missing the required field ~S" name id
                                  (field-key field))))))
          (multiple-value-bind (parts sections)
              (parse-body path (append (and items (list (remember-source-line
                                                         (cons (source-symbol-named "UL") (nreverse items))
                                                         (source-line form))))
                                       body))
            (let ((missing (section-order-error template sections)))
              (when missing
                (source-fail path "~A ~S needs the sections ~{~S~^, ~} in this order; ~S is missing or ~
out of order" name id (template-sections template) missing)))
            (make-section (format nil "~A ~A" id title) parts sections template id fields)))))))

(defun resolve-template-references (templates)
  "Check the templates that :refs fields and :covered-by entries name."
  (flet ((find-named (name) (find name templates :key #'template-name :test #'string-equal)))
    (dolist (template templates)
      (let ((path (template-source-path template)))
        (dolist (field (template-fields template))
          (when (and (field-target field) (not (find-named (field-target field))))
            (source-fail path "~A field ~S names missing template ~S" (template-name template)
                         (field-key field) (field-target field))))
        (dolist (entry (template-covered-by template))
          (when (eq (first entry) :refs)
            (destructuring-bind (other-name key except) (rest entry)
              (declare (ignore except))
              (let* ((other (find-named other-name))
                     (field (and other (find key (template-fields other) :key #'field-key))))
                (unless (and field (eq (field-value-type field) :refs)
                             (string-equal (or (field-target field) (template-name other))
                                           (template-name template)))
                  (source-fail path "template ~S: :covered-by names ~S ~S, which is not a :refs field ~
naming uses of ~S" (template-name template) other-name key (template-name template)))))))))))

(defun parse-sources (entries)
  "Parse ENTRIES, each (label . form). Template forms are parsed first, so a use may precede its
template in path order. Returns the documents and the project, or NIL when no project form exists."
  (let ((templates (loop for (label . form) in entries
                         when (operator-name-p form "TEMPLATE")
                           collect (parse-template label form)))
        (documents '()) (projects '()))
    (loop for (template . rest) on templates
          for other = (find (template-name template) rest :key #'template-name :test #'string-equal)
          when other
            do (with-source-error-form (other)
                 (source-fail (template-source-path other) "template ~S is defined twice; the first is ~
in ~A" (template-name other) (template-source-path template))))
    (resolve-template-references templates)
    (let ((*templates* templates))
    (loop for (label . form) in entries
          for template = (and (consp form) (symbolp (car form))
                              (find (symbol-name (car form))
                                    (remove :section templates :key #'template-kind)
                                    :key (lambda (template) (string-upcase (template-name template)))
                                    :test #'string=))
          unless (operator-name-p form "TEMPLATE")
            do (let ((item (if template
                               (expand-template-use label form template)
                               (parse-form form label))))
                 (if (project-p item) (push item projects) (push item documents)))))
    (when (rest projects)
      (setf projects (nreverse projects))
      (with-source-error-form ((second projects)) (source-fail (project-source-path (second projects)) "a second project form; the first is in ~A" (project-source-path (first projects)))))
    (values (nreverse documents) (first projects))))

(defun load-sources (directory)
  "Read every .lisp file under DIRECTORY. Returns the documents and the project, or NIL when
no project form exists. Source paths are relative to DIRECTORY."
  (parse-sources (read-source-forms directory)))
