(in-package #:prompt-generator)

;;; Consistency checks across documents: the claims template uses state in their fields, and the
;;; project's facts. Every check compares declared data, so its result follows from the sources.

(defun located (path object control &rest arguments)
  "A message about OBJECT in the source at PATH, prefixed with its location."
  (format nil "~@[~A: ~]~A" (source-location path object) (apply #'format nil control arguments)))

;; Records name each other in :refs fields. A :refs field of a page template that names uses of
;; the template itself renders page links, whose missing targets the link check reports.

(defun template-records (records template)
  (remove-if-not (lambda (record) (eq (record-template record) template)) records))

(defun record-object (record)
  "The object whose source line a message about RECORD carries."
  (or (record-section record) (record-document record)))

(defun record-located (record object control &rest arguments)
  (apply #'located (document-source-path (record-document record))
         (if (or (source-line object) (null (record-section record))) object (record-section record))
         control arguments))

(defun ref-target-record (records template field ref)
  (find-record records (or (field-target field) (template-name template)) ref))

(defun retiring-fields (template)
  (remove-if-not #'field-retires (template-fields template)))

(defun replacements (records target)
  "The records whose :retires fields name TARGET."
  (loop for record in records
        for template = (record-template record)
        when (some (lambda (field)
                     (some (lambda (ref) (eq (ref-target-record records template field ref) target))
                           (record-field-values record (field-key field))))
                   (retiring-fields template))
          collect record))

(defun template-ref-errors (documents records template)
  "Refs to records of another template or to none, and :retires targets whose status does not
record it."
  (loop for record in (template-records records template)
        append (loop for field in (template-fields template)
                     when (eq (field-value-type field) :refs)
                       append (loop with links = (refs-as-links-p template field)
                                    for ref in (record-field-values record (field-key field))
                                    for target = (ref-target-record records template field ref)
                                    for page = (and links (find-document documents :page
                                                                         (format nil "~A/~A" (template-directory template) ref)))
                                    when (eq target record)
                                      collect (record-located record ref "~A field ~S names the document itself"
                                                              (template-name template) (field-key field))
                                    else when (if links (and page (null target)) (null target))
                                      collect (record-located record ref "~A field ~S names ~S, which is not a use ~
of template ~S" (template-name template) (field-key field) ref
(or (field-target field) (template-name template)))
                                    else when (and target (field-retires field)
                                                   (not (member (record-status target) (field-retires field)
                                                                :test #'string=)))
                                      collect (record-located record ref "~A ~S retires ~S in ~S, but its status ~
is ~S; expected one of ~{~S~^, ~}" (template-name template) (record-name record) ref
(field-key field) (record-status target) (field-retires field))))))

(defun unretired-errors (records template)
  "Records whose status says another record replaced them when none names them in a :retires
field."
  (let ((statuses (remove-duplicates (mapcan (lambda (field) (copy-list (field-retires field)))
                                             (retiring-fields template))
                                     :test #'string=)))
    (loop for record in (template-records records template)
          for status = (record-status record)
          when (and (member status statuses :test #'string=)
                    (null (replacements records record)))
            collect (record-located record status "~A ~S has status ~S, but no ~A ~
names it in ~{~S~^ or ~}" (template-name template) (record-name record) status
(template-name template) (mapcar #'field-key (retiring-fields template))))))

(defun claim-errors (records template)
  "Values of :unique fields that two current records claim, and values of :disjoint fields that
a current record also claims in the other field."
  (let ((current (remove-if-not #'record-current-p (template-records records template)))
        (errors '()))
    (dolist (field (template-fields template))
      (let ((key (field-key field)))
        (when (field-unique field)
          (let ((owners (make-hash-table :test #'equal)))
            (dolist (record current)
              (dolist (value (record-field-values record key))
                (let ((owner (gethash value owners)))
                  (if owner
                      (push (record-located record value "~A ~S and ~A ~S both state ~
~S in ~S; only one current ~A may" (template-name template) (record-name owner) (template-name template)
(record-name record) value key (template-name template))
                            errors)
                      (setf (gethash value owners) record)))))))
        (when (field-disjoint field)
          (let ((other (field-disjoint field)))
            (dolist (record current)
              (dolist (value (record-field-values record key))
                (let ((claimant (find-if (lambda (candidate)
                                           (member value (record-field-values candidate other)
                                                   :test #'equal))
                                         current)))
                  (when (and value claimant)
                    (push (record-located record value "~A ~S states ~S in ~S, but ~A ~
~S states it in ~S" (template-name template) (record-name record) value key
(template-name template) (record-name claimant) other)
                          errors)))))))))
    (nreverse errors)))

(defun part-target-record (part documents records)
  "The record PART links to: a page use, a section use whose heading a section link names, or the
record a use names. NIL for any other part."
  (typecase part
    (use-ref (find-record records (use-ref-template part) (use-ref-id part)))
    (link (let* ((target (link-target part))
                 (document (and (consp target) (eq (car target) :page)
                                (find-document documents :page (cdr target)))))
            (when document
              (let* ((sections (and (link-section part)
                                    (sections-titled-in document (link-section part))))
                     (section (and (= (length sections) 1) (first sections))))
                (or (and section (section-template section)
                         (find section records :key #'record-section))
                    (and (document-template document)
                         (find-if (lambda (record) (and (eq (record-document record) document)
                                                        (null (record-section record))))
                                  records)))))))))

(defun map-held-parts (function document records)
  "Call FUNCTION on each part of DOCUMENT with the record that holds it, the innermost section
use or else the page use, or NIL, and whether a non-current section use encloses it."
  (let ((page (find-if (lambda (record) (and (eq (record-document record) document)
                                             (null (record-section record))))
                       records)))
    (labels ((parts (list holder retired)
               (dolist (part list)
                 (funcall function part holder retired)
                 (parts (part-children part) holder retired)))
             (sections (list holder retired)
               (dolist (section list)
                 (let* ((record (and (section-template section)
                                     (find section records :key #'record-section)))
                        (holder (or record holder))
                        (retired (or retired (and record (not (record-current-p record))))))
                   (parts (section-body section) holder retired)
                   (sections (section-children section) holder retired)))))
      (parts (document-preamble document) page nil)
      (sections (document-sections document) page nil))))

(defun retired-link-errors (documents records)
  "Links from a current document to a record that is not current, except from inside a section
use that is not current, and except to a record that the holding record itself retires. Index
rows are not parts, so they are exempt."
  (let ((errors '()))
    (dolist (document documents)
      (when (current-document-p document)
        (map-held-parts
         (lambda (part holder retired)
           (let ((target (and (not retired) (part-target-record part documents records))))
             (when (and target (not (record-current-p target))
                        (not (member holder (replacements records target))))
               (push (located (document-source-path document) part "links to ~A ~S, whose ~
status is ~S~@[; link ~{~S~^ or ~} instead~]" (template-name (record-template target))
(record-name target) (record-status target)
(mapcar #'record-name (remove-if-not #'record-current-p (replacements records target))))
                     errors))))
         document records)))
    (nreverse errors)))

(defun document-indexes (documents)
  (loop for document in documents
        append (remove-if-not (lambda (part) (and (index-p part) (template-p (index-template part))))
                              (document-parts document))))

(defun index-coverage-errors (documents records)
  "Records of a template that some index lists, but that no index of it selects."
  (let ((indexes (document-indexes documents)))
    (loop for record in records
          for template = (record-template record)
          for own = (remove-if-not (lambda (index) (eq (index-template index) template)) indexes)
          when (and own (notany (lambda (index) (member record (index-records index records))) own))
            collect (record-located record (record-object record) "~A ~S appears in no (index ~S); widen ~
a :where or add an index" (template-name template) (record-id record) (template-name template)))))

(defun duplicate-use-errors (records)
  "Section uses of one template whose ids collide, ignoring case."
  (loop for (record . rest) on (reverse (remove-if-not #'record-section records))
        for first = (find-if (lambda (other)
                               (and (eq (record-template other) (record-template record))
                                    (string-equal (record-id other) (record-id record))))
                             rest :from-end t)
        when first
          collect (record-located record (record-object record) "~A ~S is defined twice; the first is in ~A"
                                  (template-name (record-template record)) (record-id record)
                                  (document-source-path (record-document first)))
          into errors
        finally (return (reverse errors))))

(defun linked-records (document documents records)
  "The records DOCUMENT names: by a link or a use, including :refs values rendered in it, and by
the rows of its indexes."
  (let ((named '()))
    (dolist (part (document-parts document))
      (let ((target (part-target-record part documents records)))
        (when target (pushnew target named)))
      (when (and (index-p part) (template-p (index-template part)))
        (dolist (record (index-records part records)) (pushnew record named))))
    named))

(defun coverage-errors (documents records template)
  "The current records of TEMPLATE that an entry of its :covered-by does not name, and the
exceptions that name a missing record or one that is named anyway."
  (let ((own (template-records records template))
        (name (template-name template))
        (path (template-source-path template)))
    (loop for entry in (template-covered-by template)
          append (multiple-value-bind (named place where)
                     (if (eq (first entry) :page)
                         (let ((page (find-document documents :page (second entry))))
                           (values (and page (linked-records page documents records))
                                   (format nil "page ~S" (second entry))
                                   (if page (format nil "page ~S" (second entry)) :missing)))
                         (destructuring-bind (other-name key) (subseq entry 1 3)
                           (values (loop for record in records
                                         for other = (record-template record)
                                         when (and (string-equal (template-name other) other-name)
                                                   (record-current-p record))
                                           append (let ((field (find key (template-fields other)
                                                                     :key #'field-key)))
                                                    (loop for ref in (record-field-values record key)
                                                          for target = (ref-target-record records other field ref)
                                                          when target collect target)))
                                   (format nil "~S of any ~A" key other-name)
                                   (format nil "~A ~S" other-name key))))
                   (let ((except (car (last entry))))
                     (if (eq where :missing)
                         (list (located path entry "template ~S: :covered-by names missing page ~S" name
                                        (second entry)))
                         (append
                          (loop for record in own
                                when (and (record-current-p record)
                                          (not (member record named))
                                          (not (assoc (record-id record) except :test #'string=)))
                                  collect (record-located record (record-object record) "~A ~S is not named in ~A ~
(template ~S, :covered-by)" name (record-id record) place name))
                          (loop for exception in except
                                for record = (find (first exception) own :key #'record-id :test #'string=)
                                when (null record)
                                  collect (located path exception "~A :covered-by excepts missing ~S" name
                                                   (first exception))
                                else when (member record named)
                                  collect (located path exception "~A :covered-by excepts ~S, which ~A ~
already names" name (first exception) where)))))))))

(defun template-errors (documents)
  (let* ((records (all-records documents))
         (templates (remove-duplicates (mapcar #'record-template records))))
    (append (loop for template in templates
                  append (template-ref-errors documents records template)
                  append (unretired-errors records template)
                  append (claim-errors records template))
            (and templates (retired-link-errors documents records))
            (duplicate-use-errors records)
            (index-coverage-errors documents records)
            (loop for template in templates
                  append (coverage-errors documents records template)))))

;;; Facts.


(defun ascii-word-char-p (char)
  (and (< (char-code char) 128) (alphanumericp char)))

(defun number-joint-p (text index direction)
  "True when the character at INDEX of TEXT continues a number: a digit, or a comma or point with
a digit beyond it in DIRECTION, +1 or -1."
  (and (< -1 index (length text))
       (or (ascii-digit-p (char text index))
           (and (find (char text index) ",.")
                (< -1 (+ index direction) (length text))
                (ascii-digit-p (char text (+ index direction)))))))

(defun literal-position (value text)
  "The first position of VALUE in TEXT that is not part of a longer word or number: no ASCII letter
or digit precedes it, no digit follows a value ending in a digit, and no ASCII letter or digit
follows a value ending in a letter. A unit may follow a number, as in 400mm."
  (loop for start = (search value text) then (search value text :start2 (1+ start))
        while start
        for end = (+ start (length value))
        for first = (char value 0)
        for last = (char value (1- (length value)))
        unless (or (and (ascii-word-char-p first) (plusp start)
                        (or (ascii-word-char-p (char text (1- start)))
                            (and (ascii-digit-p first) (number-joint-p text (1- start) -1))))
                   (and (ascii-digit-p last) (number-joint-p text end 1))
                   (and (ascii-word-char-p last) (not (ascii-digit-p last)) (< end (length text))
                        (ascii-word-char-p (char text end))))
          return start))

(defun document-strings (document)
  "The text DOCUMENT writes out directly: the string values of its options, such as a title or a
description, its string parts, and its section titles. The field list a template use opens with
is left out, except for its :inline values: the other values are claims, which cannot hold a
(fact ...)."
  (let ((strings (remove-if-not #'stringp (document-options document))))
    (labels ((add (parts)
               (dolist (part parts)
                 (when (stringp part) (push part strings))
                 (add (part-children part))))
             (add-use (template fields body)
               (cond (fields
                      (loop for (key value) on fields by #'cddr
                            for field = (find key (template-fields template) :key #'field-key)
                            when (eq (field-value-type field) :inline)
                              do (add value))
                      (add (rest body)))
                     (t (add body)))))
      (add-use (document-template document) (document-fields document) (document-preamble document))
      (walk-sections (lambda (section)
                       (push (section-title section) strings)
                       (add-use (section-template section) (section-fields section)
                                (section-body section)))
                     (document-sections document)))
    (reverse strings)))

(defun guarded-exception-p (project name document)
  (find-if (lambda (exception)
             (and (eq (first exception) (document-kind document))
                  (string= (second exception) (document-id document))))
           (cdr (assoc name (project-guarded-exceptions project) :test #'string=))))

(defun guarded-exception-errors (documents project)
  "Exceptions to guarded facts that name a missing document, or one that no longer writes the
fact's value."
  (when project
    (loop for (name . exceptions) in (project-guarded-exceptions project)
          for value = (second (assoc name (project-facts project) :test #'string=))
          for values = (if (listp value) value (list value))
          append (loop for exception in exceptions
                       for (kind id) = exception
                       for document = (find-document documents kind id)
                       for hit = (and document
                                      (some (lambda (string)
                                              (let ((text (without-code-spans string)))
                                                (find-if (lambda (item) (literal-position item text)) values)))
                                            (document-strings document)))
                       if (null document)
                         collect (located (project-source-path project) exception
                                          "guarded fact ~S excepts missing ~(~A~) ~S" name kind id)
                       else unless hit
                         collect (located (project-source-path project) exception
                                          "guarded fact ~S excepts ~A, which no longer writes ~S" name
                                          (document-label document) (first values))))))

(defun guarded-fact-errors (documents project)
  (let* ((guarded (and project (project-guarded-facts project)))
         (facts (cond ((null guarded) '())
                      ((eq guarded :all) (project-facts project))
                      (t (remove-if-not (lambda (entry) (member (first entry) guarded :test #'string=))
                                        (project-facts project))))))
    (loop for document in documents
          when facts
          append (loop for string in (document-strings document)
                       for text = (without-code-spans string)
                       append (loop for (name value) in facts
                                    for hit = (and (not (guarded-exception-p project name document))
                                                   (find-if (lambda (item) (literal-position item text))
                                                       (if (listp value) value (list value))))
                                    when hit
                                      collect (located (document-source-path document) string
                                                       "writes ~S, the value of fact ~S; write (fact ~S) ~
so the two cannot drift apart" hit name name))))))

(defun numbers-in (text)
  "The numbers written in TEXT: digits with optional comma groups and one decimal part, with a
minus sign when a - that follows no letter or digit comes right before them."
  (let ((numbers '()) (index 0) (length (length text)))
    (loop while (< index length)
          do (if (ascii-digit-p (char text index))
                 (let ((end index) (point nil))
                   (loop while (and (< end length)
                                    (or (ascii-digit-p (char text end))
                                        (and (or (char= (char text end) #\,)
                                                 (and (char= (char text end) #\.) (not point)))
                                             (< (1+ end) length)
                                             (ascii-digit-p (char text (1+ end))))))
                         do (when (char= (char text end) #\.) (setf point end))
                            (incf end))
                   (let* ((digits (remove #\, (subseq text index end)))
                          (dot (position #\. digits))
                          (magnitude (if dot
                                         (+ (parse-integer digits :end dot)
                                            (/ (parse-integer digits :start (1+ dot))
                                               (expt 10 (- (length digits) dot 1))))
                                         (parse-integer digits)))
                          (negative (and (plusp index) (char= (char text (1- index)) #\-)
                                         (not (and (> index 1)
                                                   (ascii-word-char-p (char text (- index 2))))))))
                     (push (if negative (- magnitude) magnitude) numbers))
                   (setf index end))
                 (incf index)))
    (nreverse numbers)))

(defun in-common-format (value other)
  (if (and (rationalp value) (floatp other))
      (float value other)
      value))

(defun fact-relation-errors (project)
  (when project
    (let ((path (project-source-path project)))
      (loop for relation in (project-fact-relations project)
            for (operator . operands) = relation
            for values = (mapcar (lambda (operand)
                                   (if (realp operand)
                                       operand
                                       (let ((entry (assoc operand (project-facts project)
                                                           :test #'string=)))
                                         (cond ((null entry) (list :missing operand))
                                               ((not (stringp (second entry))) (list :count operand))
                                               ((/= (length (numbers-in (second entry))) 1)
                                                (list :count operand))
                                               (t (first (numbers-in (second entry))))))))
                                 operands)
            for problem = (find-if #'consp values)
            collect (cond ((and problem (eq (first problem) :missing))
                           (located path relation "fact relation ~A names fact ~S, which :facts does ~
not define" (source-text relation) (second problem)))
                          (problem
                           (located path relation "fact relation ~A needs fact ~S to hold exactly ~
one number" (source-text relation) (second problem)))
                          ((not (funcall (ecase (intern (symbol-name operator) '#:keyword)
                                           (:< #'<) (:<= #'<=) (:= #'=) (:/= #'/=) (:> #'>) (:>= #'>=))
                                         (in-common-format (first values) (second values))
                                         (in-common-format (second values) (first values))))
                           (located path relation "fact relation ~A does not hold for ~{~A~^ and ~}"
                                    (source-text relation)
                                    (mapcar (lambda (operand)
                                              (if (realp operand)
                                                  operand
                                                  (format nil "~S" (second (assoc operand (project-facts project)
                                                                                  :test #'string=)))))
                                            operands))))
              into errors
            finally (return (remove nil errors))))))
