(in-package #:prompt-generator)

;;; Consistency checks across documents: the claims template uses state in their fields, and the
;;; project's facts. Every check compares declared data, so its result follows from the sources.

(defun located (path object control &rest arguments)
  "A message about OBJECT in the source at PATH, prefixed with its location."
  (format nil "~@[~A: ~]~A" (source-location path object) (apply #'format nil control arguments)))

(defun field-values (document key)
  "The values DOCUMENT states in field KEY, as a list."
  (let ((value (getf (document-fields document) key)))
    (if (listp value) value (list value))))

(defun template-uses (documents template)
  (remove-if-not (lambda (document) (eq (document-template document) template)) documents))

(defun ref-target (documents template ref)
  (find-document documents :page (format nil "~A/~A" (template-directory template) ref)))

(defun retiring-fields (template)
  (remove-if-not #'field-retires (template-fields template)))

(defun status-of (document)
  (getf (document-fields document) (template-status (document-template document))))

(defun replacements (documents target)
  "The documents whose :retires fields name TARGET."
  (loop for document in documents
        for template = (document-template document)
        when (and template
                  (some (lambda (field)
                          (some (lambda (ref) (eq (ref-target documents template ref) target))
                                (field-values document (field-key field))))
                        (retiring-fields template)))
          collect document))

(defun template-ref-errors (documents template)
  "Refs to documents of another template, and :retires targets whose status does not record it."
  (loop for document in (template-uses documents template)
        for path = (document-source-path document)
        append (loop for field in (template-fields template)
                     when (eq (field-value-type field) :refs)
                       append (loop for ref in (field-values document (field-key field))
                                    for target = (ref-target documents template ref)
                                    when (eq target document)
                                      collect (located path ref "~A field ~S names the document itself"
                                                       (template-name template) (field-key field))
                                    else when (and target (not (eq (document-template target) template)))
                                      collect (located path ref "~A field ~S names ~S, which is not a use ~
of template ~S" (template-name template) (field-key field) ref (template-name template))
                                    else when (and target (field-retires field)
                                                   (not (member (status-of target) (field-retires field)
                                                                :test #'string=)))
                                      collect (located path ref "~A ~S retires ~S in ~S, but its status ~
is ~S; expected one of ~{~S~^, ~}" (template-name template) (document-id document) ref
(field-key field) (status-of target) (field-retires field))))))

(defun unretired-errors (documents template)
  "Documents whose status says another document replaced them when none names them in a :retires
field."
  (let ((statuses (remove-duplicates (mapcan (lambda (field) (copy-list (field-retires field)))
                                             (retiring-fields template))
                                     :test #'string=)))
    (loop for document in (template-uses documents template)
          for status = (status-of document)
          when (and (member status statuses :test #'string=)
                    (null (replacements documents document)))
            collect (located (document-source-path document) status "~A ~S has status ~S, but no ~A ~
names it in ~{~S~^ or ~}" (template-name template) (document-id document) status
(template-name template) (mapcar #'field-key (retiring-fields template))))))

(defun claim-errors (documents template)
  "Values of :unique fields that two current documents claim, and values of :disjoint fields that
a current document also claims in the other field."
  (let ((current (remove-if-not #'current-document-p (template-uses documents template)))
        (errors '()))
    (dolist (field (template-fields template))
      (let ((key (field-key field)))
        (when (field-unique field)
          (let ((owners (make-hash-table :test #'equal)))
            (dolist (document current)
              (dolist (value (field-values document key))
                (let ((owner (gethash value owners)))
                  (if owner
                      (push (located (document-source-path document) value "~A ~S and ~A ~S both state ~
~S in ~S; only one current ~A may" (template-name template) (document-id owner) (template-name template)
(document-id document) value key (template-name template))
                            errors)
                      (setf (gethash value owners) document)))))))
        (when (field-disjoint field)
          (let ((other (field-disjoint field)))
            (dolist (document current)
              (dolist (value (field-values document key))
                (let ((claimant (find-if (lambda (candidate)
                                           (member value (field-values candidate other)
                                                   :test #'equal))
                                         current)))
                  (when (and value claimant)
                    (push (located (document-source-path document) value "~A ~S states ~S in ~S, but ~A ~
~S states it in ~S" (template-name template) (document-id document) value key
(template-name template) (document-id claimant) other)
                          errors)))))))))
    (nreverse errors)))

(defun retired-link-errors (documents)
  "Links from a current document to a template use that is not current, except to a document the
linking document itself retires."
  (loop for document in documents
        when (current-document-p document)
          append (loop for part in (document-parts document)
                       for (kind . id) = (and (link-p part) (consp (link-target part)) (link-target part))
                       for target = (and (eq kind :page) (find-document documents :page id))
                       when (and target (not (current-document-p target))
                                 (not (member document (replacements documents target))))
                         collect (located (document-source-path document) part "links to ~A ~S, whose ~
status is ~S~@[; link ~{~S~^ or ~} instead~]" (template-name (document-template target))
(document-id target) (status-of target)
(mapcar #'document-id (remove-if-not #'current-document-p (replacements documents target)))))))

(defun template-errors (documents)
  (let ((templates (remove-duplicates (remove nil (mapcar #'document-template documents)))))
    (append (loop for template in templates
                  append (template-ref-errors documents template)
                  append (unretired-errors documents template)
                  append (claim-errors documents template))
            (and templates (retired-link-errors documents)))))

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
is left out: it repeats field values, which cannot hold a (fact ...)."
  (let ((strings (remove-if-not #'stringp (document-options document))))
    (labels ((add (parts)
               (dolist (part parts)
                 (when (stringp part) (push part strings))
                 (add (part-children part)))))
      (add (if (document-fields document)
               (rest (document-preamble document))
               (document-preamble document)))
      (walk-sections (lambda (section)
                       (push (section-title section) strings)
                       (add (section-body section)))
                     (document-sections document)))
    (reverse strings)))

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
                                    for hit = (find-if (lambda (item) (literal-position item text))
                                                       (if (listp value) value (list value)))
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
