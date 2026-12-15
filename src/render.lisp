(in-package #:prompt-generator)

(defparameter *yaml-reserved-words*
  '("true" "false" "null" "yes" "no" "on" "off" "y" "n" "~")
  "Plain scalars that YAML 1.1 or 1.2 resolves to a boolean or null, compared case-insensitively.")

(defun yaml-plain-safe-p (string)
  "True when STRING reads back as the same string written as a YAML plain scalar. A value that
starts with a digit, a sign, or a dot is quoted so that no YAML version resolves it to a number."
  (and (plusp (length string))
       (not (find (char string 0) "{}[]&*!|>'\"%@`,?:-#+.0123456789 "))
       (not (find (char string (1- (length string))) " :"))
       (not (search ": " string))
       (not (search " #" string))
       (notany #'line-break-or-control-p string)
       (not (member string *yaml-reserved-words* :test #'string-equal))))

(defun yaml-quoted (string)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across string
          do (cond ((find char "\\\"") (write-char #\\ out) (write-char char out))
                   ((char= char #\Newline) (write-string "\\n" out))
                   ((line-break-or-control-p char) (format out "\\u~4,'0X" (char-code char)))
                   (t (write-char char out))))
    (write-char #\" out)))

(defun yaml-scalar (value)
  "The YAML text for a frontmatter scalar VALUE."
  (etypecase value
    ((eql :true) "true")
    ((eql :false) "false")
    (integer (format nil "~D" value))
    (string (if (yaml-plain-safe-p value) value (yaml-quoted value)))))

(defun argument-hint-scalar (hint)
  "Claude Code documents a bracketed argument hint unquoted, as in `argument-hint: [message]`, so
a hint that is one bracketed word stays plain."
  (if (and (char= (char hint 0) #\[)
           (char= (char hint (1- (length hint))) #\])
           (= 1 (count #\[ hint) (count #\] hint))
           (not (find-if (lambda (char) (find char ",{}")) hint))
           (yaml-plain-safe-p (subseq hint 1 (1- (length hint)))))
      hint
      (yaml-scalar hint)))

(defun write-frontmatter-entries (entries stream indent)
  (dolist (entry entries)
    (destructuring-bind (key value) entry
      (cond ((map-value-p value)
             (format stream "~vA~A:~%" indent "" (yaml-scalar key))
             (write-frontmatter-entries value stream (+ indent 2)))
            ((consp value)
             (format stream "~vA~A:~%" indent "" (yaml-scalar key))
             (write-yaml-items value stream (+ indent 2)))
            (t
             (format stream "~vA~A: ~A~%" indent "" (yaml-scalar key)
                     (if (and (zerop indent) (string= key "argument-hint"))
                         (argument-hint-scalar value)
                         (yaml-scalar value))))))))

(defun write-yaml-items (items stream indent)
  "Write ITEMS as a YAML block sequence; a map item starts on the dash line."
  (dolist (item items)
    (if (map-value-p item)
        (let ((text (with-output-to-string (out)
                      (write-frontmatter-entries item out (+ indent 2)))))
          (format stream "~vA- ~A" indent "" (subseq text (+ indent 2))))
        (format stream "~vA- ~A~%" indent "" (yaml-scalar item)))))

(defun render-fact (name)
  "A string fact as written; a list fact as code spans separated by commas. An undefined fact
renders as a visible placeholder, which validation reports."
  (let ((entry (assoc name *facts* :test #'string=)))
    (cond ((null entry) (format nil "<undefined fact ~A>" name))
          ((stringp (second entry)) (second entry))
          (t (format nil "~{`~A`~^, ~}" (second entry))))))

(defun render-principle (name)
  "A principle as a link to its source. An undeclared principle renders as its bare name, which
validation reports."
  (let ((entry (assoc name *principles* :test #'string=)))
    (if entry
        (format nil "[~A](~A)" name (second entry))
        name)))

(defvar *document-path* nil
  "The output path of the document being rendered, which document links are relative to.")

(defvar *target* nil
  "The target being rendered, whose paths document links resolve to; NIL uses the source layout.")

(defun relative-path (from to)
  "The path of TO relative to the directory of FROM, both relative to the output root."
  (let* ((from-dirs (butlast (split-path from)))
         (to-parts (split-path to))
         (shared (or (mismatch from-dirs (butlast to-parts) :test #'string=)
                     (length from-dirs))))
    (format nil "~{../~*~}~{~A~^/~}" (nthcdr shared from-dirs) (nthcdr shared to-parts))))

(defun link-href (link)
  (let ((target (link-target link)))
    (if (stringp target)
        target
        (relative-path *document-path* (if (and *target* (not (eq (car target) :page)))
                                           (target-path *target* (car target) (cdr target))
                                           (output-path-for (car target) (cdr target)))))))

(defun render-parts (parts)
  (with-output-to-string (out)
    (dolist (part parts)
      (etypecase part
        (string (write-string part out))
        (ref (format out "\"~A\"" (ref-title part)))
        (fact-ref (write-string (render-fact (fact-ref-name part)) out))
        (principle-ref (write-string (render-principle (principle-ref-name part)) out))
        (rule (write-string (render-parts (rule-body part)) out))
        (link (format out "[~A](~A)" (render-parts (link-parts part)) (link-href part)))
        (label-use (write-string (label-use-text part) out))
        (label-list (write-string (render-label-list (label-list-set part)) out))
        (substitution (write-string (render-substitution part) out))))))

(defun render-substitution (part)
  (let ((value (substitution-value part)))
    (ecase (substitution-kind part)
      (:argument (format nil "$~:[ARGUMENTS~;~:*~A~]" value))
      (:variable (format nil "${~A}" value))
      (:shell (format nil "!`~A`" value))
      (:import (format nil "@~A" (with-output-to-string (out)
                                   (loop for char across value
                                         do (when (char= char #\Space) (write-char #\\ out))
                                            (write-char char out))))))))

(defun indent-lines (text width)
  "TEXT with every line after the first indented by WIDTH spaces, leaving empty lines empty."
  (with-output-to-string (out)
    (loop for (line . rest) on (uiop:split-string text :separator '(#\Newline))
          for first = t then nil
          do (unless (or first (zerop (length line)))
               (format out "~vA" width ""))
             (write-string line out)
             (when rest (terpri out)))))

(defun render-item-list (list)
  (format nil "~{~A~^~%~}"
          (loop for item in (item-list-items list)
                for number from (item-list-start list)
                collect (let* ((marker (if (item-list-ordered list) (format nil "~D. " number) "- "))
                               (width (length marker)))
                          (format nil "~A~A~{~%~vA~A~}" marker
                                  (indent-lines (render-parts (list-item-parts item)) width)
                                  (loop for block in (list-item-blocks item)
                                        append (list width "" (indent-lines (render-block block)
                                                                            width))))))))

(defun render-code-block (block)
  "A fenced code block whose fence is longer than any run of backticks in the code."
  (let ((fence (make-string (max 3 (1+ (longest-backtick-run (code-block-text block))))
                            :initial-element #\`)))
    (format nil "~A~@[~A~]~%~A~%~A" fence (code-block-language block) (code-block-text block) fence)))

(defun render-cell (cell)
  (with-output-to-string (out)
    (loop for char across (render-parts cell)
          do (when (char= char #\|) (write-char #\\ out))
             (write-char char out))))

(defun render-table (table)
  (flet ((row (cells)
           (format nil "|~{~A|~}" (mapcar (lambda (cell)
                                            (let ((text (render-cell cell)))
                                              (if (string= text "") " " (format nil " ~A " text))))
                                          cells))))
    (format nil "~A~%|~{~A~}~{~%~A~}"
            (row (table-columns table))
            (make-list (length (table-columns table)) :initial-element "---|")
            (mapcar #'row (table-rows table)))))

(defun render-label-list (name)
  "The labels of the label set NAME as \"a\", \"a or b\", or \"a, b, or c\". An undeclared set renders
as a visible placeholder, which validation reports."
  (let ((set (find-label-set name)))
    (if set
        (let ((labels (label-set-labels set)))
          (if (cddr labels)
              (format nil "~{~A, ~}or ~A" (butlast labels) (car (last labels)))
              (format nil "~{~A~^ or ~}" labels)))
        (format nil "<undeclared label set ~A>" name))))

(defun render-glossary (glossary)
  "Each label of the glossary's set with its definition, as an unordered list."
  (let ((set (find-label-set (glossary-set glossary))))
    (if set
        (format nil "~{- ~A~^~%~}"
                (loop for label in (label-set-labels set)
                      for definition = (second (assoc label (label-set-definitions set)
                                                      :test #'string=))
                      collect (format nil "~A~@[: ~A~]" label definition)))
        (format nil "- <undeclared label set ~A>" (glossary-set glossary)))))

(defvar *quote-markers* t
  "When NIL, a block quote renders as its body alone, so that the sentence checks read its text
and blocks as they read the rest of the document.")

(defun render-blockquote (quote)
  "The body of QUOTE with \"> \" before each line, and \">\" alone on its blank lines."
  (if (not *quote-markers*)
      (render-body (blockquote-parts quote))
      (format nil "~{~:[>~;> ~:*~A~]~^~%~}"
          (mapcar (lambda (line) (and (plusp (length line)) line))
                  (uiop:split-string (render-body (blockquote-parts quote))
                                     :separator '(#\Newline))))))

(defun render-block (block)
  (etypecase block
    (glossary (render-glossary block))
    (blockquote (render-blockquote block))
    (item-list (render-item-list block))
    (code-block (render-code-block block))
    (table (render-table block))))

(defun body-blocks (parts)
  "PARTS grouped into blocks: each run of inline parts, and each block part, in order."
  (let ((blocks '()) (run '()))
    (flet ((close-run ()
             (when run (push (nreverse run) blocks) (setf run '()))))
      (dolist (part parts)
        (if (block-part-p part)
            (progn (close-run) (push part blocks))
            (push part run)))
      (close-run))
    (nreverse blocks)))

(defun render-body-block (block)
  (if (listp block) (render-parts block) (render-block block)))

(defun render-body (parts)
  (format nil "~{~A~^~%~%~}" (mapcar #'render-body-block (body-blocks parts))))

(defun json-string (string stream)
  (write-char #\" stream)
  (loop for char across string
        do (case char
             (#\" (write-string "\\\"" stream))
             (#\\ (write-string "\\\\" stream))
             (#\Newline (write-string "\\n" stream))
             (t (if (< (char-code char) #x20)
                    (format stream "\\u~4,'0X" (char-code char))
                    (write-char char stream)))))
  (write-char #\" stream))

(defun render-facts-json (facts)
  "FACTS as a JSON object with one key per fact, in definition order, ending with a newline."
  (with-output-to-string (out)
    (format out "{")
    (loop for ((name value) . rest) on facts
          do (format out "~%  ")
             (json-string name out)
             (write-string ": " out)
             (if (stringp value)
                 (json-string value out)
                 (progn (write-char #\[ out)
                        (loop for (item . more) on value
                              do (json-string item out)
                                 (when more (write-string ", " out)))
                        (write-char #\] out)))
             (when rest (write-char #\, out)))
    (format out "~%}~%")))

(defun section-chunks (section level)
  (let ((heading (format nil "~v,,,'#A ~A" level "" (section-title section))))
    (cons (if (section-body section)
              (format nil "~A~%~%~A" heading (render-body (section-body section)))
              heading)
          (loop for child in (section-children section)
                append (section-chunks child (1+ level))))))

(defun render-document (document &key (frontmatter (document-frontmatter document))
                                       (path (document-layout-path document)))
  "The Markdown text of DOCUMENT with FRONTMATTER, its links relative to PATH. Blocks are separated
by one blank line, and the text ends with one newline."
  (let ((chunks '())
        (*document-path* path))
    (when frontmatter
      (push (string-right-trim '(#\Newline)
                               (with-output-to-string (out)
                                 (format out "---~%")
                                 (write-frontmatter-entries frontmatter out 0)
                                 (format out "---")))
            chunks))
    (when (document-option document :title)
      (push (format nil "# ~A" (document-option document :title)) chunks))
    (when (document-preamble document)
      (push (render-body (document-preamble document)) chunks))
    (dolist (section (document-sections document))
      (dolist (chunk (section-chunks section 2))
        (push chunk chunks)))
    (format nil "~{~A~^~%~%~}~%" (nreverse chunks))))
