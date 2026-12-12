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
           (not (find #\, hint))
           (yaml-plain-safe-p (subseq hint 1 (1- (length hint)))))
      hint
      (yaml-scalar hint)))

(defun write-frontmatter-entries (entries stream indent)
  (dolist (entry entries)
    (destructuring-bind (key value) entry
      (if (consp value)
          (progn (format stream "~vA~A:~%" indent "" key)
                 (write-frontmatter-entries value stream (+ indent 2)))
          (format stream "~vA~A: ~A~%" indent "" key
                  (if (and (zerop indent) (string= key "argument-hint"))
                      (argument-hint-scalar value)
                      (yaml-scalar value)))))))

(defun render-fact (name)
  "A string fact as written; a list fact as code spans separated by commas. An undefined fact
renders as a visible placeholder, which validation reports."
  (let ((entry (assoc name *facts* :test #'string=)))
    (cond ((null entry) (format nil "<undefined fact ~A>" name))
          ((stringp (second entry)) (second entry))
          (t (format nil "~{`~A`~^, ~}" (second entry))))))

(defun render-parts (parts)
  (with-output-to-string (out)
    (dolist (part parts)
      (etypecase part
        (string (write-string part out))
        (ref (format out "\"~A\"" (ref-title part)))
        (fact-ref (write-string (render-fact (fact-ref-name part)) out))
        (rule (write-string (render-parts (rule-body part)) out))))))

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
              (format nil "~A~%~%~A" heading (render-parts (section-body section)))
              heading)
          (loop for child in (section-children section)
                append (section-chunks child (1+ level))))))

(defun render-document (document)
  "The Markdown text of DOCUMENT. Blocks are separated by one blank line, and the text ends with
one newline."
  (let ((chunks '())
        (frontmatter (document-frontmatter document)))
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
      (push (render-parts (document-preamble document)) chunks))
    (dolist (section (document-sections document))
      (dolist (chunk (section-chunks section 2))
        (push chunk chunks)))
    (format nil "~{~A~^~%~%~}~%" (nreverse chunks))))
