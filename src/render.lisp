(in-package #:prompt-generator)

(defparameter *yaml-reserved-words* '("true" "false" "null" "yes" "no" "on" "off" "~"))

(defun yaml-number-like-p (string)
  (and (some #'digit-char-p string)
       (every (lambda (char) (or (digit-char-p char) (find char ".+-_eE"))) string)))

(defun yaml-plain-safe-p (string)
  "True when STRING reads back as the same string written as a YAML plain scalar. A leading
#\\[ is allowed: Claude Code documents argument hints such as `argument-hint: [message]` unquoted."
  (and (plusp (length string))
       (not (find (char string 0) "{}&*!|>'\"%@`,?:-#"))
       (not (find (char string 0) " "))
       (not (find (char string (1- (length string))) " :"))
       (not (search ": " string))
       (not (search " #" string))
       (not (find #\Newline string))
       (not (yaml-number-like-p string))
       (not (member string *yaml-reserved-words* :test #'string-equal))))

(defun yaml-scalar (value)
  "The YAML text for a frontmatter scalar VALUE."
  (etypecase value
    ((eql :true) "true")
    ((eql :false) "false")
    (integer (format nil "~D" value))
    (string
     (if (yaml-plain-safe-p value)
         value
         (with-output-to-string (out)
           (write-char #\" out)
           (loop for char across value
                 do (when (find char "\\\"") (write-char #\\ out))
                    (write-char char out))
           (write-char #\" out))))))

(defun write-frontmatter-entries (entries stream indent)
  (dolist (entry entries)
    (destructuring-bind (key value) entry
      (if (consp value)
          (progn (format stream "~vA~A:~%" indent "" key)
                 (write-frontmatter-entries value stream (+ indent 2)))
          (format stream "~vA~A: ~A~%" indent "" key (yaml-scalar value))))))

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
        (fact-ref (write-string (render-fact (fact-ref-name part)) out))))))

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
