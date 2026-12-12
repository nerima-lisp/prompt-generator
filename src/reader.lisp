(in-package #:prompt-generator)

(defparameter *document-operators*
  '(("INSTRUCTIONS" . :instructions)
    ("SKILL" . :skill)
    ("REFERENCE" . :reference)
    ("COMMAND" . :command)
    ("AGENT" . :agent)
    ("OUTPUT-STYLE" . :output-style)))

(defun operator-name-p (form name)
  (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) name)))

(defun id-segment-p (string)
  (and (plusp (length string))
       (alphanumericp (char string 0))
       (every (lambda (char) (or (alphanumericp char) (find char "._-"))) string)))

(defun valid-id-p (kind id)
  (if (eq kind :reference)
      (let ((slash (position #\/ id)))
        (and slash
             (id-segment-p (subseq id 0 slash))
             (id-segment-p (subseq id (1+ slash)))))
      (id-segment-p id)))

(defun split-options (path list allowed)
  "Split LIST into a plist of leading keyword options and the remaining body."
  (let ((options '()))
    (loop while (keywordp (first list))
          do (let ((key (pop list)))
               (unless (member key allowed)
                 (source-fail path "unknown option ~S; expected one of ~{~S~^, ~}" key allowed))
               (when (null list)
                 (source-fail path "option ~S has no value" key))
               (when (getf options key)
                 (source-fail path "option ~S is given twice" key))
               (setf (getf options key) (pop list))))
    (values options list)))

(defun parse-ref (path form)
  (destructuring-bind (&optional kind id title &rest extra) (rest form)
    (unless (and (assoc kind *kinds*) (stringp id) (stringp title) (null extra))
      (source-fail path "malformed ref ~S; expected (ref <kind> \"<id>\" \"<section title>\")" form))
    (unless (valid-id-p kind id)
      (source-fail path "ref ~S names an invalid ~(~A~) id" form kind))
    (make-ref kind id title)))

(defun parse-fact-ref (path form)
  (destructuring-bind (&optional name &rest extra) (rest form)
    (unless (and (stringp name) (id-segment-p name) (null extra))
      (source-fail path "malformed fact ~S; expected (fact \"<name>\")" form))
    (make-fact-ref name)))

(defun keyword-set-p (list)
  "True when LIST is a list of distinct keywords."
  (and (listp list) (every #'keywordp list)
       (= (length list) (length (remove-duplicates list)))))

(defun dimension-entries-p (entries)
  "True when ENTRIES is a list of (:dimension :value ...) entries with distinct dimensions, each
with at least one value and no value twice."
  (and (listp entries)
       (every (lambda (entry) (and (consp entry) (rest entry) (keyword-set-p entry))) entries)
       (= (length entries) (length (remove-duplicates entries :key #'first)))))

(defun parse-rule (path form)
  (let ((id (second form)))
    (unless (and (stringp id) (id-segment-p id))
      (source-fail path "rule needs an id string, got ~S" id))
    (multiple-value-bind (options body)
        (split-options path (cddr form) '(:action :when :verdict :overrides))
      (let ((action (getf options :action))
            (conditions (getf options :when))
            (verdict (getf options :verdict))
            (overrides (getf options :overrides)))
        (unless (keywordp action)
          (source-fail path "rule ~S needs :action <keyword>" id))
        (unless (member verdict *verdicts*)
          (source-fail path "rule ~S needs :verdict, one of ~{~S~^, ~}" id *verdicts*))
        (unless (dimension-entries-p conditions)
          (source-fail path "rule ~S: :when needs a list of (:dimension :value ...) entries, each ~
dimension once" id))
        (unless (and (listp overrides)
                     (every (lambda (target) (and (stringp target) (id-segment-p target))) overrides)
                     (= (length overrides) (length (remove-duplicates overrides :test #'string=))))
          (source-fail path "rule ~S: :overrides needs a list of distinct rule ids" id))
        (let ((parts (mapcar (lambda (item)
                               (let ((part (parse-inline path item)))
                                 (when (rule-p part)
                                   (source-fail path "rule ~S is inside a rule" (rule-id part)))
                                 (or part (source-fail path "rule ~S: unexpected body item ~S" id item))))
                             body)))
          (unless parts
            (source-fail path "rule ~S has no text" id))
          (make-rule id action conditions verdict overrides parts))))))

(defun parse-inline (path item)
  (cond ((stringp item) item)
        ((operator-name-p item "REF") (parse-ref path item))
        ((operator-name-p item "FACT") (parse-fact-ref path item))
        ((operator-name-p item "RULE") (parse-rule path item))
        (t nil)))

(defun parse-body (path items)
  "Split ITEMS into inline parts followed by sections. Text after a section would belong to
that section in Markdown, so it is rejected instead of being moved."
  (let ((parts '()) (sections '()))
    (dolist (item items)
      (cond ((operator-name-p item "SECTION")
             (push (parse-section path item) sections))
            (t
             (let ((part (or (parse-inline path item)
                             (source-fail path "unexpected body item ~S" item))))
               (when sections
                 (source-fail path "text ~S follows a section; move it into a section" item))
               (push part parts)))))
    (values (nreverse parts) (nreverse sections))))

(defun parse-section (path form)
  (let ((title (second form)))
    (unless (one-line-text-p title)
      (source-fail path "section ~S needs a one-line title string" form))
    (multiple-value-bind (parts sections) (parse-body path (cddr form))
      (make-section title parts sections))))

(defun frontmatter-key-p (key)
  (and (stringp key) (plusp (length key)) (alpha-char-p (char key 0))
       (every (lambda (char) (or (alphanumericp char) (find char "_-"))) key)))

(defun frontmatter-value-p (value)
  (or (and (stringp value) (notany #'line-break-or-control-p value))
      (member value '(:true :false))
      (integerp value)
      (frontmatter-entries-p value)))

(defun frontmatter-entries-p (entries)
  "True when ENTRIES is a proper list of (\"key\" value) entries with distinct, plain keys."
  (and (consp entries)
       (every (lambda (entry)
                (and (consp entry) (frontmatter-key-p (first entry)) (consp (rest entry))
                     (null (cddr entry)) (frontmatter-value-p (second entry))))
              entries)
       (= (length entries)
          (length (remove-duplicates entries :key #'first :test #'string=)))))

(defun check-option-values (path options)
  (loop for (key value) on options by #'cddr
        do (ecase key
             ((:description :argument-hint :name :title)
              (unless (one-line-text-p value)
                (source-fail path "option ~S needs a non-empty one-line string" key)))
             ((:max-bytes :max-lines)
              (unless (typep value '(integer 1))
                (source-fail path "option ~S needs a positive integer" key)))
             (:frontmatter
              (unless (frontmatter-entries-p value)
                (source-fail path ":frontmatter needs a list of (\"key\" value) entries with distinct keys made of letters, digits, - and _, and one-line strings"))))))

(defun parse-document (path kind form)
  (let ((id (second form)))
    (unless (and (stringp id) (valid-id-p kind id))
      (source-fail path "~(~A~) needs a valid id string, got ~S" kind id))
    (multiple-value-bind (options body) (split-options path (cddr form) (kind-options kind))
      (dolist (key (getf (kind-spec kind) :required))
        (unless (getf options key)
          (source-fail path "~(~A~) ~S is missing the required option ~S" kind id key)))
      (check-option-values path options)
      (multiple-value-bind (preamble sections) (parse-body path body)
        (let* ((document (%make-document :kind kind :id id :options options :preamble preamble
                                         :sections sections :source-path path))
               (keys (mapcar #'first (document-frontmatter document)))
               (repeated (find-if (lambda (key) (> (count key keys :test #'string=) 1)) keys)))
          (when repeated
            (source-fail path ":frontmatter sets ~S, which the document already sets" repeated))
          document)))))

(defun fact-value-p (value)
  (or (and (stringp value) (plusp (length value)))
      (and (consp value) (every (lambda (item) (and (stringp item) (plusp (length item)))) value))))

(defun parse-facts (path facts)
  (unless (listp facts)
    (source-fail path ":facts needs a list of (\"name\" value) entries"))
  (let ((names '()))
    (dolist (entry facts facts)
      (unless (and (consp entry) (stringp (first entry)) (id-segment-p (first entry))
                   (consp (rest entry)) (null (cddr entry)) (fact-value-p (second entry)))
        (source-fail path "fact ~S needs a name and a non-empty string or list of strings" entry))
      (when (member (first entry) names :test #'string=)
        (source-fail path "fact ~S is defined twice" (first entry)))
      (push (first entry) names))))

(defun phrase-p (value)
  (and (stringp value) (notevery (lambda (char) (member char '(#\Space #\Tab #\Newline #\Return))) value)))

(defun parse-project (path form)
  (multiple-value-bind (options body)
      (split-options path (rest form) '(:description-budget :facts :actions :exhaustive :dimensions
                                        :require :forbid))
    (when body
      (source-fail path "project takes only options, got ~S" body))
    (destructuring-bind (&key description-budget facts actions exhaustive dimensions
                           ((:require required)) ((:forbid forbidden)))
        options
      (unless (typep description-budget '(or null (integer 0)))
        (source-fail path ":description-budget needs a non-negative integer"))
      (unless (keyword-set-p actions)
        (source-fail path ":actions needs a list of distinct keywords"))
      (unless (and (listp exhaustive)
                   (every (lambda (scope)
                            (or (and (keywordp scope) (member scope actions))
                                (and (consp scope) (member (first scope) actions)
                                     (dimension-entries-p (rest scope)))))
                          exhaustive))
        (source-fail path ":exhaustive names actions that :actions does not declare, each as :action ~
or (:action (:dimension :value ...) ...)"))
      (unless (dimension-entries-p dimensions)
        (source-fail path ":dimensions needs a list of (:dimension :value ...) entries with distinct ~
names and values"))
      (unless (and (listp required)
                   (every (lambda (entry)
                            (and (consp entry) (assoc (first entry) *kinds*)
                                 (= (length entry) 3)
                                 (stringp (second entry)) (valid-id-p (first entry) (second entry))
                                 (phrase-p (third entry))))
                          required))
        (source-fail path ":require needs a list of (<kind> \"<id>\" \"<phrase>\") entries whose ~
phrase is not blank"))
      (unless (and (listp forbidden) (every #'phrase-p forbidden))
        (source-fail path ":forbid needs a list of strings that are not blank"))
      (make-project :description-budget description-budget
                    :facts (parse-facts path facts)
                    :actions actions
                    :exhaustive (mapcar #'uiop:ensure-list exhaustive)
                    :dimensions dimensions
                    :required-phrases required
                    :forbidden-phrases forbidden
                    :source-path path))))

(defun parse-form (form &optional path)
  "Turn one source FORM into a DOCUMENT or a PROJECT, signaling SOURCE-ERROR on a malformed form."
  (let ((kind (and (consp form) (symbolp (car form))
                   (cdr (assoc (symbol-name (car form)) *document-operators* :test #'string=)))))
    (cond (kind (parse-document path kind form))
          ((operator-name-p form "PROJECT") (parse-project path form))
          (t (source-fail path "expected a document form such as (skill \"<id>\" ...), got ~S"
                          form)))))

(defun proper-tree-p (form)
  "True when every list in FORM is a proper list."
  (or (atom form)
      (do ((tail form (cdr tail)))
          ((atom tail) (null tail))
        (unless (proper-tree-p (car tail))
          (return nil)))))

(defun source-readtable (path)
  "The standard readtable without #= and ##, which would let a source build circular data."
  (let ((readtable (copy-readtable nil)))
    (dolist (char '(#\= #\#) readtable)
      (set-dispatch-macro-character
       #\# char
       (lambda (stream subchar argument)
         (declare (ignore stream argument))
         (source-fail path "#~A is not allowed in a source" subchar))
       readtable))))

(defun read-forms (stream path)
  (with-standard-io-syntax
    (let ((*read-eval* nil)
          (*readtable* (source-readtable path))
          (*package* (find-package '#:prompt-generator.source))
          (eof (gensym)))
      (handler-case
          (loop for form = (read stream nil eof)
                until (eq form eof)
                unless (proper-tree-p form)
                  do (source-fail path "a dotted list is not allowed in a source")
                collect form)
        (reader-error (condition)
          (source-fail path "cannot read source: ~A" condition))
        (end-of-file ()
          (source-fail path "unbalanced parentheses or an unterminated string"))))))

(defun read-source-file (file &optional (label (namestring file)))
  "Read the single form in FILE, labeling errors with LABEL."
  (let ((forms (handler-case (with-open-file (stream file :external-format :utf-8)
                               (read-forms stream label))
                 (source-error (condition) (error condition))
                 (error (condition) (source-fail label "cannot read source: ~A" condition)))))
    (unless (= (length forms) 1)
      (source-fail label "a source file holds exactly one form, found ~D" (length forms)))
    (parse-form (first forms) label)))

(defun source-files (directory)
  (sort (mapcar #'namestring
                (directory (merge-pathnames (make-pathname :directory '(:relative :wild-inferiors)
                                                           :name :wild :type "lisp")
                                            (uiop:ensure-directory-pathname directory))))
        #'string<))

(defun load-sources (directory)
  "Read every .lisp file under DIRECTORY. Returns the documents and the project, or NIL when
no project form exists. Source paths are relative to DIRECTORY."
  (let* ((root (uiop:ensure-directory-pathname (truename directory)))
         (documents '())
         (projects '()))
    (dolist (file (source-files root))
      (let* ((label (enough-namestring file root))
             (item (read-source-file file label)))
        (if (project-p item) (push item projects) (push item documents))))
    (when (rest projects)
      (source-fail (project-source-path (first projects))
                   "a second project form; the first is in ~A"
                   (project-source-path (second projects))))
    (values (nreverse documents) (first projects))))
