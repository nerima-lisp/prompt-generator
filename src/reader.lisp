(in-package #:prompt-generator)

(defparameter *document-operators*
  '(("INSTRUCTIONS" . :instructions)
    ("SKILL" . :skill)
    ("REFERENCE" . :reference)
    ("COMMAND" . :command)
    ("AGENT" . :agent)
    ("OUTPUT-STYLE" . :output-style)
    ("RULE-FILE" . :rule-file)
    ("PAGE" . :page)))

(defun operator-name-p (form name)
  (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) name)))

(defun id-segment-p (string)
  (and (plusp (length string))
       (alphanumericp (char string 0))
       (every (lambda (char) (or (alphanumericp char) (find char "._-"))) string)))

(defun valid-id-p (kind id)
  "True when ID names a document of KIND: a reference id is \"skill/name\", and a page id is a
path of one or more segments separated by /."
  (case kind
    (:reference
     (let ((slash (position #\/ id)))
       (and slash
            (id-segment-p (subseq id 0 slash))
            (id-segment-p (subseq id (1+ slash))))))
    (:page (and (plusp (length id)) (every #'id-segment-p (split-path id))))
    (t (id-segment-p id))))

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
  (with-source-form (form)
    (destructuring-bind (&optional kind id title &rest extra) (rest form)
      (unless (and (assoc kind *kinds*) (stringp id) (stringp title) (null extra))
        (source-fail path "malformed ref ~S; expected (ref <kind> \"<id>\" \"<section title>\")" form))
      (unless (valid-id-p kind id)
        (source-fail path "ref ~S names an invalid ~(~A~) id" form kind))
      (make-ref kind id title))))

(defun parse-fact-ref (path form)
  (with-source-form (form)
    (destructuring-bind (&optional name &rest extra) (rest form)
      (unless (and (stringp name) (id-segment-p name) (null extra))
        (source-fail path "malformed fact ~S; expected (fact \"<name>\")" form))
      (make-fact-ref name))))

(defun principle-name-p (name)
  "True for a one-line name that can stand as the text of a Markdown link."
  (and (one-line-text-p name) (not (find-if (lambda (char) (find char "[]")) name))))

(defun parse-principle-ref (path form)
  (with-source-form (form)
    (destructuring-bind (&optional name &rest extra) (rest form)
      (unless (and (principle-name-p name) (null extra))
        (source-fail path "malformed principle ~S; expected (principle \"<name>\")" form))
      (make-principle-ref name))))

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
  (with-source-form (form)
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
            (make-rule id action conditions verdict overrides parts)))))))

(defun parse-inline (path item)
  (cond ((stringp item) item)
        ((operator-name-p item "REF") (parse-ref path item))
        ((operator-name-p item "FACT") (parse-fact-ref path item))
        ((operator-name-p item "PRINCIPLE") (parse-principle-ref path item))
        ((operator-name-p item "RULE") (parse-rule path item))
        ((operator-name-p item "LINK") (parse-link path item))
        ((operator-name-p item "LABEL") (parse-label-use path item))
        ((operator-name-p item "LABELS") (parse-label-list path item))
        ((operator-name-p item "ARGUMENT") (parse-argument path item))
        ((operator-name-p item "VARIABLE") (parse-variable path item))
        ((operator-name-p item "SHELL") (parse-shell path item))
        ((operator-name-p item "IMPORT") (parse-import path item))
        ((operator-name-p item "USE") (parse-use path item))
        (t nil)))

(defvar *field-use-marker* (make-symbol "FIELD")
  "Ends the (use ...) forms that a :refs field value expands into; no source can write it.")

(defun parse-use (path form)
  (with-source-form (form)
    (destructuring-bind (&optional template id &rest extra) (rest form)
      (let ((field (equal extra (list *field-use-marker*))))
        (unless (and (stringp template) (id-segment-p template) (stringp id) (id-segment-p id)
                     (or (null extra) field))
          (source-fail path "malformed use ~S; expected (use \"<template>\" \"<id>\")" form))
        (make-use-ref template id field)))))

(defun parse-label-use (path form)
  (with-source-form (form)
    (destructuring-bind (&optional set text &rest extra) (rest form)
      (unless (and (one-line-text-p set) (one-line-text-p text) (null extra))
        (source-fail path "malformed label ~S; expected (label \"<label set>\" \"<label>\")" form))
      (make-label-use set text))))

(defun parse-label-list (path form)
  (with-source-form (form)
    (destructuring-bind (&optional set &rest extra) (rest form)
      (unless (and (one-line-text-p set) (null extra))
        (source-fail path "malformed labels ~S; expected (labels \"<label set>\")" form))
      (make-label-list set))))

(defun parse-glossary (path form)
  (with-source-form (form)
    (destructuring-bind (&optional set &rest extra) (rest form)
      (unless (and (one-line-text-p set) (null extra))
        (source-fail path "malformed glossary ~S; expected (glossary \"<label set>\")" form))
      (make-glossary set))))

(defun parse-argument (path form)
  (with-source-form (form)
    (destructuring-bind (&optional value &rest extra) (rest form)
      (unless (and (null extra)
                   (or (null value) (typep value '(integer 0))
                       (and (stringp value) (argument-name-p value))))
        (source-fail path "malformed argument ~S; expected (argument), (argument <index>), or ~
(argument \"<declared name>\")" form))
      (make-substitution :argument value))))

(defun parse-variable (path form)
  (with-source-form (form)
    (destructuring-bind (&optional name &rest extra) (rest form)
      (unless (and (member name *skill-variables* :test #'equal) (null extra))
        (source-fail path "variable ~S needs one of ~{~S~^, ~}" form *skill-variables*))
      (make-substitution :variable name))))

(defun parse-shell (path form)
  (with-source-form (form)
    (destructuring-bind (&optional command &rest extra) (rest form)
      (unless (and (one-line-text-p command) (not (find #\` command)) (null extra))
        (source-fail path "shell ~S needs one command on one line without backticks" form))
      (make-substitution :shell command))))

(defun parse-import (path form)
  (with-source-form (form)
    (destructuring-bind (&optional target &rest extra) (rest form)
      (unless (and (one-line-text-p target) (null extra)
                   (notany (lambda (char) (find char "\"'`\\")) target))
        (source-fail path "import ~S needs one path on one line without quotes, backticks, or ~
backslashes" form))
      (make-substitution :import target))))

(defun parse-shell-block (path form)
  (with-source-form (form)
    (destructuring-bind (&optional text &rest extra) (rest form)
      (unless (and (stringp text) (plusp (length text)) (null extra)
                   (< (longest-backtick-run text) 3))
        (source-fail path "shell-block ~S needs one non-empty string without a run of three ~
backticks" form))
      (make-code-block "!" text))))

(defun parse-inline-parts (path items context)
  "Parse ITEMS as inline parts, rejecting anything else with a message naming CONTEXT."
  (mapcar (lambda (item) (with-source-error-form (item) (or (parse-inline path item) (source-fail path "~A: expected text or an inline form, got ~S" context item))))
          items))

(defun url-p (string path)
  (let ((start (and (stringp string)
                    (cond ((uiop:string-prefix-p "https://" string) 8)
                          ((uiop:string-prefix-p "http://" string) 7)))))
    (when start
      (when (or (= start (length string)) (find (char string start) "/?#"))
        (source-fail path "URL ~S has an empty authority" string))
      (loop with depth = 0
            for i from start below (length string)
            for char = (char string i)
            do (cond ((or (line-break-or-control-p char) (find char " <>\\")) (return nil))
                     ((char= char #\() (incf depth))
                     ((char= char #\))
                      (when (minusp (decf depth))
                        (source-fail path "URL ~S closes a parenthesis before it opens" string))))
            finally (return (zerop depth))))))

(defun parse-link (path form)
  "A link to a URL, to (<kind> \"<id>\"), or to (:page \"<id>\" \"<section title>\"). A link to a page
may leave out its text."
  (with-source-form (form)
    (let* ((target (second form))
           (section (and (consp target) (eq (first target) :page) (third target)))
           (page-p (and (consp target) (eq (first target) :page)))
           (target (cond ((url-p target path) target)
                         ((and (consp target) (assoc (first target) *kinds*)
                               (stringp (second target))
                               (or (null (cddr target))
                                   (and page-p (one-line-text-p section) (null (cdddr target))))
                               (valid-id-p (first target) (second target)))
                          (cons (first target) (second target)))
                         (t (source-fail path "link ~S needs an http(s) URL, (<kind> \"<id>\"), or ~
(:page \"<id>\" \"<section title>\") as its target" target))))
           (parts (parse-inline-parts path (cddr form) "link text")))
      (when (or (and (null parts) (not page-p))
                (some (lambda (part) (or (rule-p part) (link-p part) (substitution-p part)))
                      parts))
        (source-fail path "link ~S needs text without rules, links, or substitutions inside" form))
      (when (some #'use-ref-p parts)
        (source-fail path "link ~S holds a use, which is a link itself; Markdown does not nest links"
                     form))
      (make-link target parts section))))

(defun parse-cell (path item)
  (with-source-form (item)
    (if (operator-name-p item "CELL")
        (parse-inline-parts path (rest item) "table cell")
        (list (or (parse-inline path item)
                  (source-fail path "table cell ~S must be text, an inline form, or (cell ...)" item))))))

(defun parse-table (path form)
  (with-source-form (form)
    (multiple-value-bind (options rows) (split-options path (rest form) '(:columns))
      (let ((columns (getf options :columns)))
        (unless (consp columns)
          (source-fail path "table needs :columns, a list of header cells"))
        (let ((columns (mapcar (lambda (cell) (parse-cell path cell)) columns)))
          (make-table columns
                      (mapcar (lambda (row)
                                (with-source-form (row)
                                  (unless (operator-name-p row "ROW")
                                    (source-fail path "table row ~S must be (row cell ...)" row))
                                  (let ((cells (mapcar (lambda (cell) (parse-cell path cell)) (rest row))))
                                    (unless (= (length cells) (length columns))
                                      (source-fail path "table row ~S has ~D cells for ~D columns"
                                                   row (length cells) (length columns)))
                                    cells)))
                              rows)))))))

(defun language-p (value)
  (and (stringp value) (plusp (length value))
       (every (lambda (char) (and (< (char-code char) 128) (or (alphanumericp char) (find char "+-._#"))))
              value)))

(defun parse-code-block (path form)
  (with-source-form (form)
    (multiple-value-bind (options body) (split-options path (rest form) '(:language))
      (let ((language (getf options :language)))
        (unless (or (null language) (language-p language))
          (source-fail path "code block language ~S must be one word of letters, digits, and +-._#"
                       language))
        (unless (and (= (length body) 1) (stringp (first body)) (plusp (length (first body))))
          (source-fail path "code block needs one non-empty string, got ~S" body))
        (make-code-block language (first body))))))

(defun parse-list-item (path item)
  "A bare inline part is an item of its own; (item part ... block ...) holds several parts and
nested blocks."
  (with-source-form (item)
    (if (operator-name-p item "ITEM")
        (multiple-value-bind (parts sections) (parse-body path (rest item))
          (when sections
            (source-fail path "list item ~S cannot hold a section" item))
          (when (some #'blockquote-p parts)
            (source-fail path "list item ~S cannot hold a blockquote" item))
          (let ((inline (remove-if #'block-part-p parts))
                (blocks (remove-if-not #'block-part-p parts)))
            (unless inline
              (source-fail path "list item ~S needs text before its blocks" item))
            (unless (equal parts (append inline blocks))
              (source-fail path "list item ~S has text after a block" item))
            (loop for previous = :text then block
                  for block in blocks
                  do (when (and (item-list-p block) (item-list-ordered block)
                                (/= (item-list-start block) 1)
                                (or (eq previous :text) (list-kind previous)))
                       (source-fail path "list item ~S has an ol that does not start at 1 after text or a ~
list; Markdown reads it as text of the line above" item))
                     (when (and (tabular-p block) (or (tabular-p previous) (list-kind previous)))
                       (source-fail path "list item ~S has a table directly after a ~:[list~;table~], which ~
Markdown would join without a blank line between them" item (tabular-p previous))))
            (make-list-item inline blocks)))
        (make-list-item (list (or (parse-inline path item)
                                  (source-fail path "list item ~S must be text, an inline form, or ~
(item ...)" item)))
                        '()))))

(defun parse-item-list (path form ordered)
  (with-source-form (form)
    (multiple-value-bind (options items)
        (split-options path (rest form) (if ordered '(:start) '()))
      (let ((start (getf options :start 1)))
        (unless items
          (source-fail path "~:[ul~;ol~] needs at least one item" ordered))
        (unless (typep start `(integer 0 ,(- 1000000000 (length items))))
          (source-fail path ":start ~S needs a non-negative integer that keeps every number within ~
9 digits" start))
        (make-item-list ordered start (mapcar (lambda (item) (parse-list-item path item)) items))))))

(defun parse-block (path item)
  (cond ((operator-name-p item "UL") (parse-item-list path item nil))
        ((operator-name-p item "OL") (parse-item-list path item t))
        ((operator-name-p item "CODE-BLOCK") (parse-code-block path item))
        ((operator-name-p item "SHELL-BLOCK") (parse-shell-block path item))
        ((operator-name-p item "TABLE") (parse-table path item))
        ((operator-name-p item "GLOSSARY") (parse-glossary path item))
        ((operator-name-p item "BLOCKQUOTE") (parse-blockquote path item))
        ((operator-name-p item "INDEX") (parse-index path item))
        (t nil)))

(defvar *templates* '()
  "The project's templates while its sources are parsed.")

(defun find-template (name)
  (find name *templates* :key #'template-name :test #'string-equal))

(defun parse-index (path form)
  "(index \"<template>\" :columns ((<key> \"<header>\") ...) :where ((<field> \"<value>\") ...))"
  (with-source-form (form)
    (let ((name (second form)))
      (unless (and (stringp name) (id-segment-p name))
        (source-fail path "index needs a template name, got ~S" name))
      (multiple-value-bind (options extra) (split-options path (cddr form) '(:columns :where))
        (destructuring-bind (&key columns where) options
          (unless (and (null extra) (consp columns)
                       (every (lambda (column)
                                (and (consp column) (keywordp (first column))
                                     (consp (rest column)) (one-line-text-p (second column))
                                     (null (cddr column))))
                              columns)
                       (member (first (first columns)) '(:id :title)))
            (source-fail path "(index ~S) needs :columns, a list of (<key> \"<header>\") entries whose ~
first key is :id or :title" name))
          (unless (and (listp where)
                       (every (lambda (condition)
                                (and (consp condition) (keywordp (first condition))
                                     (consp (rest condition)) (stringp (second condition))
                                     (null (cddr condition))))
                              where))
            (source-fail path "(index ~S) needs :where as a list of (<field> \"<value>\") entries" name))
          (let ((template (find-template name)))
            (when template
              (dolist (column columns)
                (unless (or (member (first column) '(:id :title))
                            (find (first column) (template-fields template) :key #'field-key))
                  (with-source-error-form (column)
                    (source-fail path "(index ~S) has column ~S, which is not :id, :title, or a field of ~
the template" name (first column)))))
              (loop for (key value) in where
                    for field = (find key (template-fields template) :key #'field-key)
                    do (with-source-error-form (value)
                         (unless (and field (member (field-value-type field) '(:text :list)))
                           (source-fail path "(index ~S) :where names ~S, which is not a :text or :list ~
field of the template" name key))
                         (when (and (field-one-of field)
                                    (not (member value (field-one-of field) :test #'string=)))
                           (source-fail path "(index ~S) :where ~S has ~S; expected one of ~{~S~^, ~}"
                                        name key value (field-one-of field))))))
            (make-index (or template name) columns where)))))))

(defun parse-blockquote (path form)
  "A block quote holds text and blocks, but no section, which would end the quote, and no other
block quote."
  (with-source-form (form)
    (multiple-value-bind (parts sections) (parse-body path (rest form))
      (when sections
        (source-fail path "blockquote ~S cannot hold a section" form))
      (unless parts
        (source-fail path "blockquote needs text or a block"))
      (when (some #'blockquote-p parts)
        (source-fail path "blockquote ~S cannot hold another blockquote" form))
      (make-blockquote parts))))

(defun same-kind-lists-p (a b)
  (and (list-kind a) (eq (list-kind a) (list-kind b))))

(defun section-template-of (item)
  "The section template that ITEM uses, or NIL."
  (and (consp item) (symbolp (car item))
       (let ((template (find-template (symbol-name (car item)))))
         (and template (eq (template-kind template) :section) template))))

(defun parse-body (path items)
  "Split ITEMS into parts followed by sections. Text after a section would belong to that
section in Markdown, so it is rejected instead of being moved."
  (let ((parts '()) (sections '()))
    (dolist (item items)
      (with-source-error-form (item)
        (cond ((operator-name-p item "SECTION")
               (push (parse-section path item) sections))
              ((section-template-of item)
               (push (expand-section-use path item (section-template-of item)) sections))
              (t
               (let ((part (or (parse-block path item)
                               (parse-inline path item)
                               (source-fail path "unexpected body item ~S" item))))
                 (when sections
                   (source-fail path "text ~S follows a section; move it into a section" item))
                 (when (and parts (same-kind-lists-p (first parts) part))
                   (source-fail path "~S directly follows a list of the same kind, and Markdown ~
would join the two; merge them or put text between them" item))
                 (push part parts))))))
    (values (nreverse parts) (nreverse sections))))

(defun parse-section (path form)
  (with-source-form (form)
    (let ((title (second form)))
      (unless (one-line-text-p title)
        (source-fail path "section ~S needs a one-line title string" form))
      (multiple-value-bind (parts sections) (parse-body path (cddr form))
        (make-section title parts sections)))))

(defun agent-name-error (name)
  "Why Claude Code would skip an agent named NAME, or NIL."
  (cond ((> (length name) 256) "is longer than 256 characters")
        ((find #\: name) "contains \":\", which Claude Code reserves for plugin agents")
        ((char= (char name 0) #\-) "starts with \"-\"")))

(defun check-option-values (path kind options)
  (loop for (key value) on options by #'cddr
        do (with-source-form (value)
              (ecase key
               ((:description :argument-hint :name :title)
                (unless (one-line-text-p value)
                  (source-fail path "option ~S needs a non-empty one-line string" key))
                (when (eq key :name)
                  (let ((error (agent-name-error value)))
                    (when error (source-fail path "agent name ~S ~A" value error)))))
               ((:max-bytes :max-lines)
                (unless (typep value '(integer 1))
                  (source-fail path "option ~S needs a positive integer" key)))
               (:targets
                (unless (and (consp value) (every #'stringp value)
                             (= (length value) (length (remove-duplicates value :test #'string=))))
                  (source-fail path ":targets needs a list of distinct target names")))
               ((:frontmatter :claude-code :codex :pi)
                (unless (map-value-p value)
                  (source-fail path "~(~S~) needs a list of (\"key\" value) entries with distinct ~
keys made of letters, digits, - and _; a value is a one-line string, :true, :false, an integer, a ~
list of entries, or a list of those values" key))
                (let ((errors (block-field-errors key kind value)))
                  (when errors (source-fail path "~{~A~^; ~}" errors))))))))

(defun parse-document (path kind form &key template fields)
  (with-source-form (form)
    (let ((id (second form)))
      (unless (and (stringp id) (valid-id-p kind id))
        (source-fail path "~(~A~) needs a valid id string, got ~S" kind id))
      (multiple-value-bind (options body) (split-options path (cddr form) (kind-options kind))
        (dolist (key (getf (kind-spec kind) :required))
          (unless (getf options key)
            (source-fail path "~(~A~) ~S is missing the required option ~S" kind id key)))
        (check-option-values path kind options)
        (multiple-value-bind (preamble sections) (parse-body path body)
          (let* ((document (%make-document :kind kind :id id :options options :preamble preamble
                                           :sections sections :source-path path
                                           :template template :fields fields))
                 (keys (mapcar #'first (document-frontmatter document)))
                 (repeated (find-if (lambda (key) (> (count key keys :test #'string=) 1)) keys)))
            (when repeated
              (source-fail path "the frontmatter sets ~S twice" repeated))
            (let ((errors (frontmatter-relation-errors document)))
              (when errors (source-fail path "~{~A~^; ~}" errors)))
            document))))))

(defun fact-value-p (value)
  (or (and (stringp value) (plusp (length value)))
      (and (consp value) (every (lambda (item) (and (stringp item) (plusp (length item)))) value))))

(defun parse-facts (path facts)
  (unless (listp facts)
    (source-fail path ":facts needs a list of (\"name\" value) entries"))
  (let ((names '()))
    (dolist (entry facts facts)
      (with-source-error-form (entry)
        (unless (and (consp entry) (stringp (first entry)) (id-segment-p (first entry))
                     (consp (rest entry)) (null (cddr entry)) (fact-value-p (second entry)))
          (source-fail path "fact ~S needs a name and a non-empty string or list of strings" entry))
        (when (member (first entry) names :test #'string=)
          (source-fail path "fact ~S is defined twice" (first entry)))
        (push (first entry) names)))))

;;; Fact options. Relations compare the single number in a fact's value, so a unit after the
;;; number, as in "400 mm", does not change the comparison.

(defparameter *relation-operators* '("<" "<=" "=" "/=" ">" ">="))

(defun source-text (form)
  "FORM printed as a source writes it, without package prefixes."
  (with-standard-io-syntax
    (let ((*package* (find-package '#:prompt-generator.source)))
      (prin1-to-string form))))

(defun exception-entries-p (except)
  "True when EXCEPT is a list of (<kind> \"<id>\" \"<reason>\") entries, each document once."
  (and (listp except)
       (every (lambda (exception)
                (and (consp exception) (= (length exception) 3)
                     (assoc (first exception) *kinds*)
                     (stringp (second exception))
                     (valid-id-p (first exception) (second exception))
                     (reason-p (third exception))))
              except)
       (let ((documents (mapcar (lambda (exception) (subseq exception 0 2)) except)))
         (= (length documents) (length (remove-duplicates documents :test #'equal))))))

(defun parse-guarded-facts (path guarded facts)
  "The guarded fact names, :ALL, or NIL, and a list of (name exception ...) entries for the
entries written (\"name\" :except ((<kind> \"<id>\" \"<reason>\") ...))."
  (cond ((member guarded '(nil :all)) (values guarded '()))
        ((not (and (listp guarded)
                   (every (lambda (entry) (or (stringp entry) (and (consp entry) (stringp (first entry)))))
                          guarded)))
         (source-fail path ":guarded-facts needs :all or a list of fact names"))
        (t (let ((names (mapcar (lambda (entry) (if (consp entry) (first entry) entry)) guarded))
                 (exceptions '()))
             (dolist (entry guarded)
               (with-source-error-form (entry)
                 (let ((name (if (consp entry) (first entry) entry)))
                   (unless (assoc name facts :test #'string=)
                     (source-fail path ":guarded-facts names fact ~S, which :facts does not define" name))
                   (when (> (count name names :test #'string=) 1)
                     (source-fail path ":guarded-facts names fact ~S twice" name))
                   (when (consp entry)
                     (multiple-value-bind (options extra) (split-options path (rest entry) '(:except))
                       (let ((except (getf options :except)))
                         (unless (and (null extra) except (exception-entries-p except))
                           (source-fail path ":guarded-facts entry ~S: :except needs a list of (<kind> ~
\"<id>\" \"<reason>\") entries, each document once, whose reason is one line and not blank" name))
                         (push (cons name except) exceptions)))))))
             (values names (nreverse exceptions))))))

(defun parse-fact-relations (path relations)
  (unless (listp relations)
    (source-fail path ":fact-relations needs a list of (<operator> <fact or number> <fact or number>) entries"))
  (dolist (relation relations relations)
    (with-source-error-form (relation)
      (unless (and (consp relation) (= (length relation) 3) (symbolp (first relation))
                   (member (symbol-name (first relation)) *relation-operators* :test #'string=)
                   (every (lambda (operand) (or (stringp operand) (realp operand))) (rest relation)))
        (source-fail path "fact relation ~A needs one of ~{~A~^ ~} and two operands, each a fact name or ~
a number" (source-text relation) *relation-operators*)))))

(defun parse-principles (path principles)
  (unless (listp principles)
    (source-fail path ":principles needs a list of (\"name\" \"https://...\") entries"))
  (let ((names '()))
    (dolist (entry principles principles)
      (with-source-error-form (entry)
        (unless (and (consp entry) (principle-name-p (first entry))
                     (consp (rest entry)) (null (cddr entry)) (url-p (second entry) path))
          (source-fail path "principle ~S needs a one-line name without brackets and an http(s) URL of ~
its source" entry))
        (when (member (first entry) names :test #'string-equal)
          (source-fail path "principle ~S is declared twice; names are compared ignoring case"
                       (first entry)))
        (push (first entry) names)))))

(defun phrase-p (value)
  (and (stringp value) (notevery (lambda (char) (member char '(#\Space #\Tab #\Newline #\Return))) value)))

(defun parse-label-sets (path entries)
  (unless (listp entries)
    (source-fail path ":label-sets needs a list of (\"name\" (\"label\" ...) ...) entries"))
  (let ((sets (mapcar (lambda (entry) (parse-label-set path entry)) entries)))
    (loop for (set . rest) on sets
          when (find (label-set-name set) rest :key #'label-set-name :test #'string=)
            do (source-fail path "label set ~S is declared twice" (label-set-name set)))
    sets))

(defun parse-label-set (path entry)
  "(\"name\" (\"label\" ...) :definitions ((\"label\" \"definition\") ...) :avoid ((\"alias\" \"reason\") ...))"
  (with-source-form (entry)
    (destructuring-bind (&optional name labels &rest options) (uiop:ensure-list entry)
      (unless (and (one-line-text-p name) (consp labels) (every #'one-line-text-p labels))
        (source-fail path "label set ~S needs a one-line name and a list of one-line labels, as in ~
(\"name\" (\"label\" ...) :definitions ((\"label\" \"definition\") ...) :avoid ((\"alias\" \"reason\") ~
...))" entry))
      (when (/= (length labels) (length (remove-duplicates labels :test #'string-equal)))
        (source-fail path "label set ~S has a label twice; labels are compared ignoring case" name))
      (multiple-value-bind (options extra) (split-options path options '(:definitions :avoid))
        (destructuring-bind (&key definitions avoid) options
          (unless (and (null extra) (listp definitions)
                       (every (lambda (definition)
                                (and (consp definition) (= (length definition) 2)
                                     (member (first definition) labels :test #'string=)
                                     (reason-p (second definition))))
                              definitions))
            (source-fail path "label set ~S: :definitions needs (\"label\" \"definition\") entries for ~
its labels, each definition one line" name))
          (when definitions
            (let ((missing (remove-if (lambda (label) (assoc label definitions :test #'string=))
                                      labels)))
              (when missing
                (source-fail path "label set ~S has no definition for ~{~S~^, ~}" name missing)))
            (when (/= (length definitions) (length (remove-duplicates definitions :key #'first
                                                                                  :test #'string=)))
              (source-fail path "label set ~S defines a label twice" name)))
          (unless (and (listp avoid)
                       (every (lambda (alias)
                                (and (consp alias) (= (length alias) 2)
                                     (one-line-text-p (first alias)) (reason-p (second alias))
                                     (not (member (first alias) labels :test #'string-equal))))
                              avoid))
            (source-fail path "label set ~S: :avoid needs (\"alias\" \"reason\") entries whose alias is ~
not one of its labels" name))
          (make-label-set name labels definitions avoid))))))

(defun reason-p (value)
  (and (one-line-text-p value) (phrase-p value)))

(defun parse-forbidden-phrase (path entry)
  "A :forbid entry: a phrase, or (\"phrase\" :reason \"...\" :except ((kind \"id\" \"reason\") ...))."
  (with-source-form (entry)
    (if (stringp entry)
        (if (phrase-p entry)
            (make-forbidden-phrase entry)
            (source-fail path ":forbid needs phrases that are not blank"))
        (let ((phrase (and (consp entry) (first entry))))
          (unless (phrase-p phrase)
            (source-fail path ":forbid entry ~S needs a phrase that is not blank, as in (\"phrase\" ~
:reason \"...\" :except ((<kind> \"<id>\" \"<reason>\") ...))" entry))
          (multiple-value-bind (options extra) (split-options path (rest entry) '(:reason :except))
            (destructuring-bind (&key reason except) options
              (unless (and (null extra) (reason-p reason))
                (source-fail path ":forbid entry ~S needs :reason, a one-line string that is not blank"
                             phrase))
              (unless (and (listp except)
                           (every (lambda (exception)
                                    (and (consp exception) (= (length exception) 3)
                                         (assoc (first exception) *kinds*)
                                         (stringp (second exception))
                                         (valid-id-p (first exception) (second exception))
                                         (reason-p (third exception))))
                                  except))
                (source-fail path ":forbid entry ~S: :except needs a list of (<kind> \"<id>\" ~
\"<reason>\") entries whose reason is one line and not blank" phrase))
              (let ((documents (mapcar (lambda (exception) (subseq exception 0 2)) except)))
                (when (/= (length documents) (length (remove-duplicates documents :test #'equal)))
                  (source-fail path ":forbid entry ~S excepts a document twice" phrase)))
              (make-forbidden-phrase phrase reason except)))))))

(defun subject-p (subject)
  (and (consp subject) (member (first subject) *subjects*)
       (every #'stringp (rest subject))
       (case (first subject)
         (:frontmatter (and (rest subject) (every #'frontmatter-key-p (rest subject))))
         (:section (and (= (length subject) 2) (one-line-text-p (second subject))))
         (:section-order (and (cddr subject) (every #'one-line-text-p (rest subject))
                              (= (length (rest subject))
                                 (length (remove-duplicates (rest subject) :test #'string=)))))
         (:preamble (null (rest subject)))
         (:documents (rest subject)))))

(defun parse-constraint (path form)
  (with-source-form (form)
    (let ((id (second form)))
      (unless (and (operator-name-p form "CONSTRAINT") (stringp id) (id-segment-p id))
        (source-fail path "~S is not (constraint \"<id>\" :kinds ... :verdict ... :subject ... \"<reason>\")"
                     form))
      (multiple-value-bind (options body)
          (split-options path (cddr form) '(:kinds :ids :verdict :subject :values))
        (destructuring-bind (&key kinds ids verdict subject values) options
          (unless (and (consp kinds) (keyword-set-p kinds)
                       (every (lambda (kind) (assoc kind *kinds*)) kinds))
            (source-fail path "constraint ~S needs :kinds, a list of document kinds such as :skill" id))
          (unless (and (listp ids)
                       (every (lambda (value)
                                (and (stringp value)
                                     (some (lambda (kind) (valid-id-p kind value)) kinds)))
                              ids))
            (source-fail path "constraint ~S: :ids needs a list of ids of its kinds' documents" id))
          (unless (member verdict '(:require :forbid))
            (source-fail path "constraint ~S needs :verdict :require or :forbid" id))
          (unless (subject-p subject)
            (source-fail path "constraint ~S needs :subject, one of (:frontmatter \"key\" ...), ~
(:section \"title\"), (:section-order \"title\" \"title\" ...), (:preamble), or ~
(:documents \"id\" ...)" id))
          (unless (and (listp values) (every #'frontmatter-value-p values))
            (source-fail path "constraint ~S: :values needs a list of frontmatter values" id))
          (unless (and (= (length body) 1) (phrase-p (first body)))
            (source-fail path "constraint ~S needs one string that gives its reason" id))
          (make-constraint id kinds ids verdict subject values (first body)))))))

(defun parse-target (path form)
  (with-source-form (form)
    (destructuring-bind (&optional format name &rest options) (uiop:ensure-list form)
      (unless (and (assoc format *formats*) (stringp name) (id-segment-p name)
                   (or (null options)
                       (and (eq (first options) :output-style) (= (length options) 2)
                            (stringp (second options)) (id-segment-p (second options)))))
        (source-fail path "target ~S is not (<format> \"<name>\" [:output-style \"<id>\"]), where ~
format is one of ~{~S~^, ~}" form (mapcar #'first *formats*)))
      (when (and options (eq format :claude-code))
        (source-fail path "target ~S: Claude Code reads output styles itself, so :output-style ~
applies only to the other formats" name))
      (make-target format name (second options)))))

(defun parse-project (path form)
  (with-source-form (form)
    (multiple-value-bind (options body)
        (split-options path (rest form) '(:description-budget :facts :actions :exhaustive :dimensions
                                          :require :forbid :constraints :exhaustive-kinds :targets
                                          :principles :unique-sentence-words :max-sentence-words
                                          :similar-sentence-percent :similar-sentence-chars
                                          :shared-phrase-words :shared-phrase-chars :label-sets
                                          :guarded-facts :fact-relations :unique-sentence-chars
                                          :label-list-separator))
      (when body
        (source-fail path "project takes only options, got ~S" body))
      (destructuring-bind (&key description-budget facts actions exhaustive dimensions
                             ((:require required)) ((:forbid forbidden)) constraints exhaustive-kinds
                             targets principles unique-sentence-words max-sentence-words
                             similar-sentence-percent similar-sentence-chars shared-phrase-words
                             shared-phrase-chars label-sets guarded-facts
                             fact-relations unique-sentence-chars label-list-separator)
          options
        (with-source-error-form (description-budget)
          (unless (typep description-budget '(or null (integer 0)))
            (source-fail path ":description-budget needs a non-negative integer")))
        (with-source-error-form (unique-sentence-words)
          (unless (typep unique-sentence-words '(or null (integer 1)))
            (source-fail path ":unique-sentence-words needs a positive integer")))
        (with-source-error-form (unique-sentence-chars)
          (unless (typep unique-sentence-chars '(or null (integer 1)))
            (source-fail path ":unique-sentence-chars needs a positive integer")))
        (with-source-error-form (label-list-separator)
          (unless (or (null label-list-separator) (one-line-text-p label-list-separator))
            (source-fail path ":label-list-separator needs a non-empty one-line string")))
        (with-source-error-form (max-sentence-words)
          (unless (typep max-sentence-words '(or null (integer 1)))
            (source-fail path ":max-sentence-words needs a positive integer")))
        (with-source-error-form (similar-sentence-percent)
          (unless (typep similar-sentence-percent '(or null (integer 1 99)))
            (source-fail path ":similar-sentence-percent needs an integer from 1 to 99")))
        (with-source-error-form (similar-sentence-percent)
          (when (and similar-sentence-percent (null unique-sentence-words) (null similar-sentence-chars))
            (source-fail path ":similar-sentence-percent needs :unique-sentence-words or :similar-sentence-chars")))
        (with-source-error-form (similar-sentence-chars)
          (unless (or (not (loop for key in options by #'cddr thereis (eq key :similar-sentence-chars)))
                      (typep similar-sentence-chars '(integer 1)))
            (source-fail path ":similar-sentence-chars needs a positive integer")))
        (with-source-error-form (shared-phrase-words)
          (unless (typep shared-phrase-words '(or null (integer 4)))
            (source-fail path ":shared-phrase-words needs an integer of at least 4")))
        (with-source-error-form (shared-phrase-chars)
          (unless (or (not (loop for key in options by #'cddr thereis (eq key :shared-phrase-chars)))
                      (typep shared-phrase-chars '(integer 4)))
            (source-fail path ":shared-phrase-chars needs an integer of at least 4")))
        (with-source-error-form (actions) (unless (keyword-set-p actions) (source-fail path ":actions needs a list of distinct keywords")))
        (let* ((valid-scope (lambda (scope)
                              (or (and (keywordp scope) (member scope actions))
                                  (and (consp scope) (member (first scope) actions)
                                       (dimension-entries-p (rest scope))))))
               (bad (and (listp exhaustive) (find-if-not valid-scope exhaustive))))
          (unless (and (listp exhaustive) (every valid-scope exhaustive))
            (with-source-error-form ((if (or (consp bad) (stringp bad)) bad exhaustive))
              (source-fail path ":exhaustive names actions that :actions does not declare, each as :action or (:action (:dimension :value ...) ...)"))))
        (with-source-error-form (dimensions)
          (unless (dimension-entries-p dimensions)
            (source-fail path ":dimensions needs a list of (:dimension :value ...) entries with distinct names and values")))
        (let* ((valid-entry (lambda (entry)
                              (and (consp entry) (assoc (first entry) *kinds*)
                                   (= (length entry) 3) (stringp (second entry))
                                   (valid-id-p (first entry) (second entry))
                                   (phrase-p (third entry)))))
               (bad (and (listp required) (find-if-not valid-entry required))))
          (unless (and (listp required) (every valid-entry required))
            (with-source-error-form ((or (and (consp bad) (= (length bad) 3)
                                               (assoc (first bad) *kinds*)
                                               (stringp (second bad))
                                               (valid-id-p (first bad) (second bad))
                                               (stringp (third bad))
                                               (not (phrase-p (third bad)))
                                               (third bad))
                                          (and (or (consp bad) (stringp bad)) bad) required))
              (source-fail path ":require needs a list of (<kind> \"<id>\" \"<phrase>\") entries whose phrase is not blank"))))
        (with-source-error-form (forbidden) (unless (listp forbidden) (source-fail path ":forbid needs a list of phrases")))
        (with-source-error-form (constraints) (unless (listp constraints) (source-fail path ":constraints needs a list of (constraint ...) forms")))
        (with-source-error-form (exhaustive-kinds)
          (unless (and (keyword-set-p exhaustive-kinds)
                       (every (lambda (kind) (assoc kind *kinds*)) exhaustive-kinds))
            (source-fail path ":exhaustive-kinds needs a list of distinct document kinds")))
        (with-source-error-form (targets) (unless (listp targets) (source-fail path ":targets needs a list of (<format> \"<name>\" ...) entries")))
        (let ((names (mapcar (lambda (form) (second (uiop:ensure-list form))) targets)))
          (when (/= (length names) (length (remove-duplicates names :test #'equalp)))
            (source-fail path ":targets names a target twice; names are compared ignoring case, as ~
macOS and Windows file systems do")))
        (let ((guarded-exceptions '()))
        (make-project :description-budget description-budget
                      :unique-sentence-chars unique-sentence-chars
                      :label-list-separator label-list-separator
                      :facts (with-source-error-form (facts) (parse-facts path facts))
                      :principles (with-source-error-form (principles) (parse-principles path principles))
                      :unique-sentence-words unique-sentence-words
                      :max-sentence-words max-sentence-words
                      :similar-sentence-percent similar-sentence-percent
                      :similar-sentence-chars similar-sentence-chars
                      :shared-phrase-words shared-phrase-words
                      :shared-phrase-chars shared-phrase-chars
                      :label-sets (with-source-error-form (label-sets) (parse-label-sets path label-sets))
                      :actions actions
                      :exhaustive (mapcar (lambda (entry) (if (consp entry) entry
                                                          (remember-source-line (list entry) (source-line exhaustive)))) exhaustive)
                      :dimensions dimensions
                      :required-phrases required
                      :forbidden-phrases (with-source-error-form (forbidden)
                                           (mapcar (lambda (entry) (parse-forbidden-phrase path entry)) forbidden))
                      :constraints (with-source-error-form (constraints)
                                     (mapcar (lambda (form) (parse-constraint path form)) constraints))
                      :exhaustive-kinds exhaustive-kinds
                      :targets (with-source-error-form (targets)
                                 (mapcar (lambda (form) (parse-target path form)) targets))
                      :guarded-facts (multiple-value-bind (names exceptions)
                                         (with-source-error-form (guarded-facts)
                                           (parse-guarded-facts path guarded-facts facts))
                                       (setf guarded-exceptions exceptions)
                                       names)
                      :guarded-exceptions guarded-exceptions
                      :fact-relations (with-source-error-form (fact-relations)
                                        (parse-fact-relations path fact-relations))
                      :source-path path))))))

(defun parse-form (form &optional path)
  "Turn one source FORM into a DOCUMENT or a PROJECT, signaling SOURCE-ERROR on a malformed form."
  (with-source-form (form)
    (let ((kind (and (consp form) (symbolp (car form))
                     (cdr (assoc (symbol-name (car form)) *document-operators* :test #'string=)))))
      (cond (kind (parse-document path kind form))
            ((operator-name-p form "PROJECT") (parse-project path form))
            (t (source-fail path "expected a document form such as (skill \"<id>\" ...), got ~S"
                            form))))))

(defun proper-tree-p (form)
  "True when every list in FORM is a proper list."
  (or (atom form)
      (do ((tail form (cdr tail)))
          ((atom tail) (null tail))
        (unless (proper-tree-p (car tail))
          (return nil)))))

(defun source-readtable (path line-at)
  "The standard readtable without #= and ##, recording list and string lines."
  (let* ((readtable (copy-readtable nil))
         (list-reader (get-macro-character #\( readtable))
         (string-reader (get-macro-character #\" readtable)))
    (dolist (entry (list (cons #\( list-reader) (cons #\" string-reader)))
      (let ((reader (cdr entry)))
        (set-macro-character
         (car entry)
         (lambda (stream character)
           (let* ((start (1- (file-position stream)))
                  (value (funcall reader stream character)))
             (remember-source-line value (funcall line-at start))))
         nil readtable)))
    (dolist (char '(#\= #\#) readtable)
      (set-dispatch-macro-character
       #\# char
       (lambda (stream subchar argument)
         (declare (ignore stream argument))
         (source-fail path "#~A is not allowed in a source" subchar))
       readtable))))

(defun read-forms (stream path)
  (let* ((text (with-output-to-string (output)
                 (loop for character = (read-char stream nil)
                       while character do (write-char character output))))
         (newlines (coerce (loop for index below (length text)
                                 when (char= (char text index) #\Newline) collect index)
                           'vector)))
    (labels ((line-at (offset)
               (let ((low 0) (high (length newlines)))
                 (loop while (< low high)
                       do (let ((middle (floor (+ low high) 2)))
                            (if (< (aref newlines middle) offset)
                                (setf low (1+ middle))
                                (setf high middle))))
                 (1+ low))))
      (with-standard-io-syntax
        (let ((*read-eval* nil)
              (*readtable* (source-readtable path #'line-at))
              (*package* (find-package '#:prompt-generator.source))
              (eof (gensym)))
          (with-input-from-string (input text)
            (handler-case
                (loop for form = (read input nil eof)
                      until (eq form eof)
                      unless (proper-tree-p form)
                        do (source-fail path "a dotted list is not allowed in a source")
                      collect form)
              (source-error (condition)
                (unless (source-error-line condition)
                  (setf (source-error-line condition) (line-at (file-position input))))
                (error condition))
              (reader-error (condition)
                (error 'source-error :path path :line (line-at (file-position input))
                       :message (format nil "cannot read source: ~A" condition)))
              (end-of-file ()
                (error 'source-error :path path :line (line-at (file-position input))
                       :message "unbalanced parentheses or an unterminated string")))))))))

(defun read-source-file (file &optional (label (namestring file)))
  "Read the single form in FILE, unparsed, labeling errors with LABEL."
  (let ((forms (handler-case (with-open-file (stream file :external-format :utf-8)
                               (read-forms stream label))
                 (source-error (condition) (error condition))
                 (error (condition) (source-fail label "cannot read source: ~A" condition)))))
    (unless (= (length forms) 1) (with-source-error-form ((second forms)) (source-fail label "a source file holds exactly one form, found ~D" (length forms))))
    (first forms)))

(defun source-files (directory)
  (sort (mapcar #'namestring
                (directory (merge-pathnames (make-pathname :directory '(:relative :wild-inferiors)
                                                           :name :wild :type "lisp")
                                            (uiop:ensure-directory-pathname directory))))
        #'string<))

(defun read-source-forms (directory)
  "The single form of every .lisp file under DIRECTORY, as (label . form) in path order, where the
label is the path relative to DIRECTORY."
  (let ((root (uiop:ensure-directory-pathname (truename directory))))
    (loop for file in (source-files root)
          for label = (enough-namestring file root)
          collect (cons label (read-source-file file label)))))
