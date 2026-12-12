(in-package #:prompt-generator)

(defun line-break-or-control-p (char)
  "True for a control character or a character that YAML or Markdown may treat as a line break."
  (let ((code (char-code char)))
    (or (< code #x20) (= code #x7F) (= code #x85) (= code #x2028) (= code #x2029))))

(defun one-line-text-p (value)
  "True when VALUE is a non-empty string without line breaks or control characters."
  (and (stringp value) (plusp (length value)) (notany #'line-break-or-control-p value)))

;;; A document's body and every section body are lists of inline parts: strings, which are
;;; Markdown copied verbatim, REFs, which render as the quoted title of a section, FACT-REFs,
;;; which render a project fact, and RULEs, which render their own inline parts.

(defstruct (ref (:constructor make-ref (kind id title)))
  (kind nil :type keyword :read-only t)
  (id "" :type string :read-only t)
  (title "" :type string :read-only t))

(defstruct (fact-ref (:constructor make-fact-ref (name)))
  (name "" :type string :read-only t))

;;; A RULE renders its body like any other inline parts, and also tells the checker which VERDICT
;;; applies to ACTION in every situation its CONDITIONS admit. CONDITIONS is a list of
;;; (dimension value ...) entries; a dimension it leaves out admits every value.

(defparameter *verdicts* '(:allow :ask :forbid))

(defstruct (rule (:constructor make-rule (id action conditions verdict overrides body)))
  (id "" :type string :read-only t)
  (action nil :type keyword :read-only t)
  (conditions '() :type list :read-only t)
  (verdict nil :type keyword :read-only t)
  (overrides '() :type list :read-only t)
  (body '() :type list :read-only t))

(defstruct (section (:constructor make-section (title body children)))
  (title "" :type string :read-only t)
  (body '() :type list :read-only t)
  (children '() :type list :read-only t))

(defstruct (document (:constructor %make-document))
  (kind nil :type keyword :read-only t)
  (id "" :type string :read-only t)
  (options '() :type list :read-only t)
  (preamble '() :type list :read-only t)
  (sections '() :type list :read-only t)
  (source-path nil :read-only t))

(defstruct (project (:constructor make-project
                        (&key description-budget facts actions exhaustive dimensions required-phrases
                           forbidden-phrases source-path)))
  (description-budget nil :type (or null (integer 0)) :read-only t)
  (facts '() :type list :read-only t)
  (actions '() :type list :read-only t)
  ;; Each entry is (action (dimension value ...) ...): every situation the conditions admit needs a
  ;; rule for ACTION.
  (exhaustive '() :type list :read-only t)
  (dimensions '() :type list :read-only t)
  (required-phrases '() :type list :read-only t)
  (forbidden-phrases '() :type list :read-only t)
  (source-path nil :read-only t))

(defvar *facts* '()
  "The project's facts while rendering: an alist of name to a string or a list of strings.")

(defparameter *kinds*
  '((:instructions :required () :optional ())
    (:skill :required (:description) :optional (:frontmatter))
    (:reference :required () :optional (:title))
    (:command :required (:argument-hint :description) :optional (:frontmatter))
    (:agent :required (:description) :optional (:name :frontmatter))
    (:output-style :required (:description) :optional (:frontmatter)))
  "Each document kind with the options it requires and the options it also accepts. Every kind
also accepts :max-bytes and :max-lines.")

(defparameter *limit-options* '(:max-bytes :max-lines))

(defun kind-spec (kind)
  (cdr (assoc kind *kinds*)))

(defun kind-options (kind)
  (let ((spec (kind-spec kind)))
    (append (getf spec :required) (getf spec :optional) *limit-options*)))

(defun document-option (document key)
  (getf (document-options document) key))

(defun reference-parts (id)
  "Split a reference id \"skill/name\" into the skill id and the reference name."
  (let ((slash (position #\/ id)))
    (values (subseq id 0 slash) (subseq id (1+ slash)))))

(defun output-path-for (kind id)
  (ecase kind
    (:instructions (format nil "instructions/~A.md" id))
    (:skill (format nil "skills/~A/SKILL.md" id))
    (:reference (multiple-value-bind (skill name) (reference-parts id)
                  (format nil "skills/~A/references/~A.md" skill name)))
    (:command (format nil "commands/~A/SKILL.md" id))
    (:agent (format nil "agents/~A.md" id))
    (:output-style (format nil "output-styles/~A.md" id))))

(defun document-output-path (document)
  (output-path-for (document-kind document) (document-id document)))

(defun document-frontmatter (document)
  "The frontmatter entries in output order, or NIL for a kind without frontmatter."
  (let ((extras (document-option document :frontmatter))
        (description (document-option document :description)))
    (ecase (document-kind document)
      ((:instructions :reference) nil)
      ((:skill :output-style)
       (list* (list "name" (document-id document)) (list "description" description) extras))
      (:command
       (list* (list "argument-hint" (document-option document :argument-hint))
              (list "description" description)
              extras))
      (:agent
       (list* (list "name" (or (document-option document :name) (document-id document)))
              (list "description" description)
              extras)))))

(defun walk-sections (function sections)
  "Call FUNCTION on every section in SECTIONS, parents before children."
  (dolist (section sections)
    (funcall function section)
    (walk-sections function (section-children section))))

(defun document-parts (document)
  "Every inline part of DOCUMENT in output order, each rule followed by the parts of its body."
  (let ((parts '()))
    (flet ((add (list)
             (dolist (part list)
               (push part parts)
               (when (rule-p part)
                 (dolist (inner (rule-body part)) (push inner parts))))))
      (add (document-preamble document))
      (walk-sections (lambda (section) (add (section-body section))) (document-sections document)))
    (nreverse parts)))
