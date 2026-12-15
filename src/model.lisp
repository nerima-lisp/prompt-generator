(in-package #:prompt-generator)

(defun line-break-or-control-p (char)
  "True for a control character or a character that YAML or Markdown may treat as a line break."
  (let ((code (char-code char)))
    (or (< code #x20) (= code #x7F) (= code #x85) (= code #x2028) (= code #x2029))))

(defun one-line-text-p (value)
  "True when VALUE is a non-empty string without line breaks or control characters."
  (and (stringp value) (plusp (length value)) (notany #'line-break-or-control-p value)))

;;; A document's body and every section body are lists of parts. Inline parts are strings, which
;;; are Markdown copied verbatim, REFs, which render as the quoted title of a section, FACT-REFs,
;;; which render a project fact, RULEs and LINKs, which hold inline parts of their own. A run of
;;; consecutive inline parts renders as one text block. Block parts are ITEM-LISTs, CODE-BLOCKs,
;;; TABLEs, and BLOCKQUOTEs; every block is separated from the next by one blank line.

(defstruct (ref (:constructor make-ref (kind id title)))
  (kind nil :type keyword :read-only t)
  (id "" :type string :read-only t)
  (title "" :type string :read-only t))

(defstruct (fact-ref (:constructor make-fact-ref (name)))
  (name "" :type string :read-only t))

(defstruct (principle-ref (:constructor make-principle-ref (name)))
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

(defstruct (label-use (:constructor make-label-use (set text)))
  "TEXT, one of the labels of the label set named SET, which renders as written."
  (set "" :type string :read-only t)
  (text "" :type string :read-only t))

(defstruct (label-list (:constructor make-label-list (set)))
  "The labels of the label set named SET, rendered in declaration order as \"a, b, or c\"."
  (set "" :type string :read-only t))

(defstruct (link (:constructor make-link (target parts)))
  ;; TARGET is a URL string, or (kind . id) for another document.
  (target nil :read-only t)
  (parts '() :type list :read-only t))

(defstruct (substitution (:constructor make-substitution (kind value)))
  "Text Claude Code replaces before the model reads the file. KIND is :argument (VALUE is NIL for
all arguments, an index, or a declared name), :variable, :shell (a command whose output replaces
it), or :import (a path whose file Claude Code loads with a CLAUDE.md)."
  (kind nil :type keyword :read-only t)
  (value nil :read-only t))

(defstruct (item-list (:constructor make-item-list (ordered start items)))
  (ordered nil :type boolean :read-only t)
  (start 1 :type (integer 0) :read-only t)
  (items '() :type list :read-only t))

(defstruct (list-item (:constructor make-list-item (parts blocks)))
  "One list item: inline parts, then blocks such as a nested list, indented under the marker."
  (parts '() :type list :read-only t)
  (blocks '() :type list :read-only t))

(defstruct (code-block (:constructor make-code-block (language text)))
  (language nil :type (or null string) :read-only t)
  (text "" :type string :read-only t))

(defstruct (glossary (:constructor make-glossary (set)))
  "A block that renders each label of the label set named SET with its definition, as a list."
  (set "" :type string :read-only t))

(defstruct (table (:constructor make-table (columns rows)))
  ;; COLUMNS is a list of cells and ROWS a list of lists of cells; a cell is a list of inline parts.
  (columns '() :type list :read-only t)
  (rows '() :type list :read-only t))

(defstruct (blockquote (:constructor make-blockquote (parts)))
  "A block quote of PARTS, inline parts and blocks rendered as a body with each line quoted."
  (parts '() :type list :read-only t))

(defun longest-backtick-run (text)
  (loop with longest = 0 and run = 0
        for char across text
        do (if (char= char #\`)
               (setf longest (max longest (incf run)))
               (setf run 0))
        finally (return longest)))

(defun block-part-p (part)
  (or (item-list-p part) (code-block-p part) (table-p part) (glossary-p part) (blockquote-p part)))

(defun list-kind (part)
  ":ol or :ul for a block that renders as that kind of Markdown list, or NIL."
  (cond ((item-list-p part) (if (item-list-ordered part) :ol :ul))
        ((glossary-p part) :ul)))

(defun part-children (part)
  "The parts nested directly inside PART."
  (typecase part
    (rule (rule-body part))
    (link (link-parts part))
    (blockquote (blockquote-parts part))
    (item-list (loop for item in (item-list-items part)
                     append (append (list-item-parts item) (list-item-blocks item))))
    (table (loop for cell in (append (table-columns part) (reduce #'append (table-rows part)))
                 append cell))))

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
  (source-path nil :read-only t)
  ;; The template a use site expanded from, and its field values as a plist of key to value.
  (template nil :read-only t)
  (fields '() :type list :read-only t))

(defstruct (field (:constructor make-field (key label value-type required one-of unique disjoint retires)))
  "One typed claim a template's documents state. VALUE-TYPE is :text, :date, :list, or :refs."
  (key nil :type keyword :read-only t)
  (label "" :type string :read-only t)
  (value-type :text :type keyword :read-only t)
  (required nil :type boolean :read-only t)
  (one-of '() :type list :read-only t)
  (unique nil :type boolean :read-only t)
  (disjoint nil :type (or null keyword) :read-only t)
  (retires '() :type list :read-only t))

(defstruct (template (:constructor make-template
                         (name kind directory fields status current sections separator source-path)))
  "A project-defined document form: a use (NAME \"<id>\" :field value ... body) becomes a document
of KIND at DIRECTORY/<id> that opens with its FIELDS as a list. STATUS names the field whose value
is one of CURRENT for a current document; SECTIONS are the top-level sections every use contains,
in order."
  (name "" :type string :read-only t)
  (kind nil :type keyword :read-only t)
  (directory "" :type string :read-only t)
  (fields '() :type list :read-only t)
  (status nil :type (or null keyword) :read-only t)
  (current '() :type list :read-only t)
  (sections '() :type list :read-only t)
  (separator ", " :type string :read-only t)
  (source-path nil :read-only t))

(defun current-document-p (document)
  "True unless DOCUMENT is a template use whose status is not one of the template's current values."
  (let ((template (document-template document)))
    (or (null template) (null (template-status template))
        (and (member (getf (document-fields document) (template-status template))
                     (template-current template) :test #'string=)
             t))))

(defparameter *subjects* '(:frontmatter :section :section-order :preamble :documents))

(defstruct (constraint (:constructor make-constraint (id kinds ids verdict subject values reason)))
  "What the documents of KINDS, or only those named in IDS, must or must not contain. SUBJECT is
(:frontmatter key ...), (:section title), (:section-order title ...), (:preamble), or
(:documents id ...); VALUES narrows a frontmatter subject to the listed values."
  (id "" :type string :read-only t)
  (kinds '() :type list :read-only t)
  (ids '() :type list :read-only t)
  (verdict nil :type keyword :read-only t)
  (subject '() :type list :read-only t)
  (values '() :type list :read-only t)
  (reason "" :type string :read-only t))

(defstruct (project (:constructor make-project
                        (&key description-budget facts principles actions exhaustive dimensions
                           required-phrases forbidden-phrases unique-sentence-words
                           max-sentence-words similar-sentence-percent shared-phrase-words label-sets constraints
                           exhaustive-kinds targets guarded-facts fact-relations source-path)))
  (description-budget nil :type (or null (integer 0)) :read-only t)
  (facts '() :type list :read-only t)
  ;; Each entry is (name url): the named principles documents may cite, with their sources.
  (principles '() :type list :read-only t)
  (actions '() :type list :read-only t)
  ;; Each entry is (action (dimension value ...) ...): every situation the conditions admit needs a
  ;; rule for ACTION.
  (exhaustive '() :type list :read-only t)
  (dimensions '() :type list :read-only t)
  (required-phrases '() :type list :read-only t)
  (forbidden-phrases '() :type list :read-only t)
  (unique-sentence-words nil :type (or null (integer 1)) :read-only t)
  (max-sentence-words nil :type (or null (integer 1)) :read-only t)
  (similar-sentence-percent nil :type (or null (integer 1 99)) :read-only t)
  (shared-phrase-words nil :type (or null (integer 4)) :read-only t)
  (label-sets '() :type list :read-only t)
  (constraints '() :type list :read-only t)
  (exhaustive-kinds '() :type list :read-only t)
  (targets '() :type list :read-only t)
  ;; :ALL or a list of fact names whose values documents must not write out.
  (guarded-facts '() :type (or (eql :all) list) :read-only t)
  ;; Each entry is (operator operand operand): a comparison between numeric facts or numbers.
  (fact-relations '() :type list :read-only t)
  (source-path nil :read-only t))

(defstruct (label-set (:constructor make-label-set (name labels definitions avoid)))
  "A named set of labels that documents use with LABEL, LABELS, and GLOSSARY. DEFINITIONS is a
list of (label definition) entries, and AVOID a list of (alias reason) entries for words the
documents must not use in place of the labels."
  (name "" :type string :read-only t)
  (labels '() :type list :read-only t)
  (definitions '() :type list :read-only t)
  (avoid '() :type list :read-only t))

(defstruct (forbidden-phrase (:constructor make-forbidden-phrase (text &optional reason exceptions)))
  "A phrase no generated document may contain, except the documents EXCEPTIONS lists as
(kind id reason) entries. REASON, when given, is repeated in each message."
  (text "" :type string :read-only t)
  (reason nil :type (or null string) :read-only t)
  (exceptions '() :type list :read-only t))

(defstruct (target (:constructor make-target (format name output-style)))
  "One agent the generator writes files for. FORMAT is :claude-code, :codex, :pi, or :agents-md;
NAME is the output directory, or NIL for the output root; OUTPUT-STYLE is the id of the output
style whose body a format without output styles appends to its instruction file."
  (format nil :type keyword :read-only t)
  (name nil :type (or null string) :read-only t)
  (output-style nil :type (or null string) :read-only t))

(defvar *facts* '()
  "The project's facts while rendering: an alist of name to a string or a list of strings.")

(defvar *principles* '()
  "The project's principles while rendering: a list of (name url) entries.")

(defvar *label-sets* '()
  "The project's label sets while rendering.")

(defmacro with-project-values ((project) &body body)
  "Run BODY with the facts, principles, and label sets of PROJECT, which may be NIL, bound for
rendering."
  (let ((name (gensym "PROJECT")))
    `(let* ((,name ,project)
            (*facts* (and ,name (project-facts ,name)))
            (*principles* (and ,name (project-principles ,name)))
            (*label-sets* (and ,name (project-label-sets ,name))))
       ,@body)))

(defun find-label-set (name)
  (find name *label-sets* :key #'label-set-name :test #'string=))

(defparameter *kinds*
  '((:instructions :required () :optional ())
    (:skill :required (:description) :optional (:frontmatter :claude-code :codex :pi))
    (:reference :required () :optional (:title))
    (:command :required (:argument-hint :description) :optional (:frontmatter :claude-code :codex :pi))
    (:agent :required (:description) :optional (:name :claude-code :codex))
    (:output-style :required (:description) :optional (:claude-code))
    (:rule-file :required () :optional (:claude-code))
    (:page :required () :optional (:title)))
  "Each document kind with the options it requires and the options it also accepts. Every kind
also accepts :max-bytes and :max-lines, and every kind but :page accepts :targets. :frontmatter
holds the Agent Skills fields every target writes; :claude-code, :codex, and :pi hold the fields
only that agent reads. A page is written once at its id under the output root, outside every
target.")

(defparameter *common-options* '(:max-bytes :max-lines :targets))

(defun kind-spec (kind)
  (cdr (assoc kind *kinds*)))

(defun kind-options (kind)
  (let ((spec (kind-spec kind)))
    (append (getf spec :required) (getf spec :optional)
            (if (eq kind :page) (remove :targets *common-options*) *common-options*))))

(defun document-option (document key)
  (getf (document-options document) key))

(defun reference-parts (id)
  "Split a reference id \"skill/name\" into the skill id and the reference name."
  (let ((slash (position #\/ id)))
    (values (subseq id 0 slash) (subseq id (1+ slash)))))

(defun split-path (path)
  (uiop:split-string path :separator "/"))

(defun output-path-for (kind id)
  (ecase kind
    (:instructions (format nil "instructions/~A.md" id))
    (:skill (format nil "skills/~A/SKILL.md" id))
    (:reference (multiple-value-bind (skill name) (reference-parts id)
                  (format nil "skills/~A/references/~A.md" skill name)))
    (:command (format nil "commands/~A/SKILL.md" id))
    (:agent (format nil "agents/~A.md" id))
    (:output-style (format nil "output-styles/~A.md" id))
    (:rule-file (format nil "rules/~A.md" id))
    (:page (format nil "~A.md" id))))

(defun document-layout-path (document)
  "DOCUMENT's path in the source layout, which its source file mirrors with a .lisp extension."
  (output-path-for (document-kind document) (document-id document)))

(defun document-label (document)
  "How a message names DOCUMENT, which each target writes to its own path."
  (format nil "~(~A~) ~S" (document-kind document) (document-id document)))

(defun document-frontmatter (document)
  "The Claude Code frontmatter entries in output order, or NIL for a kind without frontmatter."
  (let ((extras (append (document-option document :frontmatter)
                        (document-option document :claude-code)))
        (description (document-option document :description)))
    (ecase (document-kind document)
      ((:instructions :reference :page) nil)
      ((:skill :output-style)
       (list* (list "name" (document-id document)) (list "description" description) extras))
      (:command
       (list* (list "argument-hint" (document-option document :argument-hint))
              (list "description" description)
              extras))
      (:agent
       (list* (list "name" (or (document-option document :name) (document-id document)))
              (list "description" description)
              extras))
      (:rule-file extras))))

(defun find-document (documents kind id)
  (find-if (lambda (document)
             (and (eq (document-kind document) kind) (string= (document-id document) id)))
           documents))

(defun walk-sections (function sections)
  "Call FUNCTION on every section in SECTIONS, parents before children."
  (dolist (section sections)
    (funcall function section)
    (walk-sections function (section-children section))))

(defun document-parts (document)
  "Every part of DOCUMENT in output order, each followed by the parts nested inside it."
  (let ((parts '()))
    (labels ((add (list)
               (dolist (part list)
                 (push part parts)
                 (add (part-children part)))))
      (add (document-preamble document))
      (walk-sections (lambda (section) (add (section-body section))) (document-sections document)))
    (nreverse parts)))
