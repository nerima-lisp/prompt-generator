(in-package #:prompt-generator)

;;; A project names the agents it writes files for in :targets. Each target writes the documents of
;;; the kinds its format supports, in that agent's layout and frontmatter; a document's :targets
;;; option limits it to the named targets.

(defparameter *facts-file* "facts.json"
  "Where the project's facts are written, relative to the output root, for consumers such as Nix.")

(defparameter *default-targets* (list (make-target :claude-code nil nil))
  "The targets of a project that declares none: Claude Code's layout at the output root.")

(defparameter *output-style-title* "Output style"
  "The heading under which a format without output styles appends the named style's body.")

(defun project-target-list (project)
  (or (and project (project-targets project)) *default-targets*))

(defun writes-p (target document)
  "True when TARGET writes DOCUMENT as a file of its own or, for an output style, into its
instruction file."
  (let ((names (document-option document :targets)))
    (and (or (null names) (member (target-name target) names :test #'equal))
         (or (member (document-kind document) (format-kinds (target-format target)))
             (and (eq (document-kind document) :output-style)
                  (equal (document-id document) (target-output-style target)))))))

(defun target-frontmatter (target document)
  (if (eq (target-format target) :claude-code)
      (document-frontmatter document)
      (when (member (document-kind document) '(:skill :command))
        (list* (list "name" (document-id document))
               (list "description" (document-option document :description))
               (append (document-option document :frontmatter)
                       (when (eq (target-format target) :pi)
                         (document-option document :pi)))))))

(defun toml-string (string)
  "STRING as a TOML basic string."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across string
          do (case char
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Tab (write-string "\\t" out))
               (t (if (line-break-or-control-p char)
                      (format out "\\u~4,'0X" (char-code char))
                      (write-char char out)))))
    (write-char #\" out)))

(defun render-codex-agent (document path)
  "A Codex custom agent file: the agent's name, description, :codex fields, and its body as the
developer instructions."
  (with-output-to-string (out)
    (format out "name = ~A~%description = ~A~%"
            (toml-string (agent-name document))
            (toml-string (document-option document :description)))
    (loop for (key value) in (document-option document :codex)
          do (format out "~A = ~A~%" key (toml-string value)))
    (format out "developer_instructions = ~A~%"
            (toml-string (render-document document :frontmatter nil :path path)))))

(defun instruction-text (target documents)
  "The text of TARGET's instruction file: its instruction documents in source order, then the body
of the output style it names, or NIL when there is nothing to write."
  (let* ((path (target-path target :instructions nil))
         (*document-path* path)
         (chunks (loop for document in documents
                       when (and (eq (document-kind document) :instructions)
                                 (writes-p target document))
                         collect (string-right-trim
                                  '(#\Newline)
                                  (render-document document :frontmatter nil :path path))))
         (style (and (target-output-style target)
                     (find-document documents :output-style (target-output-style target)))))
    (when (and style (writes-p target style))
      (setf chunks (append chunks
                           (section-chunks (make-section *output-style-title*
                                                         (document-preamble style)
                                                         (document-sections style))
                                           2))))
    (when chunks
      (format nil "~{~A~^~%~%~}~%" chunks))))

(defun target-outputs (target documents)
  "Every file TARGET writes, as (path . text)."
  (let ((*target* target)
        (format (target-format target)))
    (append
     (let ((text (instruction-text target documents)))
       (when text (list (cons (target-path target :instructions nil) text))))
     (loop for document in documents
           for kind = (document-kind document)
           for path = (and (member kind (format-kinds format))
                           (target-path target kind (document-id document)))
           when (and path (writes-p target document) (not (eq kind :instructions)))
             collect (cons path (if (and (eq format :codex) (eq kind :agent))
                                    (render-codex-agent document path)
                                    (render-document document
                                                     :frontmatter (target-frontmatter target document)
                                                     :path path)))
             and when (and (eq format :codex) (member kind '(:skill :command))
                           (document-option document :codex))
                   collect (cons (target-file target (format nil "skills/~A/agents/openai.yaml"
                                                             (document-id document)))
                                 (with-output-to-string (out)
                                   (write-frontmatter-entries (document-option document :codex)
                                                              out 0)))))))

(defun target-label (target)
  (format nil "target ~:[at the output root~;~:*~S~]" (target-name target)))

(defun uses-substitutions-p (document)
  (some (lambda (part)
          (or (substitution-p part)
              (and (code-block-p part) (equal (code-block-language part) "!"))))
        (document-parts document)))

(defun document-target-errors (document documents targets)
  "Why DOCUMENT cannot be written to the targets it names or that write it. A page is written
outside every target."
  (when (eq (document-kind document) :page)
    (return-from document-target-errors '()))
  (let ((writers (remove-if-not (lambda (target) (writes-p target document)) targets))
        (kind (document-kind document)))
    (append
     (loop for name in (document-option document :targets)
           for target = (find name targets :key #'target-name :test #'equal)
           if (null target)
             collect (format nil ":targets names ~S, which the project does not declare" name)
           else unless (writes-p target document)
             collect (format nil ":targets names ~S, whose format ~(~S~) does not write a ~(~A~)~
~:[~; unless the target names it as its :output-style~]"
                             name (target-format target) kind (eq kind :output-style)))
     (when (null writers)
       (list (format nil "no target writes this ~(~A~)" kind)))
     (loop for (block format) in '((:claude-code :claude-code) (:codex :codex) (:pi :pi))
           when (and (document-option document block)
                     (notany (lambda (target) (eq (target-format target) format)) writers))
             collect (format nil "~(~S~) sets fields, but no ~(~S~) target writes this document"
                             block format))
     (when (and (uses-substitutions-p document)
                (notevery (lambda (target) (eq (target-format target) :claude-code)) writers))
       (list (format nil "uses Claude Code substitutions, which ~{~A~^, ~} would leave as text; ~
limit it with :targets to claude-code targets"
                     (mapcar #'target-label
                             (remove :claude-code writers :key #'target-format)))))
     (when (eq kind :reference)
       (let ((skill (find-document documents :skill (reference-parts (document-id document)))))
         (when skill
           (loop for target in writers
                 unless (writes-p target skill)
                   collect (format nil "~A writes this reference but not its skill"
                                   (target-label target))))))
     (loop for target in writers
           append (loop for part in (document-parts document)
                        for link-target = (and (link-p part) (consp (link-target part))
                                               (link-target part))
                        for linked = (and link-target
                                          (find-document documents (car link-target) (cdr link-target)))
                        when (and linked (not (eq (document-kind linked) :page))
                                  (not (writes-p target linked)))
                          collect (remember-source-line (format nil "links to ~(~A~) ~S, which ~A does not write" (car link-target) (cdr link-target) (target-label target)) (source-line part)))))))

(defun target-errors (documents project)
  "Problems with the project's targets and with what each target writes."
  (let* ((targets (project-target-list project))
         (prefix (and project (project-source-path project))))
    (append
     (loop for target in targets
           for style = (target-output-style target)
           for document = (and style (find-document documents :output-style style))
           when (and style (null document))
             collect (format nil "~@[~A: ~]~A names missing output style ~S" (source-location prefix target) (target-label target) style)
           when (and document (not (writes-p target document)))
             collect (format nil "~@[~A: ~]~A names output style ~S, whose :targets leaves it out" (source-location prefix target) (target-label target) style))
     (loop for document in documents
           append (mapcar (lambda (message)
                            (format nil "~@[~A: ~]~A" (source-location (document-source-path document) (if (source-line message) message document)) message))
                          (document-target-errors document documents targets)))
     (loop for document in documents
           for path = (document-layout-path document)
           for target = (and (eq (document-kind document) :page) (target-claiming path targets))
           when target
             collect (format nil "~@[~A: ~]~A would write ~A, which ~A manages; choose another id"
                             (source-location (document-source-path document) document)
                             (document-label document) path (target-label target)))
     (loop for target in targets
           for paths = (mapcar #'car (target-outputs target documents))
           append (loop for (path . rest) on paths
                        when (member path rest :test #'string-equal)
                          collect (format nil "~A writes ~A for two documents" (target-label target)
                                          path))
           append (let ((titles (loop for document in documents
                                      when (and (eq (document-kind document) :instructions)
                                                (writes-p target document))
                                        append (mapcar #'section-title (document-sections document)))))
                    (when (target-output-style target)
                      (push *output-style-title* titles))
                    (loop for (title . rest) on titles
                          when (member title rest :test #'string=)
                            collect (format nil "~A's instruction file has two sections titled ~S"
                                            (target-label target) title)))))))

(defun outputs (documents project)
  "Every generated file as (path . text): each target's files, then each page, then the facts."
  (with-project-values (project documents)
    (append (loop for target in (project-target-list project)
                  append (target-outputs target documents))
            (loop for document in documents
                  when (eq (document-kind document) :page)
                    collect (cons (document-layout-path document) (render-document document)))
            (when *facts*
              (list (cons *facts-file* (render-facts-json *facts*)))))))

(defun managed-kinds (format parts)
  "The kinds whose documents FORMAT writes at PARTS, a path inside a target's directory, or NIL
when FORMAT writes nothing there."
  (flet ((suffix-p (name suffix)
           (and (> (length name) (length suffix))
                (string= suffix name :start2 (- (length name) (length suffix))))))
    (let ((n (length parts)))
      (cond ((equal parts (list (instruction-file format)))
             (if (eq format :claude-code) '(:instructions) '(:instructions :output-style)))
            ((and (= n 3) (string= (first parts) "skills") (string= (third parts) "SKILL.md"))
             (if (eq format :claude-code) '(:skill) '(:skill :command)))
            ((and (= n 4) (string= (first parts) "skills") (string= (third parts) "references")
                  (suffix-p (fourth parts) ".md"))
             '(:reference))
            (t
             (ecase format
               (:claude-code
                (when (and (= n 2) (suffix-p (second parts) ".md"))
                  (cdr (assoc (first parts) '(("commands" :command) ("agents" :agent)
                                              ("output-styles" :output-style) ("rules" :rule-file))
                              :test #'string=))))
               (:codex
                (cond ((and (= n 2) (string= (first parts) "agents") (suffix-p (second parts) ".toml"))
                       '(:agent))
                      ((and (= n 4) (string= (first parts) "skills") (string= (third parts) "agents")
                            (string= (fourth parts) "openai.yaml"))
                       '(:skill :command))))
               ((:pi :agents-md) nil)))))))

(defun target-claiming (path targets)
  "The first of TARGETS that has a file shape at PATH, compared ignoring case because macOS and
Windows file systems are case-insensitive by default, or NIL."
  (let ((parts (split-path (string-downcase path))))
    (find-if (lambda (target)
               (let ((name (target-name target)))
                 (if name
                     (and (rest parts) (string= (first parts) (string-downcase name))
                          (managed-kinds-ignoring-case (target-format target) (rest parts)))
                     (managed-kinds-ignoring-case (target-format target) parts))))
             targets)))

(defun managed-kinds-ignoring-case (format parts)
  "MANAGED-KINDS for PARTS, given in lower case, matched against FORMAT's shapes in any case."
  (some (lambda (shape) (managed-kinds format shape))
        (list parts
              (mapcar (lambda (part)
                        (cond ((string= part "skill.md") "SKILL.md")
                              ((string= part (string-downcase (instruction-file format)))
                               (instruction-file format))
                              (t part)))
                      parts))))

(defparameter *root-claimed-kinds* '(:instructions :rule-file)
  "Kinds whose files at the output root, CLAUDE.md and rules/, a user may also write by hand; the
root target manages them only while it writes some document of the kind.")

(defun managed-output-p (path targets documents)
  "True when PATH, relative to the output root, is the facts file or a file a target writes: any of
its format's shapes inside a named target's directory, or at the root a shape the root target writes.
A root shape of a kind in *ROOT-CLAIMED-KINDS* counts only while the target writes some of DOCUMENTS
of that kind, so a hand-written CLAUDE.md stays in a project without instructions. Files outside
these shapes, such as a skill's scripts, are never written or deleted."
  (let ((parts (split-path path)))
    (or (equal parts (list *facts-file*))
        (some (lambda (target)
                (let ((name (target-name target)))
                  (if name
                      (and (rest parts) (string= (first parts) name)
                           (managed-kinds (target-format target) (rest parts))
                           t)
                      (let ((kinds (managed-kinds (target-format target) parts)))
                        (and kinds
                             (or (notany (lambda (kind) (member kind *root-claimed-kinds*)) kinds)
                                 (some (lambda (document)
                                         (and (member (document-kind document) kinds)
                                              (writes-p target document)))
                                       documents)))))))
              targets))))
