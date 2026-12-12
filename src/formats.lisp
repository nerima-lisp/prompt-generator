(in-package #:prompt-generator)

;;; The fields each option block may hold. :frontmatter holds the Agent Skills fields, which every
;;; target writes into a skill; :claude-code, :codex, and :pi hold the fields only that agent reads.

(defparameter *agent-skills-doc* "https://agentskills.io/specification#frontmatter")

(defparameter *agent-skills-fields*
  '(("license" :text)
    ("compatibility" (:text 500))
    ("metadata" :string-map)
    ("allowed-tools" :text))
  "The optional SKILL.md fields the Agent Skills specification defines besides name and
description.")

(defparameter *codex-docs*
  '((:skill . "https://learn.chatgpt.com/docs/build-skills")
    (:command . "https://learn.chatgpt.com/docs/build-skills")
    (:agent . "https://learn.chatgpt.com/docs/agent-configuration/subagents")))

(defparameter *codex-skill-fields*
  '(("interface" (:map ("display_name" :text) ("short_description" :text) ("icon_small" :text)
                  ("icon_large" :text) ("brand_color" :text) ("default_prompt" :text)))
    ("policy" (:map ("allow_implicit_invocation" :boolean))))
  "The agents/openai.yaml fields Codex reads beside a skill's SKILL.md.")

(defparameter *codex-fields*
  `((:skill ,@*codex-skill-fields*)
    (:command ,@*codex-skill-fields*)
    (:agent ("model" :text)
            ("model_reasoning_effort" (:enum "ultra" "max" "xhigh" "high" "medium" "low"))))
  "The fields Codex reads for each kind besides those the generator writes.")

(defparameter *pi-doc*
  "https://github.com/badlogic/pi-mono/blob/main/packages/coding-agent/docs/skills.md")

(defparameter *pi-fields*
  '((:skill ("disable-model-invocation" :boolean))
    (:command ("disable-model-invocation" :boolean)))
  "The SKILL.md fields pi reads besides the Agent Skills fields.")

(defun shared-field-p (kind key)
  (and (member kind '(:skill :command))
       (assoc key *agent-skills-fields* :test #'string=)))

(defun block-fields (block kind)
  "The documented fields KIND documents may set in the option BLOCK."
  (ecase block
    (:frontmatter (when (member kind '(:skill :command)) *agent-skills-fields*))
    (:claude-code (remove-if (lambda (field)
                               (or (shared-field-p kind (first field))
                                   (member (first field) '("name" "description") :test #'string=)))
                             (cdr (assoc kind *frontmatter-fields*))))
    (:codex (cdr (assoc kind *codex-fields*)))
    (:pi (cdr (assoc kind *pi-fields*)))))

(defun block-source (block kind)
  "Who defines BLOCK's fields for KIND, and where."
  (ecase block
    (:frontmatter (values "the Agent Skills specification defines" *agent-skills-doc*))
    (:claude-code (values "Claude Code reads beyond the Agent Skills fields"
                          (cdr (assoc kind *claude-docs*))))
    (:codex (values "Codex reads" (cdr (assoc kind *codex-docs*))))
    (:pi (values "pi reads beyond the Agent Skills fields" *pi-doc*))))

(defun block-field-errors (block kind entries)
  "Why each of ENTRIES, written in a KIND document's BLOCK option, is not a documented field of
that block with a value of its type."
  (let ((fields (block-fields block kind)))
    (multiple-value-bind (definer url) (block-source block kind)
      (loop for (key value) in entries
            for type = (second (assoc key fields :test #'string=))
            for error = (cond (type (field-value-error type value))
                              ((and (eq block :claude-code) (shared-field-p kind key))
                               "is an Agent Skills field; write it in :frontmatter, which every target writes")
                              (t (format nil "is not one of the ~(~A~) fields ~A: ~{~A~^, ~} (~A)"
                                         kind definer (mapcar #'first fields) url)))
            when error
              collect (format nil "~(~S~) field ~S ~A" block key error)))))

(defparameter *formats*
  '((:claude-code :instruction-file "CLAUDE.md"
     :kinds (:instructions :skill :reference :command :agent :output-style :rule-file))
    (:codex :instruction-file "AGENTS.md"
     :kinds (:instructions :skill :reference :command :agent))
    (:pi :instruction-file "AGENTS.md"
     :kinds (:instructions :skill :reference :command))
    (:agents-md :instruction-file "AGENTS.md"
     :kinds (:instructions :skill :reference :command)))
  "Each output format with the file its instructions go to and the kinds it writes. Codex, pi, and
other AGENTS.md readers have no output styles, so a target of those formats appends the body of the
output style it names to its instruction file instead.")

(defun format-kinds (format)
  (getf (cdr (assoc format *formats*)) :kinds))

(defun instruction-file (format)
  (getf (cdr (assoc format *formats*)) :instruction-file))

(defun target-file (target path)
  (if (target-name target) (format nil "~A/~A" (target-name target) path) path))

(defun target-path (target kind id)
  "Where TARGET writes the document of KIND and ID, relative to the output root. Every instruction
document and a folded output style go to the target's one instruction file."
  (let ((format (target-format target)))
    (target-file target
                 (ecase kind
                   (:instructions (instruction-file format))
                   ((:skill :reference) (output-path-for kind id))
                   (:command (if (eq format :claude-code)
                                 (format nil "commands/~A.md" id)
                                 (output-path-for :skill id)))
                   (:agent (format nil "agents/~A.~:[md~;toml~]" id (eq format :codex)))
                   (:output-style (if (eq format :claude-code)
                                      (output-path-for kind id)
                                      (instruction-file format)))
                   (:rule-file (output-path-for kind id))))))
