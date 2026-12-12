(in-package #:prompt-generator)

;;; Claude Code's documented frontmatter fields for each kind of generated file. Claude Code
;;; ignores an unknown field without an error, so the reader rejects any field not listed here.
;;;
;;; A field type is one of:
;;;   :text             a non-empty one-line string; (:text N) also limits it to N characters
;;;   :boolean          :true or :false
;;;   (:integer MIN)    an integer of at least MIN
;;;   (:enum VALUE ...) one of the listed strings
;;;   :names            a one-line string, or a list of one-line strings rendered as a YAML list
;;;   :model            a model alias, inherit, or a full model id starting with claude-
;;;   :map              a free-form map of ("key" value) entries
;;;   (:map FIELD ...)  a map whose keys are the listed fields
;;;   :names-or-map     :names or :map

(defparameter *claude-docs*
  '((:skill . "https://code.claude.com/docs/en/skills#frontmatter-reference")
    (:command . "https://code.claude.com/docs/en/skills#frontmatter-reference")
    (:agent . "https://code.claude.com/docs/en/sub-agents#supported-frontmatter-fields")
    (:output-style . "https://code.claude.com/docs/en/output-styles#frontmatter-reference")
    (:rule-file . "https://code.claude.com/docs/en/memory#rule-frontmatter-reference"))
  "The page that documents each kind's frontmatter.")

(defparameter *effort-levels* '(:enum "low" "medium" "high" "xhigh" "max"))

(defparameter *skill-fields*
  `(("when_to_use" :text)
    ("argument-hint" :text)
    ("arguments" :names)
    ("disable-model-invocation" :boolean)
    ("user-invocable" :boolean)
    ("allowed-tools" :names)
    ("disallowed-tools" :names)
    ("model" :model)
    ("effort" ,*effort-levels*)
    ("context" (:enum "fork"))
    ("agent" :text)
    ("background" :boolean)
    ("hooks" :map)
    ("paths" :names)
    ("shell" (:enum "bash" "powershell"))
    ("metadata" :map)
    ("license" :text)
    ("compatibility" (:text 500))))

(defparameter *frontmatter-fields*
  `((:skill ("name" :text) ("description" :text) ,@*skill-fields*)
    ;; A command file supports the skill fields except name and paths.
    (:command ("description" :text)
              ,@(remove "paths" *skill-fields* :key #'first :test #'string=))
    (:agent ("name" :text) ("description" :text)
            ("tools" :names)
            ("disallowedTools" :names)
            ("model" :model)
            ("permissionMode" (:enum "default" "acceptEdits" "auto" "dontAsk" "bypassPermissions"
                                     "plan" "manual"))
            ("maxTurns" (:integer 1))
            ("autoCompactWindow" (:integer 100000))
            ("skills" :names)
            ("mcpServers" :names-or-map)
            ("hooks" :map)
            ("memory" (:enum "user" "project" "local"))
            ("background" :boolean)
            ("omitClaudeMd" :boolean)
            ("effort" ,*effort-levels*)
            ("isolation" (:enum "worktree"))
            ("color" (:enum "red" "blue" "green" "yellow" "purple" "orange" "pink" "cyan"))
            ("initialPrompt" :text)
            ("experimental" (:map ("cacheTtl" (:enum "5m" "1h")))))
    ;; force-for-plugin applies only to a plugin's output style, which the generator does not write.
    (:output-style ("name" :text) ("description" :text) ("keep-coding-instructions" :boolean))
    (:rule-file ("paths" :names)))
  "Each kind's frontmatter fields with their types, in the order the documentation lists them.")

(defparameter *model-aliases* '("sonnet" "opus" "haiku" "fable" "inherit"))

(defparameter *built-in-agents* '("Explore" "Plan" "general-purpose")
  "Subagent types a skill's agent field may name besides the project's own agents.")

(defparameter *skill-variables*
  '("CLAUDE_SESSION_ID" "CLAUDE_EFFORT" "CLAUDE_SKILL_DIR" "CLAUDE_PROJECT_DIR")
  "The ${...} variables Claude Code substitutes in a skill outside a plugin.")

(defparameter *substituting-kinds* '(:skill :command)
  "Kinds whose text Claude Code rewrites for arguments, variables, and shell commands.")

(defparameter *skill-listing-limit* 1536
  "Characters of description and when_to_use the skill listing keeps; the rest is cut.")

(defun field-type (kind key)
  (second (assoc key (cdr (assoc kind *frontmatter-fields*)) :test #'string=)))

(defun names-value-p (value)
  (or (one-line-text-p value)
      (and (consp value) (every #'one-line-text-p value))))

(defun frontmatter-key-p (key)
  (and (stringp key) (plusp (length key)) (alpha-char-p (char key 0))
       (every (lambda (char) (or (alphanumericp char) (find char "_-"))) key)))

(defun frontmatter-scalar-p (value)
  (or (and (stringp value) (notany #'line-break-or-control-p value))
      (member value '(:true :false))
      (integerp value)))

(defun frontmatter-entry-p (entry)
  (and (consp entry) (frontmatter-key-p (first entry)) (consp (rest entry)) (null (cddr entry))
       (frontmatter-value-p (second entry))))

(defun map-value-p (value)
  "True when VALUE is a non-empty list of (\"key\" value) entries with distinct keys."
  (and (consp value) (every #'frontmatter-entry-p value)
       (= (length value) (length (remove-duplicates value :key #'first :test #'string=)))))

(defun frontmatter-value-p (value)
  "True for a scalar, a map, or a non-empty list of scalars and maps, which renders as a YAML list."
  (or (frontmatter-scalar-p value)
      (map-value-p value)
      (and (consp value) (every (lambda (item) (or (frontmatter-scalar-p item) (map-value-p item)))
                                value))))

(defun field-value-error (type value)
  "Why VALUE does not fit field TYPE, or NIL when it does."
  (let ((type-name (if (consp type) (first type) type)))
    (ecase type-name
      (:text
       (cond ((not (one-line-text-p value)) "needs a non-empty one-line string")
             ((and (consp type) (> (length value) (second type)))
              (format nil "needs at most ~D characters" (second type)))))
      (:boolean (unless (member value '(:true :false)) "needs :true or :false"))
      (:integer (unless (typep value `(integer ,(second type)))
                  (format nil "needs an integer of at least ~D" (second type))))
      (:enum (unless (member value (rest type) :test #'equal)
               (format nil "needs one of ~{~S~^, ~}" (rest type))))
      (:names (unless (names-value-p value) "needs a one-line string or a list of them"))
      (:model (unless (and (one-line-text-p value)
                           (or (member value *model-aliases* :test #'string=)
                               (and (uiop:string-prefix-p "claude-" value) (notany (lambda (char) (char= char #\Space)) value))))
                (format nil "needs one of ~{~S~^, ~} or a model id starting with \"claude-\""
                        *model-aliases*)))
      (:map
       (cond ((not (map-value-p value)) "needs a list of (\"key\" value) entries")
             ((consp type)
              (loop for (key field-value) in value
                    for field = (assoc key (rest type) :test #'string=)
                    thereis (if field
                                (let ((error (field-value-error (second field) field-value)))
                                  (and error (format nil "field ~S ~A" key error)))
                                (format nil "has field ~S; expected one of ~{~S~^, ~}"
                                        key (mapcar #'first (rest type))))))))
      (:names-or-map (unless (or (names-value-p value) (map-value-p value))
                       "needs a list of names or a list of (\"key\" value) entries")))))

(defun frontmatter-field-errors (kind entries)
  "Why each of ENTRIES, written in a KIND document's :frontmatter, is not a documented field of
that kind with a value of its type."
  (let ((fields (cdr (assoc kind *frontmatter-fields*))))
    (loop for (key value) in entries
          for type = (field-type kind key)
          for error = (if type
                          (field-value-error type value)
                          (format nil "is not one of the ~(~A~) fields Claude Code reads: ~{~A~^, ~} (~A)"
                                  kind (mapcar #'first fields) (cdr (assoc kind *claude-docs*))))
          when error
            collect (format nil ":frontmatter field ~S ~A" key error))))

(defun frontmatter-value (document key)
  (second (assoc key (document-frontmatter document) :test #'string=)))

(defun argument-names (document)
  "The named arguments a skill or command declares, in position order."
  (let ((value (frontmatter-value document "arguments")))
    (if (stringp value)
        (remove "" (uiop:split-string value :separator '(#\Space)) :test #'string=)
        value)))

(defun argument-name-p (name)
  (and (plusp (length name)) (alpha-char-p (char name 0))
       (every (lambda (char) (or (alphanumericp char) (char= char #\_))) name)
       (string/= name "ARGUMENTS")))

(defun frontmatter-relation-errors (document)
  "Fields of DOCUMENT that its other fields make ineffective or that Claude Code would cut."
  (when (member (document-kind document) *substituting-kinds*)
    (append
     (unless (equal (frontmatter-value document "context") "fork")
       (loop for key in '("agent" "background")
             when (frontmatter-value document key)
               collect (format nil ":frontmatter field ~S applies only with context fork" key)))
     (loop for name in (argument-names document)
           unless (argument-name-p name)
             collect (format nil "argument name ~S needs a letter followed by letters, digits, or _, ~
and cannot be ARGUMENTS" name))
     (let ((length (+ (length (frontmatter-value document "description"))
                      (length (or (frontmatter-value document "when_to_use") "")))))
       (when (> length *skill-listing-limit*)
         (list (format nil "description and when_to_use have ~D characters; the skill listing cuts ~
them at ~D" length *skill-listing-limit*)))))))

(defun agent-name (document)
  (frontmatter-value document "name"))

(defun claude-reference-errors (document documents)
  "Frontmatter fields of DOCUMENT that name skills or agents the project does not define."
  (append
   (let ((agent (and (member (document-kind document) *substituting-kinds*)
                     (frontmatter-value document "agent"))))
     (unless (or (null agent) (member agent *built-in-agents* :test #'string=)
                 (find-if (lambda (other) (and (eq (document-kind other) :agent)
                                               (string= (agent-name other) agent)))
                          documents))
       (list (format nil ":frontmatter field \"agent\" names ~S, which is neither a project agent ~
nor one of ~{~S~^, ~}" agent *built-in-agents*))))
   (when (eq (document-kind document) :agent)
     (let ((skills (uiop:ensure-list (frontmatter-value document "skills"))))
       (append
        (when (> (length skills) 32)
          (list (format nil ":frontmatter field \"skills\" lists ~D skills; Claude Code preloads only ~
the first 32" (length skills))))
        (loop for id in skills
              for skill = (find-document documents :skill id)
              if (null skill)
                collect (format nil ":frontmatter field \"skills\" names missing skill ~S" id)
              else if (eq (frontmatter-value skill "disable-model-invocation") :true)
                collect (format nil ":frontmatter field \"skills\" names ~S, whose ~
disable-model-invocation keeps it from being preloaded" id)))))))

(defun identifier-char-p (char)
  (or (alphanumericp char) (char= char #\_)))

(defun placeholder-at (text index names)
  "The argument placeholder or variable that starts at the $ at INDEX of TEXT, or NIL. NAMES are
the declared argument names."
  (let ((rest (subseq text (1+ index))))
    (flet ((token-p (token)
             (and (uiop:string-prefix-p token rest)
                  (or (= (length token) (length rest))
                      (not (identifier-char-p (char rest (length token))))))))
      (cond ((token-p "ARGUMENTS") "$ARGUMENTS")
            ((and (plusp (length rest)) (digit-char-p (char rest 0)))
             (format nil "$~A" (subseq rest 0 (or (position-if-not #'digit-char-p rest)
                                                  (length rest)))))
            ((find-if (lambda (variable) (uiop:string-prefix-p (format nil "{~A}" variable) rest))
                      *skill-variables*)
             (format nil "${~A}" (find-if (lambda (variable)
                                            (uiop:string-prefix-p (format nil "{~A}" variable) rest))
                                          *skill-variables*)))
            ((find-if #'token-p names) (format nil "$~A" (find-if #'token-p names)))))))

(defun single-backslash-before-p (text index)
  "True when exactly one backslash precedes INDEX, which keeps an argument placeholder literal; a
doubled backslash does not."
  (and (>= index 1) (char= (char text (1- index)) #\\)
       (or (= index 1) (char/= (char text (- index 2)) #\\))))

(defun substituted-text-errors (text names)
  "Text in TEXT that Claude Code would replace in a skill or command although it was written as
plain text."
  (loop for index from 0 below (length text)
        for char = (char text index)
        for after-space = (or (zerop index) (member (char text (1- index)) '(#\Space #\Tab #\Newline)))
        for placeholder = (and (char= char #\$) (placeholder-at text index names))
        when (and placeholder (uiop:string-prefix-p "${" placeholder))
          collect (format nil "text ~S has ~A, which Claude Code replaces; write it with (variable ~
...)" text placeholder)
        when (and placeholder (not (uiop:string-prefix-p "${" placeholder))
                  (not (single-backslash-before-p text index)))
          collect (format nil "text ~S has ~A, which Claude Code replaces; write it with (argument ~
...), or write \\~A for the literal text" text placeholder placeholder)
        when (and (char= char #\!) after-space (< (1+ index) (length text))
                  (char= (char text (1+ index)) #\`))
          collect (format nil "text ~S has !` after a space, which Claude Code runs as a shell ~
command; write it with (shell ...), or move the ! next to other text" text)))

(defun import-text-errors (text)
  "@ at the start of a word outside code spans in TEXT, which Claude Code loads as an import."
  (loop with index = 0
        while (< index (length text))
        for char = (char text index)
        do (cond ((char= char #\`)
                  (let* ((run-end (or (position #\` text :start index :test-not #'char=) (length text)))
                         (fence (subseq text index run-end))
                         (close (search fence text :start2 run-end)))
                    (setf index (if close (+ close (length fence)) run-end))))
                 ((and (char= char #\@)
                       (or (zerop index) (member (char text (1- index)) '(#\Space #\Tab #\Newline)))
                       (< (1+ index) (length text))
                       (not (member (char text (1+ index)) '(#\Space #\Tab #\Newline))))
                  (return (list (format nil "text ~S has @ at the start of a word, which Claude Code ~
loads as an import; write it with (import ...), or wrap it in backticks" text))))
                 (t (incf index)))))

(defun substitution-errors (document)
  "Substitutions in DOCUMENT that Claude Code does not perform there, and plain text that it would
replace."
  (let ((kind (document-kind document))
        (names (argument-names document)))
    (loop for part in (document-parts document)
          append (typecase part
                   (string
                    (append (when (member kind *substituting-kinds*)
                              (substituted-text-errors part names))
                            (when (eq kind :instructions)
                              (import-text-errors part))))
                   (code-block
                    (cond ((and (equal (code-block-language part) "!")
                                (not (member kind *substituting-kinds*)))
                           (list (format nil "shell-block runs only in a skill or command, not in ~
a ~(~A~)" kind)))
                          ((member kind *substituting-kinds*)
                           (substituted-text-errors (code-block-text part) names))))
                   (substitution
                    (let ((form (substitution-kind part)) (value (substitution-value part)))
                      (cond ((and (eq form :import) (not (eq kind :instructions)))
                             (list (format nil "import works only in instructions, not in a ~(~A~)"
                                           kind)))
                            ((and (not (eq form :import)) (not (member kind *substituting-kinds*)))
                             (list (format nil "(~(~A~) ...) is replaced only in a skill or ~
command, not in a ~(~A~)" form kind)))
                            ((and (eq form :argument) (stringp value)
                                  (not (member value names :test #'string=)))
                             (list (format nil "argument ~S is not declared in the arguments field"
                                           value))))))))))
