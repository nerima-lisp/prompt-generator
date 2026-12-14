(in-package #:prompt-generator/test)

(defun frontmatter-of (text)
  "The frontmatter block of the document in TEXT, without the --- lines."
  (let* ((rendered (render text))
         (end (search (format nil "~%---~%") rendered :start2 4)))
    (subseq rendered 4 (1+ end))))

(defun rejects (text fragment)
  (let ((condition (source-condition text)))
    (expect condition :not :to-be nil)
    (expect (search fragment (source-error-message condition)) :not :to-be nil)))

(describe "Claude Code frontmatter"
  (it-each (("(skill \"s\" :description \"d\" :frontmatter ((\"allowed-tools\" \"Read Bash(git:*)\") (\"compatibility\" \"Nix\")) :claude-code ((\"effort\" \"high\") (\"context\" \"fork\") (\"agent\" \"Explore\") (\"background\" :false)))")
            ("(command \"c\" :argument-hint \"[x]\" :description \"d\" :claude-code ((\"arguments\" (\"issue\" \"branch\")) (\"disable-model-invocation\" :true) (\"shell\" \"bash\")))")
            ("(agent \"a\" :description \"d\" :claude-code ((\"tools\" \"Read, Grep\") (\"model\" \"claude-opus-5-5\") (\"maxTurns\" 5) (\"autoCompactWindow\" 100000) (\"permissionMode\" \"plan\") (\"memory\" \"project\") (\"omitClaudeMd\" :true) (\"isolation\" \"worktree\") (\"color\" \"cyan\") (\"experimental\" ((\"cacheTtl\" \"1h\")))))")
            ("(agent \"a\" :description \"d\" :claude-code ((\"mcpServers\" ((\"slack\" ((\"command\" \"slack-mcp\")))))))")
            ("(output-style \"o\" :description \"d\" :claude-code ((\"keep-coding-instructions\" :true)))")
            ("(rule-file \"api\" :claude-code ((\"paths\" (\"src/api/**/*.ts\"))) \"Use the API rules.\")"))
      "accepts the documented fields in ~A"
      (text)
    (expect (source-condition text) :to-be nil))

  (it-each (("(skill \"s\" :description \"d\" :claude-code ((\"tool\" \"Read\")))" "\"tool\" is not one of the skill fields")
            ("(command \"c\" :argument-hint \"[x]\" :description \"d\" :claude-code ((\"paths\" \"*.md\")))" "\"paths\" is not one of the command fields")
            ("(agent \"a\" :description \"d\" :claude-code ((\"omitClaudeMD\" :true)))" "\"omitClaudeMD\" is not one of the agent fields")
            ("(agent \"a\" :description \"d\" :claude-code ((\"allowed-tools\" \"Read\")))" "\"allowed-tools\" is not one of the agent fields")
            ("(output-style \"o\" :description \"d\" :claude-code ((\"force-for-plugin\" :true)))" "is not one of the output-style fields")
            ("(rule-file \"r\" :claude-code ((\"description\" \"x\")))" "is not one of the rule-file fields")
            ("(skill \"s\" :description \"d\" :claude-code ((\"effort\" \"extreme\")))" "\"effort\" needs one of")
            ("(skill \"s\" :description \"d\" :claude-code ((\"user-invocable\" \"false\")))" "needs :true or :false")
            ("(skill \"s\" :description \"d\" :claude-code ((\"model\" \"gpt-5\")))" "\"model\" needs one of")
            ("(agent \"a\" :description \"d\" :claude-code ((\"maxTurns\" 0)))" "needs an integer of at least 1")
            ("(agent \"a\" :description \"d\" :claude-code ((\"autoCompactWindow\" 99999)))" "at least 100000")
            ("(agent \"a\" :description \"d\" :claude-code ((\"experimental\" ((\"ttl\" \"1h\")))))" "has field \"ttl\"")
            ("(skill \"s\" :description \"d\" :frontmatter ((\"metadata\" \"1.0\")))" "\"metadata\" needs a list of")
            ("(skill \"s\" :description \"d\" :claude-code ((\"agent\" \"Explore\")))" "\"agent\" applies only with context fork")
            ("(skill \"s\" :description \"d\" :claude-code ((\"arguments\" \"issue 2nd\")))" "argument name \"2nd\"")
            ("(agent \"a\" :name \"x:y\" :description \"d\")" "reserves for plugin agents")
            ("(agent \"a\" :name \"-x\" :description \"d\")" "starts with \"-\""))
      "rejects ~A"
      (text fragment)
    (rejects text fragment))

  (it "rejects a description that the skill listing would cut"
    (rejects (format nil "(skill \"s\" :description ~S :claude-code ((\"when_to_use\" ~S)))"
                     (make-string 1000 :initial-element #\a) (make-string 537 :initial-element #\b))
             "description and when_to_use have 1537 characters"))

  (it "accepts a description and when_to_use of exactly the listing limit"
    (expect (source-condition (format nil "(skill \"s\" :description ~S :claude-code ((\"when_to_use\" ~S)))"
                                      (make-string 1000 :initial-element #\a)
                                      (make-string 536 :initial-element #\b)))
            :to-be nil))

  (it "accepts an agent preloading 32 skills and rejects 33"
    (flet ((agent-with (count)
             (let ((ids (loop for i below count collect (format nil "s~D" i))))
               (apply #'problems
                      (format nil "(agent \"a\" :description \"d\" :claude-code ((\"skills\" (~{~S~^ ~}))))" ids)
                      (mapcar (lambda (id) (format nil "(skill ~S :description \"d\")" id)) ids)))))
      (expect (agent-with 32) :not :to-satisfy (mentions "Claude Code preloads only"))
      (expect (agent-with 33) :to-satisfy (mentions "lists 33 skills; Claude Code preloads only the first 32"))))

  (it "quotes a map key that YAML would read as a boolean or null"
    (expect (frontmatter-of "(skill \"s\" :description \"d\" :frontmatter ((\"metadata\" ((\"on\" \"x\") (\"null\" \"y\") (\"No\" \"z\")))))")
            :to-equal (format nil "name: s~%description: d~%metadata:~%  \"on\": x~%  \"null\": \"y\"~%  \"No\": z~%")))

  (it "quotes a reserved map key whose value is a map or a list"
    (expect (frontmatter-of "(agent \"a\" :description \"d\" :claude-code ((\"hooks\" ((\"on\" ((\"no\" (\"x\"))))))))")
            :to-equal (format nil "name: a~%description: d~%hooks:~%  \"on\":~%    \"no\":~%      - x~%")))

  (it "renders lists and lists of maps as YAML block sequences"
    (expect (frontmatter-of "(agent \"a\" :description \"d\" :claude-code ((\"tools\" (\"Read\" \"Grep\")) (\"hooks\" ((\"PreToolUse\" (((\"matcher\" \"Bash\") (\"hooks\" (((\"type\" \"command\") (\"command\" \"./check.sh\")))))))))))")
            :to-equal (format nil "name: a~%description: d~%tools:~%  - Read~%  - Grep~%hooks:~%  PreToolUse:~%    - matcher: Bash~%      hooks:~%        - type: command~%          command: \"./check.sh\"~%")))

  (it "writes a rule file with only its paths, or with no frontmatter"
    (expect (render "(rule-file \"api\" :claude-code ((\"paths\" \"src/**\")) \"Body.\")")
            :to-equal (format nil "---~%paths: src/**~%---~%~%Body.~%"))
    (expect (render "(rule-file \"all\" \"Body.\")") :to-equal (format nil "Body.~%"))
    (expect (document-layout-path (source "(rule-file \"all\" \"Body.\")")) :to-equal "rules/all.md")))

(describe "Claude Code references in frontmatter"
  (it "accepts an agent field naming a project agent and skills naming project skills"
    (expect (problems "(skill \"s\" :description \"d\" :claude-code ((\"context\" \"fork\") (\"agent\" \"Reviewer\")))"
                      "(agent \"r\" :name \"Reviewer\" :description \"d\" :claude-code ((\"skills\" (\"s\"))))")
            :to-equal '()))

  (it-each (("(skill \"s\" :description \"d\" :claude-code ((\"context\" \"fork\") (\"agent\" \"Nobody\")))"
             "names \"Nobody\", which is neither a project agent")
            ("(agent \"a\" :description \"d\" :claude-code ((\"skills\" \"gone\")))"
             "names missing skill \"gone\""))
      "rejects ~A"
      (text fragment)
    (expect (problems text) :to-satisfy (mentions fragment)))

  (it "rejects preloading a skill that disables model invocation"
    (expect (problems "(skill \"manual\" :description \"d\" :claude-code ((\"disable-model-invocation\" :true)))"
                      "(agent \"a\" :description \"d\" :claude-code ((\"skills\" (\"manual\"))))")
            :to-satisfy (mentions "keeps it from being preloaded"))))

(describe "Claude Code files guide"
  (it "lists every field the reader accepts"
    (let ((guide (uiop:read-file-string
                  (asdf:system-relative-pathname "prompt-generator" "docs/src/guide/claude-code.org"))))
      (expect (loop for (kind . fields) in prompt-generator::*frontmatter-fields*
                    append (loop for (key) in fields
                                 unless (search (format nil "=~A=" key) guide)
                                   collect key))
              :to-equal '()))))

(defun skill-body (body &optional (frontmatter "()"))
  (body-of (format nil "(skill \"s\" :description \"d\"~:[~; :claude-code ~:*~A~] ~A)"
                   (unless (string= frontmatter "()") frontmatter) body)))

(defun body-of (text)
  (let ((rendered (render text)))
    (string-trim '(#\Newline) (subseq rendered (+ 5 (search (format nil "~%---~%") rendered :start2 4))))))

(describe "Claude Code substitutions"
  (it "renders arguments, variables, shell commands, and shell blocks in a skill"
    (expect (skill-body "\"Fix \" (argument) \" in \" (argument 0) \" for \" (argument \"issue\") \" from \" (variable \"CLAUDE_SKILL_DIR\") \".
Status: \" (shell \"git status --short\") (shell-block \"node --version\")"
                        "((\"arguments\" (\"issue\")))")
            :to-equal (format nil "Fix $ARGUMENTS in $0 for $issue from ${CLAUDE_SKILL_DIR}.~%Status: !`git status --short`~%~%```!~%node --version~%```")))

  (it "renders an import in instructions, escaping spaces"
    (expect (body "\"See \" (import \"Design Docs/api.md\") \".\"")
            :to-equal "See @Design\\ Docs/api.md."))

  (it-each (("(argument \"ARGUMENTS\")" "malformed argument")
            ("(argument -1)" "malformed argument")
            ("(variable \"CLAUDE_PLUGIN_ROOT\")" "needs one of")
            ("(shell \"a `b`\")" "without backticks")
            ("(import \"a\\\"b\")" "without quotes")
            ("(shell-block \"```\")" "without a run of three backticks")
            ("(link \"https://e.com\" (argument))" "without rules, links, or substitutions"))
      "rejects ~A"
      (form fragment)
    (rejects (format nil "(skill \"s\" :description \"d\" ~A)" form) fragment))

  (it-each (("(instructions \"C\" (argument))" "is replaced only in a skill or command, not in a instructions")
            ("(agent \"a\" :description \"d\" (shell \"ls\"))" "not in a agent")
            ("(output-style \"o\" :description \"d\" (shell-block \"ls\"))" "shell-block runs only in a skill or command")
            ("(skill \"s\" :description \"d\" (import \"x.md\"))" "import works only in instructions")
            ("(skill \"s\" :description \"d\" (argument \"issue\"))" "argument \"issue\" is not declared")
            ("(skill \"s\" :description \"d\" \"Run\" (shell \"ls\"))" "follows other text without a space")
            ("(skill \"s\" :description \"d\" \"Costs $1.\")" "has $1, which Claude Code replaces")
            ("(skill \"s\" :description \"d\" \"Echo \\\\\\\\$1.\")" "has $1, which Claude Code replaces")
            ("(skill \"s\" :description \"d\" \"All: $ARGUMENTS\")" "has $ARGUMENTS")
            ("(skill \"s\" :description \"d\" :claude-code ((\"arguments\" \"issue\")) \"Fix $issue.\")" "has $issue")
            ("(skill \"s\" :description \"d\" \"In ${CLAUDE_SKILL_DIR}/x\")" "write it with (variable")
            ("(command \"c\" :argument-hint \"[x]\" :description \"d\" (code-block \"awk '{print $2}'\"))" "has $2")
            ("(skill \"s\" :description \"d\" \"Run !`ls`\")" "runs as a shell command")
            ("(instructions \"C\" \"Read @README.md first.\")" "loads as an import"))
      "rejects ~A"
      (text fragment)
    (expect (problems text) :to-satisfy (mentions fragment)))

  (it-each (("(skill \"s\" :description \"d\" \"Costs \\\\$1 and $dir/x and KEY=!`cmd` and ${HOME}.\")")
            ("(skill \"s\" :description \"d\" :claude-code ((\"arguments\" \"issue\")) \"Fix $issues.\")")
            ("(agent \"a\" :description \"d\" \"Costs $1, run !`ls`, read @x.\")")
            ("(instructions \"C\" \"Mail a@b.com; keep `@README.md` literal.\" (code-block \"@x\"))"))
      "accepts ~A"
      (text)
    (expect (problems text) :to-equal '())))
