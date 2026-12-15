(in-package #:prompt-generator/test)

(defparameter *core-value*
  "(page \"docs/discovery/core-value\" :title \"Core value\"
  \"Intro with \" (fact \"aisle\") \".\"
  (section \"1.3 Results\" \"See \" (ref :page \"docs/stories\" \"Stories\") \" in \"
    (link (:page \"docs/stories\") \"the stories\") \".\"))")

(defparameter *stories*
  "(page \"docs/stories\" :title \"User stories\"
  (section \"Stories\" \"Follow \" (ref :page \"docs/discovery/core-value\" \"1.3 Results\") \".\"))")

(describe "page"
  (it "writes each page at its id under the output root, with a title and no frontmatter"
    (with-project (source output)
      (write-sources source
                     "project.lisp" "(project :facts ((\"aisle\" \"600mm\")))"
                     "docs/discovery/core-value.lisp" *core-value*
                     "docs/stories.lisp" *stories*)
      (multiple-value-bind (changes problems) (generate-tree source output)
        (expect problems :to-equal '())
        (expect changes :to-equal '((:write "docs/discovery/core-value.md")
                                    (:write "docs/stories.md")
                                    (:write "facts.json"))))
      (expect (read-file output "docs/discovery/core-value.md")
              :to-equal (format nil "# Core value~%~%Intro with 600mm.~%~%## 1.3 Results~%~%See ~
\"Stories\" in [the stories](../stories.md).~%"))
      (expect (read-file output "docs/stories.md")
              :to-equal (format nil "# User stories~%~%## Stories~%~%Follow \"1.3 Results\".~%"))
      (expect (generate-tree source output) :to-equal '())
      (expect (check-tree source output) :to-equal '())))

  (it "writes a page once at the output root even when the project names targets"
    (with-project (source output)
      (write-sources source
                     "project.lisp" "(project :targets ((:codex \"codex\") (:claude-code \"claude\")))"
                     "notes/a.lisp" "(page \"notes/a\" \"Text.\")")
      (expect (generate-tree source output) :to-equal '((:write "notes/a.md")))
      (expect (read-file output "notes/a.md") :to-equal (format nil "Text.~%"))))

  (it "keeps a page's file when its source is gone, and check does not report it"
    (with-project (source output)
      (write-sources source "notes/a.lisp" "(page \"notes/a\" \"Text.\")"
                     "notes/b.lisp" "(page \"notes/b\" \"Other.\")")
      (generate-tree source output)
      (delete-file (merge-pathnames "notes/a.lisp" source))
      (expect (generate-tree source output) :to-equal '())
      (expect (read-file output "notes/a.md") :to-equal (format nil "Text.~%"))
      (expect (check-tree source output) :to-equal '())))

  (it "reports a page that is missing or edited by hand"
    (with-project (source output)
      (write-sources source "notes/a.lisp" "(page \"notes/a\" \"Text.\")"
                     "notes/b.lisp" "(page \"notes/b\" \"Other.\")")
      (write-file output "notes/b.md" "edited")
      (expect (check-tree source output)
              :to-equal '("notes/a.md: missing; run generate"
                          "notes/b.md: differs from its source; run generate"))))

  (it "rejects a source whose path does not mirror the page id"
    (with-project (source output)
      (write-sources source "docs/elsewhere.lisp" "(page \"docs/a\" \"Text.\")")
      (expect (nth-value 1 (generate-tree source output))
              :to-satisfy (mentions "source path should be docs/a.lisp for page \"docs/a\""))))

  (it-each (("\"\"") ("\"docs//a\"") ("\"/a\"") ("\"docs/\"") ("\"../a\"") ("\"docs/../a\"") ("\"a b\""))
      "rejects the id ~A"
    (id)
      (expect (source-condition (format nil "(page ~A \"Text.\")" id))
              :to-satisfy (lambda (c) (search "page needs a valid id" (princ-to-string c)))))

  (it "accepts a single-segment id and ids that start with a digit"
    (expect (render "(page \"0026-aisle\" \"Text.\")") :to-equal (format nil "Text.~%"))
    (expect (prompt-generator::document-layout-path (source "(page \"2026/0001-x.y_z\" \"T.\")"))
            :to-equal "2026/0001-x.y_z.md"))

  (it "rejects :targets and options a page does not take"
    (expect (source-condition "(page \"a\" :targets (\"x\") \"Text.\")")
            :to-satisfy (lambda (c) (search "unknown option :TARGETS" (princ-to-string c))))
    (expect (source-condition "(page \"a\" :description \"D.\" \"Text.\")")
            :to-satisfy (lambda (c) (search "unknown option :DESCRIPTION" (princ-to-string c)))))

  (it-each (("(ref :page \"docs/b\" \"Gone\")" "ref to missing section \"Gone\" in page \"docs/b\"")
            ("(ref :page \"docs/x\" \"S\")" "ref to missing page \"docs/x\"")
            ("(link (:page \"docs/x\") \"t\")" "link to missing page \"docs/x\"")
            ("(fact \"none\")" "fact \"none\" is not defined")
            ("(link (:skill \"s\") \"t\")" "a page links only to pages and URLs")
            ("(shell \"ls\")" "is replaced only in a skill or command, not in a page")
            ("(import \"x.md\")" "import works only in instructions, not in a page")
            ("(shell-block \"ls\")" "shell-block runs only in a skill or command, not in a page"))
      "reports ~A in a page"
    (form expected)
      (expect (problems (format nil "(page \"docs/a\" \"Text \" ~A)" form)
                        "(page \"docs/b\" (section \"S\" \"Text.\"))"
                        "(skill \"s\" :description \"S.\")")
              :to-satisfy (mentions expected)))

  (it "reports a link from another kind to a page"
    (expect (problems "(page \"docs/a\" \"Text.\")"
                      "(skill \"s\" :description \"S.\" (link (:page \"docs/a\") \"see\"))")
            :to-satisfy (mentions "only a page links to a page")))

  (it "lets other kinds ref a page's section and a page ref theirs"
    (expect (problems "(page \"docs/a\" (section \"P\" \"See \" (ref :skill \"s\" \"S\") \".\"))"
                      "(skill \"s\" :description \"S.\" (section \"S\" \"See \" (ref :page \"docs/a\" \"P\") \".\"))")
            :to-equal '()))

  (it "leaves text Claude Code would replace alone in a page"
    (expect (problems "(page \"docs/a\" \"Costs $1 and @someone.\")") :to-equal '()))

  (it "checks :max-bytes and :max-lines, with no default line limit"
    (expect (problems "(page \"a\" :max-bytes 3 \"Text.\")")
            :to-satisfy (mentions "6 bytes exceed :max-bytes 3"))
    (expect (problems "(page \"a\" :max-lines 1 \"A.\" \"B.\" (ul \"c\"))")
            :to-satisfy (mentions "3 lines exceed :max-lines 1"))
    (expect (problems (format nil "(page \"a\" (ol ~{~S ~}))"
                              (loop for i below 600 collect (format nil "n~D" i))))
            :to-equal '()))

  (it-each (("agents/x" "")
            ("skills/s/SKILL" "")
            ("skills/s/references/r" "")
            ("commands/c" "")
            ("codex/skills/s/SKILL" "(project :targets ((:codex \"codex\")))")
            ("codex/AGENTS" "(project :targets ((:codex \"codex\")))")
            ("Skills/s/skill" "")
            ("claude" ""))
      "rejects the page ~A, whose path a target manages"
    (id project)
      (with-project (source output)
        (when (plusp (length project)) (write-sources source "project.lisp" project))
        (write-sources source (format nil "~A.lisp" id) (format nil "(page ~S \"Text.\")" id))
        (expect (nth-value 1 (generate-tree source output))
                :to-satisfy (mentions (format nil "page ~S would write ~A.md, which" id id)))))

  (it "rejects a page in a named target's directory whatever the case of the target's name"
    (with-project (source output)
      (write-sources source "project.lisp" "(project :targets ((:codex \"Codex\")))"
                     "codex/skills/s/SKILL.lisp" "(page \"codex/skills/s/SKILL\" \"Text.\")")
      (expect (nth-value 1 (generate-tree source output))
              :to-satisfy (mentions "which target \"Codex\" manages"))))

  (it "writes and keeps a page on a path a named target does not write"
    (with-project (source output)
      (write-sources source "project.lisp" "(project :targets ((:claude-code \"claude\")))"
                     "claude/notes.lisp" "(page \"claude/notes\" \"Text.\")"
                     "sub/b.lisp" "(page \"sub/b\" \"B.\")"
                     "a.lisp" "(page \"a\" (link (:page \"sub/b\") \"b\"))")
      (expect (generate-tree source output)
              :to-equal '((:write "a.md") (:write "claude/notes.md") (:write "sub/b.md")))
      (expect (read-file output "a.md") :to-equal (format nil "[b](sub/b.md)~%"))
      (expect (generate-tree source output) :to-equal '())))

  (it "accepts a page beside a named target's directory"
    (with-project (source output)
      (write-sources source "project.lisp" "(project :targets ((:codex \"codex\")))"
                     "docs/agents/a.lisp" "(page \"docs/agents/a\" \"Text.\")")
      (expect (generate-tree source output) :to-equal '((:write "docs/agents/a.md"))))))

(describe "blockquote"
  (it "prefixes every line, with > alone on the blank lines between blocks"
    (expect (body "\"Before.\" (blockquote \"Quoted \" (fact \"x\") \".\" (ul \"a\" \"b\") (code-block \"x\")) \"After.\"")
            :to-equal (format nil "Before.~%~%> Quoted <undefined fact x>.~%>~%> - a~%> - b~%>~%> ```~%> x~%> ```~%~%After.")))

  (it "renders a table inside a quote"
    (expect (body "(blockquote (table :columns (\"A\") (row \"1\")))")
            :to-equal (format nil "> | A |~%> |---|~%> | 1 |")))

  (it-each (("(blockquote)" "blockquote needs text or a block")
            ("(blockquote (section \"S\"))" "cannot hold a section")
            ("(blockquote (blockquote \"a\"))" "cannot hold another blockquote")
            ("(ul (item \"a\" (blockquote \"b\")))" "cannot hold a blockquote"))
      "rejects ~A"
    (text expected)
      (expect (source-condition (format nil "(instructions \"C\" ~A)" text))
              :to-satisfy (lambda (c) (search expected (princ-to-string c)))))

  (it "reports a line inside a quote that Markdown would read as a block"
    (expect (problems (format nil "(instructions \"C\" (section \"S\" (blockquote \"a~%- b\")))"))
            :to-satisfy (mentions "section \"S\", block quote: line \"- b\" would render as a list item")))

  (it "reports a list that directly follows a list of its kind inside a quote"
    (expect (source-condition "(instructions \"C\" (blockquote (ul \"a\") (ul \"b\")))")
            :to-satisfy (lambda (c) (search "directly follows a list of the same kind" (princ-to-string c)))))

  (it "counts the sentences of a quote without its markers"
    (let ((sentences (prompt-generator::document-sentences
                      (source "(instructions \"C\" (blockquote \"Quoted line here.\"))"))))
      (expect sentences :to-equal '("quoted line here."))))

  (it "splits the list items of a quote into sentences as it does outside a quote"
    (flet ((sentences (body)
             (sort (copy-list (prompt-generator::document-sentences
                               (source (format nil "(page \"a\" ~A)" body))))
                   #'string<)))
      (expect (sentences "(blockquote \"Intro here.\" (ul \"Alpha item.\" \"Beta item.\") (ol \"One thing.\" \"Two thing.\"))")
              :to-equal (sentences "\"Intro here.\" (ul \"Alpha item.\" \"Beta item.\") (ol \"One thing.\" \"Two thing.\")"))))

  (it "keeps code lines that start with > out of the sentences of other kinds"
    (with-project (source output)
      (write-sources source
                     "project.lisp" "(project :max-sentence-words 3)"
                     "instructions/main.lisp"
                     (format nil "(instructions \"main\" \"Short text.\" (code-block \"> ```~%> This hidden sentence is long.~%> ```\") \"This sentence after the code is long.\")"))
      (let ((problems (nth-value 1 (generate-tree source output))))
        (expect problems :to-satisfy (mentions "this sentence after the code is long."))
        (expect problems :not :to-satisfy (mentions "hidden"))))))
