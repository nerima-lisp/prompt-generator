(in-package #:asdf-user)

(defsystem "prompt-generator"
  :description "Generate coding-agent prompt Markdown from checked Lisp sources."
  :long-description "Reads instructions, skills, commands, agents, and output styles written as
Lisp data, checks their cross-references, frontmatter, and size limits, and writes the Markdown
files that coding agents load."
  :author "takeokunn <bararararatty@gmail.com>"
  :maintainer "takeokunn <bararararatty@gmail.com>"
  :license "MIT"
  :version "0.2.0"
  :homepage "https://github.com/nerima-lisp/prompt-generator"
  :bug-tracker "https://github.com/nerima-lisp/prompt-generator/issues"
  :source-control (:git "https://github.com/nerima-lisp/prompt-generator.git")
  :depends-on ("cl-text-similarity-kit")
  :pathname "src"
  :serial t
  :components
  ((:file "package")
   (:file "conditions")
   (:file "model")
   (:file "claude")
   (:file "formats")
   (:file "reader")
   (:file "templates")
   (:file "anchors")
   (:file "render")
   (:file "rules")
   (:file "constraints")
   (:file "targets")
   (:file "consistency")
   (:file "validate")
   (:file "prose")
   (:file "tree")
   (:file "mutants")
   (:file "cli"))
  :build-operation "program-op"
  :build-pathname "prompt-generator"
  :entry-point "prompt-generator:main"
  :in-order-to ((test-op (test-op "prompt-generator/test"))))

(defsystem "prompt-generator/test"
  :description "Test system for prompt-generator."
  :author "takeokunn <bararararatty@gmail.com>"
  :maintainer "takeokunn <bararararatty@gmail.com>"
  :license "MIT"
  :version "0.2.0"
  :homepage "https://github.com/nerima-lisp/prompt-generator"
  :bug-tracker "https://github.com/nerima-lisp/prompt-generator/issues"
  :source-control (:git "https://github.com/nerima-lisp/prompt-generator.git")
  :depends-on ("prompt-generator" "cl-weave")
  :pathname "t"
  :serial t
  :components
  ((:file "package")
   (:file "support")
   (:file "build-test")
   (:file "location-test")
   (:file "render-test")
   (:file "reader-test")
   (:file "validate-test")
   (:file "rule-test")
   (:file "block-test")
   (:file "claude-test")
   (:file "constraint-test")
   (:file "target-test")
   (:file "principle-test")
   (:file "prose-test")
   (:file "label-set-test")
   (:file "tree-test")
   (:file "page-test")
   (:file "cli-test")
   (:file "mutants-test")
   (:file "template-test")
   (:file "grammar-test"))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (unless (uiop:symbol-call "CL-WEAVE" "RUN-ALL"
                                       :reporter :spec
                                       :pass-with-no-tests nil)
               (error "prompt-generator/test reported failed tests."))))
