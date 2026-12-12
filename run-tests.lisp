;;;; Run the prompt-generator test suite: sbcl --script run-tests.lisp
(require :asdf)

(let* ((script (or *load-truename* (error "Unable to determine the script location.")))
       (root (uiop:pathname-directory-pathname script)))
  (asdf:initialize-source-registry `(:source-registry (:tree ,root) :inherit-configuration))
  (handler-case (progn (asdf:test-system "prompt-generator")
                       (uiop:quit 0))
    (error (condition)
      (format *error-output* "~&prompt-generator tests failed: ~A~%" condition)
      (uiop:quit 1))))
