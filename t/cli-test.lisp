(in-package #:prompt-generator/test)

(defun run-captured (&rest arguments)
  "Run the command line and return the exit status, standard output, and standard error."
  (let* ((stdout (make-string-output-stream))
         (stderr (make-string-output-stream))
         (status (run arguments :stdout stdout :stderr stderr)))
    (values status (get-output-stream-string stdout) (get-output-stream-string stderr))))

(describe "run"
  (it "prints usage for --help and exits 0"
    (multiple-value-bind (status stdout) (run-captured "--help")
      (expect status :to-be 0)
      (expect (search "Usage: prompt-generator" stdout) :to-be-truthy)))

  (it-each ((())
            (("build"))
            (("check" "src" "." "extra")))
      "exits 2 for the arguments ~S"
      (arguments)
    (expect (apply #'run-captured arguments) :to-be 2))

  (it "exits 2 when the source directory does not exist"
    (multiple-value-bind (status stdout stderr) (run-captured "check" "/nonexistent/prompt-src")
      (declare (ignore stdout))
      (expect status :to-be 2)
      (expect (search "source directory not found" stderr) :to-be-truthy)))

  (it "generates, then checks clean, then fails the check after a hand edit"
    (with-temporary-directory (source)
      (with-temporary-directory (output)
        (write-file source "agents/a.lisp" "(agent \"a\" :description \"A.\")")
        (let ((src (namestring source)) (out (namestring output)))
          (multiple-value-bind (status stdout) (run-captured "generate" src out)
            (expect status :to-be 0)
            (expect stdout :to-equal (format nil "write agents/a.md~%1 change~%")))
          (multiple-value-bind (status stdout) (run-captured "check" src out)
            (expect status :to-be 0)
            (expect stdout :to-equal (format nil "output is current~%")))
          (write-file output "agents/a.md" "edited")
          (multiple-value-bind (status stdout stderr) (run-captured "check" src out)
            (declare (ignore stdout))
            (expect status :to-be 1)
            (expect stderr :to-equal
                    (format nil "agents/a.md: differs from its source; run generate~%1 problem~%")))))))

  (it "treats wildcard characters in a path argument literally"
    (with-temporary-directory (root)
      (let ((src (format nil "~Asrc*[1]" (uiop:native-namestring root)))
            (out (format nil "~Aout[1]" (uiop:native-namestring root))))
        (with-open-file (stream (ensure-directories-exist
                                 (uiop:parse-native-namestring (format nil "~A/agents/a.lisp" src)))
                                :direction :output)
          (write-string "(agent \"a\" :description \"A.\")" stream))
        (expect (run-captured "generate" src out) :to-be 0)
        (expect (run-captured "check" src out) :to-be 0))))

  (it "exits 1 and writes nothing for an invalid source"
    (with-temporary-directory (source)
      (with-temporary-directory (output)
        (write-file source "agents/a.lisp" "(agent \"a\")")
        (multiple-value-bind (status stdout stderr)
            (run-captured "generate" (namestring source) (namestring output))
          (expect status :to-be 1)
          (expect stdout :to-equal "")
          (expect (search "missing the required option :DESCRIPTION" stderr) :to-be-truthy))
        (expect (read-file output "agents/a.md") :to-be nil)))))
