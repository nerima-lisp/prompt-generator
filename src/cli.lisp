(in-package #:prompt-generator)

(defparameter *usage*
  "Usage: prompt-generator generate|check [SOURCE [OUTPUT]]

  generate  Write the Markdown for the sources in SOURCE (default src) into OUTPUT
            (default .), and delete managed Markdown that no source produces.
  check     Exit 1 when a source is invalid or OUTPUT differs from what generate writes.

Exit status: 0 success, 1 invalid sources or stale output, 2 usage error.")

(defun report-problems (problems stream)
  (dolist (problem problems)
    (format stream "~A~%" problem))
  (format stream "~D problem~:P~%" (length problems)))

(defun directory-argument (string)
  "The directory STRING names, with * and [ taken literally as in a shell argument."
  (uiop:parse-native-namestring (if (uiop:string-suffix-p string "/") string (format nil "~A/" string))))

(defun run (arguments &key (stdout *standard-output*) (stderr *error-output*))
  "Run the command line ARGUMENTS and return the exit status."
  (destructuring-bind (&optional command (source-argument "src") (output-argument ".") &rest extra)
      arguments
    (let ((source (directory-argument source-argument))
          (output (directory-argument output-argument)))
      (cond
        ((member command '("-h" "--help" "help") :test #'equal)
         (format stdout "~A~%" *usage*)
         0)
        ((or extra (not (member command '("generate" "check") :test #'equal)))
         (format stderr "~A~%" *usage*)
         2)
        ((not (uiop:directory-exists-p source))
         (format stderr "source directory not found: ~A~%" source-argument)
         2)
        ((string= command "generate")
         (multiple-value-bind (changes problems) (generate-tree source output)
           (cond (problems (report-problems problems stderr) 1)
                 (t (loop for (action path) in changes
                          do (format stdout "~(~A~) ~A~%" action path))
                    (format stdout "~D change~:P~%" (length changes))
                    0))))
        (t
         (let ((problems (check-tree source output)))
           (cond (problems (report-problems problems stderr) 1)
                 (t (format stdout "output is current~%") 0))))))))

(defun main ()
  (uiop:quit (handler-case (run (uiop:command-line-arguments))
               (error (condition)
                 (format *error-output* "prompt-generator: ~A~%" condition)
                 1))))
