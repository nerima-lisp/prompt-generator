(in-package #:prompt-generator)

(defparameter *usage*
  "Usage: prompt-generator generate|check [SOURCE [OUTPUT]]
       prompt-generator mutants [SOURCE] [--limit N] [--jobs J]

  generate  Write the Markdown for the sources in SOURCE (default src) into OUTPUT
            (default .), and delete managed Markdown that no source produces.
  check     Exit 1 when a source is invalid or OUTPUT differs from what generate writes.
  mutants   Seed defects into the sources in SOURCE, at most N (default 50) of each class,
            and exit 1 when the checks miss a defect of a class they target.
            Validate with J workers (default: online processor count).

Exit status: 0 success, 1 invalid sources, stale output, or a missed defect, 2 usage
error.")

(defun report-problems (problems stream)
  (dolist (problem problems)
    (format stream "~A~%" problem))
  (format stream "~D problem~:P~%" (length problems)))

(defun directory-argument (string)
  "The directory STRING names, with * and [ taken literally as in a shell argument."
  (uiop:parse-native-namestring (if (uiop:string-suffix-p string "/") string (format nil "~A/" string))))

(defun mutants-arguments (arguments)
  "Return source, limit and optional worker count for ARGUMENTS, or NIL on invalid input."
  (let ((source "src") (limit 50) (jobs nil) (sources 0))
    (loop while arguments
          do (let ((argument (pop arguments)))
               (cond ((member argument '("--limit" "--jobs") :test #'string=)
                      (let ((value (and arguments
                                        (every #'digit-char-p (first arguments))
                                        (plusp (length (first arguments)))
                                        (parse-integer (pop arguments)))))
                        (unless (and value (plusp value)) (return-from mutants-arguments nil))
                        (if (string= argument "--limit") (setf limit value) (setf jobs value))))
                     ((< sources 1) (setf source argument) (incf sources))
                     (t (return-from mutants-arguments nil)))))
    (list source limit jobs)))

(defun run-mutants-command (arguments stdout stderr validator)
  (destructuring-bind (&optional source-argument limit jobs) (mutants-arguments arguments)
    (let ((source (and source-argument (directory-argument source-argument))))
      (cond ((null source) (format stderr "~A~%" *usage*) 2)
            ((not (uiop:directory-exists-p source))
             (format stderr "source directory not found: ~A~%" source-argument)
             2)
            (t
             (handler-case
                 (multiple-value-bind (baseline rows)
                     (apply #'run-mutants (read-source-forms source) :limit limit :validator validator
                            (when jobs (list :jobs jobs)))
                   (cond (baseline (report-problems baseline stderr) 1)
                         ((report-mutants rows stdout) 0)
                         (t 1)))
               (source-error (condition) (report-problems (list condition) stderr) 1)))))))

(defun run (arguments &key (stdout *standard-output*) (stderr *error-output*)
                           (validator #'validate))
  "Run the command line ARGUMENTS and return the exit status. VALIDATOR stands in for validate
in the mutants command."
  (when (equal (first arguments) "mutants")
    (return-from run (run-mutants-command (rest arguments) stdout stderr validator)))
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
