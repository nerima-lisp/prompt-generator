(in-package #:prompt-generator/test)

(describe "compiler warnings"
  (it "compiles every system file without warnings in a fresh image"
    (with-temporary-directory (output)
      (let* ((asd (asdf:system-source-file "prompt-generator"))
             (form `(progn
                      (asdf:load-asd ,asd)
                      (asdf:load-system "cl-text-similarity-kit")
                      (let ((warned nil) (compiling t) (file nil))
                        (handler-bind ((warning (lambda (condition)
                                                  (when compiling
                                                    (setf warned t)
                                                    (format *error-output* "~&~A: ~A~%"
                                                            (or file "Deferred compilation warning (source file unknown)")
                                                            condition)
                                                    (muffle-warning condition)))))
                          (with-compilation-unit (:override t)
                            (dolist (component (asdf:component-children
                                                (asdf:find-system "prompt-generator")))
                              (setf file (asdf:component-pathname component))
                              (let ((fasl (merge-pathnames
                                           (make-pathname :name (pathname-name file) :type "fasl")
                                           ,output)))
                                (compile-file file :output-file fasl)
                                (unwind-protect (progn (setf compiling nil) (load fasl)) (setf compiling t))))
                            (setf file nil)))
                        (when warned (uiop:quit 1)))))
             (command (list (namestring sb-ext:*runtime-pathname*) "--noinform" "--non-interactive"
                            "--eval" "(require :asdf)" "--eval"
                            (let ((*package* (find-package :prompt-generator/test)))
                              (write-to-string form)))))
        (multiple-value-bind (text ignored status)
            (uiop:run-program command :output :string :error-output :output
                                      :ignore-error-status t)
          (declare (ignore ignored))
          (unless (zerop status) (error "Compiler warning check failed:~%~A" text))
          (expect status :to-be 0))))))
