(in-package #:prompt-generator/test)

(defun location-source (text path)
  (prompt-generator:parse-form
   (first (with-input-from-string (stream text)
            (prompt-generator::read-forms stream path)))
   path))

(defun location-error (text &optional (path "agents/a.lisp"))
  (handler-case (progn (location-source text path) nil)
    (source-error (condition) (princ-to-string condition))))

(describe "source locations"
  (it-each ((1) (2) (3) (4))
      "reports a malformed ref at line ~D" (line)
    (let ((text (format nil "(agent \"a\" :description \"A.\"~A(ref :agent \"missing\"))"
                        (make-string (1- line) :initial-element #\Newline))))
      (expect (location-error text)
              :to-satisfy (lambda (message)
                            (and message
                                 (uiop:string-prefix-p (format nil "agents/a.lisp:~D: " line)
                                                       message))))))
  (it "reports the rejected option string"
    (let ((message (location-error
                    (format nil "(agent \"a\"~% :description~% \"bad~%value\")"))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: " message) :to-be-truthy)))
  (it "reports a malformed table row"
    (let ((message (location-error
                    (format nil "(agent \"a\" :description \"A.\"~% (table :columns (\"H\")~%  (row \"x\" \"y\")))"))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: " message) :to-be-truthy)))
  (it "reports where a read failure stops"
    (let ((message (location-error
                    (format nil "(agent \"a\" :description \"A.\"~%  #.(+ 1 1))"))))
      (expect (uiop:string-prefix-p "agents/a.lisp:2: " message) :to-be-truthy)))
  (it "retains the old format without a path"
    (let ((message (location-error
                    (format nil "(agent \"a\" :description \"A.\"~% (ref :agent \"bad\"))")
                    nil)))
      (expect (uiop:string-prefix-p "malformed ref" message) :to-be-truthy)))
  (it "reports a whole-document source path problem at the document"
    (let* ((document (location-source (format nil "~%~%(agent \"a\" :description \"A.\")")
                                      "wrong.lisp"))
           (problem (find-if (lambda (message) (search "source path should" message))
                             (validate (list document)))))
      (expect (uiop:string-prefix-p "wrong.lisp:3: " problem) :to-be-truthy)))
  (it "reports a duplicate at the later document"
    (let* ((first (location-source "(agent \"a\" :description \"A.\")" "agents/a.lisp"))
           (second (location-source (format nil "~%~%(agent \"a\" :description \"A.\")")
                                    "agents/a.lisp"))
           (problem (find-if (lambda (message) (search "also defined" message))
                             (validate (list first second)))))
      (expect (uiop:string-prefix-p "agents/a.lisp:3: " problem) :to-be-truthy)))
  (it "reports a description budget problem at the project"
    (let* ((document (location-source "(agent \"a\" :description \"A.\")" "agents/a.lisp"))
           (project (location-source (format nil "~%~%(project :description-budget 1)") "project.lisp"))
           (problem (find-if (lambda (message) (search "over :description-budget" message))
                             (validate (list document) project))))
      (expect (uiop:string-prefix-p "project.lisp:3: " problem) :to-be-truthy)))
  (it "keeps parsed equality and Markdown unchanged by blank lines"
    (let ((first (location-source "(agent \"a\" :description \"A.\" (section \"S\" \"Text.\"))" "agents/a.lisp"))
          (second (location-source (format nil "~%~%(agent \"a\" :description \"A.\"~% (section \"S\" \"Text.\"))")
                                   "agents/a.lisp")))
      (expect (equalp first second) :to-be-truthy)
      (expect (render-document first) :to-equal (render-document second))))
  (it "prints the source line on the command line"
    (with-temporary-directory (root)
      (write-file root "agents/a.lisp"
                  (format nil "(agent \"a\" :description \"A.\"~% (section \"S\"~%  (ref :agent \"bad\")))"))
      (let ((out (make-string-output-stream)) (err (make-string-output-stream)))
        (expect (run (list "generate" (namestring root) (namestring root)) :stdout out :stderr err) :to-be 1)
        (expect (uiop:string-prefix-p "agents/a.lisp:3: " (get-output-stream-string err)) :to-be-truthy)))))
