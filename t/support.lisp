(in-package #:prompt-generator/test)

(defun source (text)
  "Parse the single source form in TEXT the way a source file is read, without a source path, so
the source-path rule does not apply."
  (with-input-from-string (stream text)
    (parse-form (first (prompt-generator::read-forms stream nil)))))

(defun source-condition (text)
  "The SOURCE-ERROR that reading TEXT signals, or NIL."
  (handler-case (progn (source text) nil)
    (source-error (condition) condition)))

(defun render (text)
  (render-document (source text)))

(defun problems (&rest texts)
  "Validation messages for the documents in TEXTS, read without source paths."
  (validate (mapcar #'source texts)))

(defun mentions (fragment)
  (lambda (messages)
    (some (lambda (message) (search fragment message)) messages)))

(defmacro with-temporary-directory ((var) &body body)
  `(let ((,var (uiop:ensure-directory-pathname
                (format nil "~Aprompt-generator-test-~36R/"
                        (uiop:temporary-directory) (random (expt 36 10))))))
     (ensure-directories-exist ,var)
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,var :validate t :if-does-not-exist :ignore))))

(defun write-file (root path text)
  (let ((file (merge-pathnames path root)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text out))
    file))

(defun read-file (root path)
  (let ((file (merge-pathnames path root)))
    (and (probe-file file) (uiop:read-file-string file :external-format :utf-8))))
