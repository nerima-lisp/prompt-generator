(in-package #:prompt-generator)

(define-condition source-error (error)
  ((path :initarg :path :initform nil :reader source-error-path)
   (line :initarg :line :initform nil :accessor source-error-line)
   (message :initarg :message :reader source-error-message))
  (:report (lambda (condition stream)
             (let ((path (source-error-path condition)))
               (when path
                 (format stream "~A~@[:~D~]: " path (source-error-line condition)))
               (write-string (source-error-message condition) stream))))
  (:documentation "A prompt source that cannot be read or does not satisfy the source format."))

(defvar *source-lines* (make-hash-table :test #'eq :weakness :key :synchronized t))

(defun source-line (object)
  (gethash object *source-lines*))

(defun remember-source-line (object line)
  (when (and line (or (consp object) (stringp object) (typep object 'structure-object)))
    (setf (gethash object *source-lines*) line))
  object)

(defmacro with-source-error-form ((form) &body body)
  (let ((source (gensym)))
    `(let ((,source ,form))
       (handler-bind ((source-error (lambda (condition)
                                      (unless (source-error-line condition)
                                        (setf (source-error-line condition) (source-line ,source))))))
         ,@body))))

(defmacro with-source-form ((form) &body body)
  (let ((source (gensym)))
    `(let ((,source ,form))
       (with-source-error-form (,source)
         (remember-source-line (progn ,@body) (source-line ,source))))))

(defun source-fail (path control &rest arguments)
  (error 'source-error :path path :message (apply #'format nil control arguments)))
