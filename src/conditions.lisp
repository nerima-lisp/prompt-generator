(in-package #:prompt-generator)

(define-condition source-error (error)
  ((path :initarg :path :initform nil :reader source-error-path)
   (message :initarg :message :reader source-error-message))
  (:report (lambda (condition stream)
             (format stream "~@[~A: ~]~A"
                     (source-error-path condition)
                     (source-error-message condition))))
  (:documentation "A prompt source that cannot be read or does not satisfy the source format."))

(defun source-fail (path control &rest arguments)
  (error 'source-error :path path :message (apply #'format nil control arguments)))
