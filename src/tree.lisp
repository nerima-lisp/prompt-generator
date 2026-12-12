(in-package #:prompt-generator)

(defun existing-managed-files (root targets documents)
  (let ((root (uiop:ensure-directory-pathname root)))
    (when (uiop:directory-exists-p root)
      (sort (loop for file in (directory (merge-pathnames
                                          (make-pathname :directory '(:relative :wild-inferiors)
                                                         :name :wild :type :wild)
                                          root))
                  for path = (enough-namestring file (truename root))
                  when (and (pathname-name file) (managed-output-p path targets documents))
                    collect path)
            #'string<))))

(defun read-text (file)
  (and (probe-file file) (uiop:read-file-string file :external-format :utf-8)))

(defun write-text (file text)
  (ensure-directories-exist file)
  (with-open-file (out file :direction :output :if-exists :supersede
                            :external-format :utf-8)
    (write-string text out)))

(defun load-and-validate (source)
  "The documents and project under SOURCE, and the problems that block generating them."
  (handler-case
      (multiple-value-bind (documents project) (load-sources source)
        (values documents project (validate documents project)))
    (source-error (condition)
      (values '() nil (list (princ-to-string condition))))))

(defun stale-files (outputs root documents project)
  (remove-if (lambda (path) (assoc path outputs :test #'string=))
             (existing-managed-files root (project-target-list project) documents)))

(defun generate-tree (source output)
  "Write the Markdown for the sources under SOURCE into OUTPUT, and delete managed Markdown that
no source produces. Returns the list of changes as (:write path) and (:delete path), and the
list of problems. Nothing is written when there are problems."
  (multiple-value-bind (documents project problems) (load-and-validate source)
    (if problems
        (values '() problems)
        (let* ((root (uiop:ensure-directory-pathname output))
               (outputs (outputs documents project))
               (changes '()))
          (loop for (path . text) in outputs
                for file = (merge-pathnames path root)
                unless (equal (read-text file) text)
                  do (write-text file text)
                     (push (list :write path) changes))
          (dolist (path (stale-files outputs root documents project))
            (delete-file (merge-pathnames path root))
            (push (list :delete path) changes))
          (values (nreverse changes) '())))))

(defun check-tree (source output)
  "The problems with the sources under SOURCE, plus every managed file under OUTPUT that differs
from what they generate. An empty list means OUTPUT is current."
  (multiple-value-bind (documents project problems) (load-and-validate source)
    (or problems
        (let* ((root (uiop:ensure-directory-pathname output))
               (outputs (outputs documents project)))
          (append
           (loop for (path . text) in outputs
                 for current = (read-text (merge-pathnames path root))
                 unless (equal current text)
                   collect (format nil "~A: ~:[missing~;differs from its source~]; run generate"
                                   path current))
           (mapcar (lambda (path) (format nil "~A: no source generates this file" path))
                   (stale-files outputs root documents project)))))))
