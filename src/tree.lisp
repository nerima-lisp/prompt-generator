(in-package #:prompt-generator)

(defun split-path (path)
  (uiop:split-string path :separator "/"))

(defparameter *facts-file* "facts.json"
  "Where the project's facts are written, relative to the output root, for consumers such as Nix.")

(defun managed-output-p (path)
  "True when PATH, relative to the output root, is a file the generator owns. Files outside
these shapes, such as a skill's scripts, are never written or deleted."
  (let ((parts (split-path path)))
    (flet ((md-p (name) (and (> (length name) 3) (string= ".md" name :start2 (- (length name) 3)))))
      (cond ((equal parts (list *facts-file*)))
            ((and (= (length parts) 2)
                  (member (first parts) '("instructions" "agents" "output-styles") :test #'string=))
             (md-p (second parts)))
            ((and (= (length parts) 3)
                  (member (first parts) '("skills" "commands") :test #'string=))
             (string= (third parts) "SKILL.md"))
            ((and (= (length parts) 4)
                  (string= (first parts) "skills")
                  (string= (third parts) "references"))
             (md-p (fourth parts)))))))

(defun existing-managed-files (root)
  (let ((root (uiop:ensure-directory-pathname root)))
    (when (uiop:directory-exists-p root)
      (sort (loop for file in (append (directory (merge-pathnames
                                                  (make-pathname :directory '(:relative :wild-inferiors)
                                                                 :name :wild :type "md")
                                                  root))
                                      (uiop:ensure-list (probe-file (merge-pathnames *facts-file* root))))
                  for path = (enough-namestring file (truename root))
                  when (managed-output-p path)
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

(defun outputs (documents project)
  "Every generated file as (path . text)."
  (let ((*facts* (and project (project-facts project))))
    (append (mapcar (lambda (document)
                      (cons (document-output-path document) (render-document document)))
                    documents)
            (when *facts*
              (list (cons *facts-file* (render-facts-json *facts*)))))))

(defun stale-files (outputs root)
  (remove-if (lambda (path) (assoc path outputs :test #'string=))
             (existing-managed-files root)))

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
          (dolist (path (stale-files outputs root))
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
                   (stale-files outputs root)))))))
