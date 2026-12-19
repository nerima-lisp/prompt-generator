(in-package #:prompt-generator)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defun file-status (file)
  (handler-case (sb-posix:lstat (uiop:native-namestring file))
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:enoent)
        (error "cannot inspect ~A: ~A" file condition)))))

(defun output-root (directory)
  (labels ((resolve (path)
             (cond ((uiop:directory-exists-p path) (truename path))
                   ((or (null (rest (pathname-directory path)))
                        (file-status (uiop:parse-native-namestring
                                      (string-right-trim "/" (uiop:native-namestring path)))))
                    (error "not an output directory: ~A" path))
                   (t (merge-pathnames
                       (make-pathname :directory (list :relative (car (last (pathname-directory path)))))
                       (resolve (uiop:pathname-parent-directory-pathname path)))))))
    (resolve (merge-pathnames (uiop:ensure-directory-pathname directory) (uiop:getcwd)))))

(defun managed-directory-p (path targets documents)
  (or (find path targets :key #'target-name :test #'equal)
      (some (lambda (suffix)
              (managed-output-p (concatenate 'string path suffix) targets documents))
            '("/x.md" "/x.toml" "/x/SKILL.md" "/SKILL.md" "/openai.yaml"))))

(defun check-regular-output (file status)
  (unless (sb-posix:s-isreg (sb-posix:stat-mode status))
    (error "not a regular output file: ~A" file))
  (when (> (sb-posix:stat-nlink status) 1)
    (error "output has a hard link: ~A" file)))

(defun check-managed-alias (root path targets documents)
  (let* ((start (1+ (or (position #\/ path :from-end t) -1)))
         (name (subseq path start)))
    (dolist (candidate (list* (string-downcase name) "SKILL.md" "AGENTS.md" "CLAUDE.md"
                              (mapcar #'target-name targets)))
      (when (and candidate (string-equal name candidate) (not (string= name candidate)))
        (let ((other (concatenate 'string (subseq path 0 start) candidate)))
          (when (or (managed-output-p other targets documents)
                    (managed-directory-p other targets documents))
            (let ((alias (file-status (merge-pathnames (uiop:parse-native-namestring other) root)))
                  (actual (file-status (merge-pathnames (uiop:parse-native-namestring path) root))))
              (when (and alias (= (sb-posix:stat-dev alias) (sb-posix:stat-dev actual))
                         (= (sb-posix:stat-ino alias) (sb-posix:stat-ino actual)))
                (error "ambiguous output spelling: ~A and ~A" path other)))))))))

(defun existing-managed-files (root targets documents)
  (let ((paths '()))
    (labels ((visit (file)
               (let ((path (subseq (uiop:native-namestring file) (length (uiop:native-namestring root)))))
                 (cond ((managed-output-p path targets documents)
                        (check-regular-output file (file-status file))
                        (push path paths))
                       ((managed-directory-p path targets documents)
                        (let ((mode (sb-posix:stat-mode (file-status file))))
                          (cond ((sb-posix:s-islnk mode) (error "linked output directory: ~A" file))
                                ((sb-posix:s-isdir mode) (scan (uiop:ensure-directory-pathname file))))))
                       (t (check-managed-alias root path targets documents)))))
             (scan (directory)
               (sb-ext:map-directory #'visit directory :directories :as-files :classify-symlinks nil)))
      (when (uiop:directory-exists-p root) (scan root)))
    (sort paths #'string<)))

(defun read-text (root path)
  (let ((directory root))
    (loop for (part . more) on (split-path path)
          for file = (merge-pathnames (uiop:parse-native-namestring part) directory)
          for status = (file-status file)
          unless status return nil
          do (cond (more
                    (unless (sb-posix:s-isdir (sb-posix:stat-mode status))
                      (error "not a regular directory: ~A" file))
                    (setf directory (uiop:ensure-directory-pathname file)))
                   (t (check-regular-output file status)
                      (return (uiop:read-file-string file :external-format :utf-8)))))))

(defun write-text (file text)
  (ensure-directories-exist file)
  (with-open-file (out file :direction :output :if-exists :supersede
                            :external-format :utf-8)
    (write-string text out)))

(defun load-and-validate (source)
  (multiple-value-bind (documents project) (load-sources source)
    (values documents project (if documents (validate documents project)
                                  (list (format nil "~A: no documents to generate" source))))))

(defun tree-changes (source output)
  (multiple-value-bind (documents project problems) (load-and-validate source)
    (when problems (return-from tree-changes (values nil nil problems)))
    (let* ((root (output-root output))
           (outputs (outputs documents project))
           (managed (existing-managed-files root (project-target-list project) documents))
           (writes '())
           (deletes '()))
      (loop for (path) in outputs
            do (loop for index below (length path)
                     when (and (char= #\/ (char path index))
                               (assoc (subseq path 0 index) outputs :test #'string=))
                       do (error "output is also a directory: ~A" (subseq path 0 index))))
      (loop for (path . text) in outputs
            for current = (read-text root path)
            do (when (and current (managed-output-p path (project-target-list project) documents)
                          (not (member path managed :test #'string=)))
                 (error "output path has another spelling: ~A" path))
               (unless (equal current text)
                 (push (list :write path text (not (null current))) writes)))
      (dolist (path managed)
        (unless (assoc path outputs :test #'string=)
          (read-text root path)
          (push (list :delete path) deletes)))
      (values root (nconc (nreverse writes) (nreverse deletes)) nil))))

(defun generate-tree (source output)
  "Return completed changes and problems. Preflight failures leave OUTPUT untouched."
  (let ((changes '()) (operation :inspect) (target output))
    (handler-case
        (multiple-value-bind (root actions problems) (tree-changes source output)
          (loop for (action path text) in actions
                do (setf operation action target (merge-pathnames (uiop:parse-native-namestring path) root))
                   (ecase action
                     (:write (write-text target text))
                     (:delete (delete-file target)))
                   (push (list action path) changes))
          (values (nreverse changes) problems))
      (source-error (condition) (values nil (list (princ-to-string condition))))
      (error (condition)
        (values (nreverse changes)
                (list (format nil "cannot ~(~A~) ~A: ~A" operation target condition)))))))

(defun check-tree (source output)
  "Return problems and pending output changes without writing files."
  (handler-case
      (multiple-value-bind (root actions problems) (tree-changes source output)
        (declare (ignore root))
        (or problems
            (loop for (action path text current) in actions
                  collect (if (eq action :delete)
                              (format nil "~A: no source generates this file" path)
                              (format nil "~A: ~:[missing~;differs from its source~]; run generate"
                                      path current)))))
    (error (condition) (list (princ-to-string condition)))))
