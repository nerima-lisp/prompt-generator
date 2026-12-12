(in-package #:prompt-generator)

(defparameter *default-max-lines* '((:skill . 499) (:command . 499))
  "Agent Skills asks that a SKILL.md stay under 500 lines.")

(defparameter *budgeted-kinds* '(:skill :command :agent)
  "Kinds whose descriptions an agent loads up front, and so count against :description-budget.")

(defun utf-8-length (string)
  (loop for char across string
        sum (let ((code (char-code char)))
              (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))))

(defun line-count (string)
  (count #\Newline string))

(defun find-document (documents kind id)
  (find-if (lambda (document)
             (and (eq (document-kind document) kind) (string= (document-id document) id)))
           documents))

(defun sections-titled (document title)
  (let ((matches '()))
    (walk-sections (lambda (section)
                     (when (string= (section-title section) title) (push section matches)))
                   (document-sections document))
    matches))

(defun mirrored-source-path (document)
  (let ((output (document-output-path document)))
    (concatenate 'string (subseq output 0 (- (length output) 3)) ".lisp")))

(defun ref-errors (document documents)
  (loop for part in (document-parts document)
        when (ref-p part)
          append (let ((target (find-document documents (ref-kind part) (ref-id part))))
                   (if (null target)
                       (list (format nil "ref to missing ~(~A~) ~S" (ref-kind part) (ref-id part)))
                       (let ((count (length (sections-titled target (ref-title part)))))
                         (cond ((= count 1) '())
                               ((zerop count)
                                (list (format nil "ref to missing section ~S in ~A"
                                              (ref-title part) (document-output-path target))))
                               (t
                                (list (format nil "ref to section ~S is ambiguous: ~D sections in ~A"
                                              (ref-title part) count
                                              (document-output-path target))))))))))

(defun limit-errors (document)
  (let* ((text (render-document document))
         (max-bytes (document-option document :max-bytes))
         (max-lines (or (document-option document :max-lines)
                        (cdr (assoc (document-kind document) *default-max-lines*))))
         (bytes (utf-8-length text))
         (lines (line-count text)))
    (append
     (when (and max-bytes (> bytes max-bytes))
       (list (format nil "~D bytes exceed :max-bytes ~D" bytes max-bytes)))
     (when (and max-lines (> lines max-lines))
       (list (format nil "~D lines exceed :max-lines ~D" lines max-lines))))))

(defun fact-errors (document)
  (loop for part in (document-parts document)
        when (and (fact-ref-p part)
                  (not (assoc (fact-ref-name part) *facts* :test #'string=)))
          collect (format nil "fact ~S is not defined in the project" (fact-ref-name part))))

(defun unused-fact-errors (documents project)
  (when project
    (let ((used (loop for document in documents
                      append (loop for part in (document-parts document)
                                   when (fact-ref-p part) collect (fact-ref-name part)))))
      (loop for (name) in (project-facts project)
            unless (member name used :test #'string=)
              collect (format nil "~@[~A: ~]fact ~S is not used by any document"
                              (project-source-path project) name)))))

(defun block-error (text place)
  (when (or (zerop (length text))
            (char= (char text 0) #\Newline)
            (char= (char text (1- (length text))) #\Newline))
    (list (format nil "~A is empty or starts or ends with a line break; blocks are separated by ~
one blank line already" place))))

(defun block-errors (document)
  (let ((errors (when (document-preamble document)
                  (block-error (render-parts (document-preamble document))
                               "the text before the first section"))))
    (walk-sections (lambda (section)
                     (when (section-body section)
                       (setf errors (append errors
                                            (block-error (render-parts (section-body section))
                                                         (format nil "section ~S"
                                                                 (section-title section)))))))
                   (document-sections document))
    errors))

(defun document-errors (document documents)
  (append
   (let ((source (document-source-path document)))
     (when (and source (string/= source (mirrored-source-path document)))
       (list (format nil "source path should be ~A to match the output ~A"
                     (mirrored-source-path document) (document-output-path document)))))
   (when (eq (document-kind document) :reference)
     (let ((skill (reference-parts (document-id document))))
       (unless (find-document documents :skill skill)
         (list (format nil "reference belongs to missing skill ~S" skill)))))
   (ref-errors document documents)
   (fact-errors document)
   (block-errors document)
   (limit-errors document)))

(defun budget-errors (documents project)
  (let ((budget (and project (project-description-budget project))))
    (when budget
      (let ((used (loop for document in documents
                        when (member (document-kind document) *budgeted-kinds*)
                          sum (utf-8-length (document-option document :description)))))
        (when (> used budget)
          (list (format nil "~@[~A: ~]descriptions use ~D bytes, over :description-budget ~D"
                        (project-source-path project) used budget)))))))

(defun duplicate-errors (documents)
  "Output paths that collide, compared case-insensitively because macOS and Windows file systems
are case-insensitive by default."
  (let ((seen (make-hash-table :test #'equalp)) (errors '()))
    (dolist (document documents)
      (let* ((path (document-output-path document))
             (previous (gethash path seen)))
        (if previous
            (push (format nil "~@[~A: ~]~A is also generated by ~A"
                          (document-source-path document) path (document-source-path previous))
                  errors)
            (setf (gethash path seen) document))))
    (nreverse errors)))

(defun validate (documents &optional project)
  "Every problem in DOCUMENTS and PROJECT as a list of messages, each prefixed with the source
path it concerns. An empty list means the sources can be generated."
  (let ((*facts* (and project (project-facts project))))
    (append
     (duplicate-errors documents)
     (loop for document in documents
           append (mapcar (lambda (message)
                            (format nil "~@[~A: ~]~A" (document-source-path document) message))
                          (document-errors document documents)))
     (unused-fact-errors documents project)
     (budget-errors documents project))))
