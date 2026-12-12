(in-package #:prompt-generator)

;;; Checks on the plain text of documents: the strings a writer typed, outside code spans, as
;;; opposed to the text that forms such as REF render. A word character is a letter, a digit,
;;; or an underscore.

(defun word-char-p (char)
  (or (alphanumericp char) (char= char #\_)))

(defun inline-runs (document)
  "Every list of inline parts in DOCUMENT whose strings render next to each other: each run of
inline parts in a body, the parts of each list item, each table cell, and the body of each rule
and the text of each link inside them."
  (let ((runs '()))
    (labels ((run (parts)
               (push parts runs)
               (dolist (part parts)
                 (typecase part
                   (rule (run (rule-body part)))
                   (link (run (link-parts part))))))
             (block-runs (block)
               (typecase block
                 (item-list (dolist (item (item-list-items block))
                              (run (list-item-parts item))
                              (mapc #'block-runs (list-item-blocks item))))
                 (table (dolist (cell (append (table-columns block)
                                              (reduce #'append (table-rows block))))
                          (run cell)))))
             (body (parts)
               (dolist (block (body-blocks parts))
                 (if (listp block) (run block) (block-runs block)))))
      (body (document-preamble document))
      (walk-sections (lambda (section) (body (section-body section))) (document-sections document)))
    (nreverse runs)))

(defun without-code-spans (text)
  "TEXT with each Markdown code span replaced by a space. A run of backticks that no run of the
same length closes stays as text."
  (with-output-to-string (out)
    (let ((index 0) (length (length text)))
      (loop while (< index length)
            do (let ((char (char text index)))
                 (if (char= char #\`)
                     (let* ((run-end (or (position #\` text :start index :test-not #'char=) length))
                            (fence (subseq text index run-end))
                            (close (loop for start = (search fence text :start2 run-end)
                                           then (search fence text :start2 (1+ start))
                                         while start
                                         when (let ((after (+ start (length fence))))
                                                (or (= after length) (char/= (char text after) #\`)))
                                           return start)))
                       (cond (close (write-char #\Space out)
                                    (setf index (+ close (length fence))))
                             (t (write-string fence out)
                                (setf index run-end))))
                     (progn (write-char char out) (incf index))))))))

(defun run-text (parts)
  "The plain text of the inline PARTS, normalized, with a line break standing for each part that
is not a string and with code spans removed."
  (normalized-keeping-breaks
   (without-code-spans
    (with-output-to-string (out)
      (dolist (part parts)
        (if (stringp part)
            (write-string part out)
            (write-char #\Newline out)))))))

(defun normalized-keeping-breaks (text)
  "TEXT in lower case with curly apostrophes made straight and each run of spaces and tabs
reduced to one space. Line breaks are kept, so that text either side of a form never joins."
  (with-output-to-string (out)
    (let ((space nil))
      (loop for char across text
            do (cond ((member char '(#\Space #\Tab #\Return)) (setf space t))
                     (t (when (and space (char/= char #\Newline)) (write-char #\Space out))
                        (setf space nil)
                        (write-char (if (char= char #\’) #\' (char-downcase char)) out)))))))

(defun plain-texts (document)
  "The plain text of each inline run of DOCUMENT, normalized as RUN-TEXT does."
  (mapcar #'run-text (inline-runs document)))

(defun whole-word-positions (phrase text)
  "The start of each occurrence of PHRASE in TEXT that no word character directly precedes or
follows. PHRASE and TEXT are normalized; a space in PHRASE also matches a line break."
  (let ((length (length phrase)))
    (when (plusp length)
      (loop for start = (search-spanning phrase text 0) then (search-spanning phrase text (1+ start))
            while start
            when (and (or (zerop start) (not (word-char-p (char text (1- start))))
                          (not (word-char-p (char phrase 0))))
                      (let ((end (+ start length)))
                        (or (= end (length text)) (not (word-char-p (char text end)))
                            (not (word-char-p (char phrase (1- length)))))))
              collect start))))

(defun search-spanning (phrase text start)
  "The position of PHRASE in TEXT at or after START, where a space in PHRASE also matches a line
break in TEXT."
  (search phrase text :start2 start
                      :test (lambda (a b) (or (char= a b) (and (char= a #\Space) (char= b #\Newline))))))

;;; FR: a section named in plain text instead of with REF is not checked when the section is
;;; renamed.

(defun section-title-index (documents)
  "A table from each normalized section title to the documents that have a section so titled,
in document order, each as (document . title)."
  (let ((index (make-hash-table :test #'equal)))
    (dolist (document (reverse documents) index)
      (walk-sections (lambda (section)
                       (let ((key (normalized (section-title section))))
                         (unless (find document (gethash key index) :key #'car)
                           (push (cons document (section-title section)) (gethash key index)))))
                     (reverse (document-sections document))))))

(defun quoted-spans (text)
  "Each quoted string in TEXT as (start end), where START is the opening quote and END is just
after the closing one. Straight double quotes pair in order; curly quotes pair open to close."
  (let ((spans '()) (index 0))
    (loop
      (let ((open (position-if (lambda (char) (find char "\"“")) text :start index)))
        (unless open (return (nreverse spans)))
        (let ((close (position (if (char= (char text open) #\") #\" #\”) text :start (1+ open))))
          (unless close (return (nreverse spans)))
          (push (list open (1+ close)) spans)
          (setf index (1+ close)))))))

(defun mention-message (document entry)
  (destructuring-bind (target . title) entry
    (format nil "names section ~S of ~A in plain text; write (ref :~(~A~) ~S ~S)"
            title (document-label target) (document-kind target) (document-id target) title)))

(defun mention-target (document entries)
  "The entry of ENTRIES for DOCUMENT itself when it has the section, or else the first."
  (or (find document entries :key #'car) (first entries)))

(defun plain-mention-errors (document index)
  "Section titles that DOCUMENT writes in quotes, and titles containing an underscore that it
writes bare, in its plain text."
  (let ((bare (let ((titles '()))
                (maphash (lambda (key entries)
                           (when (find #\_ key) (push (cons key entries) titles)))
                         index)
                (sort titles #'string< :key #'car))))
    (loop for text in (plain-texts document)
          append (let ((remaining (copy-seq text)) (errors '()))
                   (loop for (start end) in (quoted-spans text)
                         for entries = (gethash (normalized (subseq text (1+ start) (1- end))) index)
                         when entries
                           do (push (mention-message document (mention-target document entries))
                                    errors)
                              (fill remaining #\Space :start start :end end))
                   (loop for (key . entries) in bare
                         do (dolist (position (whole-word-positions key remaining))
                              (declare (ignore position))
                              (push (mention-message document (mention-target document entries))
                                    errors)))
                   (nreverse errors)))))

;;; FR: the name a writer gives a ref's document, as in "the testing skill's" before the ref,
;;; is plain text that no other check reads.

(defparameter *kind-words* '(("skill's" . :skill) ("skill," . :skill) ("command's" . :command)
                             ("agent's" . :agent))
  "Words that name a ref's kind in the text directly before it.")

(defun name-char-p (char)
  (or (alphanumericp char) (find char "._-/")))

(defun name-before (text end)
  "The run of name characters in TEXT that ends at END, or NIL."
  (let ((start (or (position-if-not #'name-char-p text :end end :from-end t) -1)))
    (when (< (1+ start) end)
      (subseq text (1+ start) end))))

(defun ref-name-error (text ref documents)
  "Why the document name that TEXT ends with does not match REF, or NIL. TEXT is normalized."
  (let* ((text (string-right-trim '(#\Space #\Newline) text))
         (word (find-if (lambda (entry)
                          (let ((suffix (concatenate 'string " " (car entry))))
                            (uiop:string-suffix-p text suffix)))
                        *kind-words*)))
    (if word
        (let ((name (name-before text (- (length text) (length (car word)) 1))))
          (when (and name
                     (or (string/= name (ref-id ref)) (not (eq (cdr word) (ref-kind ref)))))
            (format nil "calls the ~(~A~) of ref ~S \"~A ~A\"; the ref names ~(~A~) ~S"
                    (ref-kind ref) (ref-title ref) name (car word) (ref-kind ref) (ref-id ref))))
        (when (uiop:string-suffix-p text "'s")
          (let ((name (name-before text (- (length text) 2))))
            (when (and name
                       (find name documents :key #'document-id :test #'string=)
                       (string/= name (ref-id ref)))
              (format nil "calls the ~(~A~) of ref ~S \"~A's\"; the ref names ~(~A~) ~S"
                      (ref-kind ref) (ref-title ref) name (ref-kind ref) (ref-id ref))))))))

(defun ref-name-errors (document documents)
  (loop for run in (inline-runs document)
        append (loop for (before part) on run
                     when (and (stringp before) (ref-p part))
                       append (let ((error (ref-name-error (substitute #\Space #\Newline
                                                                       (normalized-keeping-breaks before))
                                                           part documents)))
                                (and error (list error))))))
