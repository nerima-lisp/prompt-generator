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

(defun sections-titled (document title)
  (let ((matches '()))
    (walk-sections (lambda (section)
                     (when (string= (section-title section) title) (push section matches)))
                   (document-sections document))
    matches))

(defun mirrored-source-path (document)
  (let ((output (document-layout-path document)))
    (concatenate 'string (subseq output 0 (- (length output) 3)) ".lisp")))

(defun ref-errors (document documents)
  (loop for part in (document-parts document)
        when (ref-p part)
          append (let ((target (find-document documents (ref-kind part) (ref-id part))))
                   (if (null target)
                       (located-messages (list (format nil "ref to missing ~(~A~) ~S" (ref-kind part) (ref-id part))) part)
                       (let ((count (length (sections-titled target (ref-title part)))))
                         (cond ((= count 1) '())
                               ((zerop count)
                                (located-messages (list (format nil "ref to missing section ~S in ~A" (ref-title part) (document-label target))) part))
                               (t
                                (located-messages (list (format nil "ref to section ~S is ambiguous: ~D sections in ~A" (ref-title part) count (document-label target))) part))))))))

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
          collect (remember-source-line (format nil "fact ~S is not defined in the project" (fact-ref-name part)) (source-line part))))

(defun unused-fact-errors (documents project)
  (when project
    (let ((used (loop for document in documents
                      append (loop for part in (document-parts document)
                                   when (fact-ref-p part) collect (fact-ref-name part)))))
      (loop for entry in (project-facts project) for name = (first entry) unless (member name used :test #'string=) collect (format nil "~@[~A: ~]fact ~S is not used by any document" (source-location (project-source-path project) entry) name)))))

(defun principle-errors (document)
  (loop for part in (document-parts document)
        when (and (principle-ref-p part)
                  (not (assoc (principle-ref-name part) *principles* :test #'string=)))
          collect (remember-source-line (format nil "principle ~S is not declared in the project~@[; the declared name is ~S~]" (principle-ref-name part) (first (assoc (principle-ref-name part) *principles* :test #'string-equal))) (source-line part))))

(defun unused-principle-errors (documents project)
  (when project
    (let ((used (loop for document in documents
                      append (loop for part in (document-parts document)
                                   when (principle-ref-p part) collect (principle-ref-name part)))))
      (loop for entry in (project-principles project) for name = (first entry) unless (member name used :test #'string=) collect (format nil "~@[~A: ~]principle ~S is not cited by any document" (source-location (project-source-path project) entry) name)))))

(defun list-marker-end (line)
  "The position after the list marker that starts LINE, ignoring indentation, or NIL."
  (let* ((start (or (position #\Space line :test-not #'char=) (length line)))
         (digits (or (position-if-not #'digit-char-p line :start start) (length line))))
    (cond ((uiop:string-prefix-p "- " (subseq line start)) (+ start 2))
          ((and (> digits start) (< (1+ digits) (length line))
                (char= (char line digits) #\.) (char= (char line (1+ digits)) #\Space))
           (+ digits 2)))))

(defun merge-provenance (fragments)
  (let ((text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (origins (make-array 0 :adjustable t :fill-pointer 0)))
    (dolist (fragment fragments)
      (loop for char across (car fragment)
            for index from 0
            for source = (cdr fragment)
            do (vector-push-extend char text)
               (vector-push-extend (if (and (vectorp source) (not (stringp source)))
                                       (aref source index) source)
                                   origins)))
    (values text origins)))

(defun document-provenance (document)
  (labels ((separate (groups separator)
             (loop for (group . rest) on groups
                   append (append group (when rest (list (cons separator nil))))))
           (indent (fragments width)
             (multiple-value-bind (text origins) (merge-provenance fragments)
               (let ((result '()) (at-line-start nil))
                 (loop for char across text
                       for source across origins
                       do (when (and at-line-start (char/= char #\Newline))
                            (push (cons (make-string width :initial-element #\Space) source) result))
                          (push (cons (string char) source) result)
                          (setf at-line-start (char= char #\Newline)))
                 (nreverse result))))
           (inline (parts)
             (loop for part in parts
                   append (typecase part
                            (rule (inline (rule-body part)))
                            (link (append (list (cons "[" part))
                                          (if (link-parts part)
                                              (inline (link-parts part))
                                              (list (cons (link-text part) part)))
                                          (list (cons (format nil "](~A)" (link-href part)) part))))
                            (t (list (cons (render-parts (list part)) part))))))
           (render-part (part)
             (typecase part
               (item-list
                (separate
                 (loop for item in (item-list-items part)
                       for number from (item-list-start part)
                       collect (let* ((marker (if (item-list-ordered part)
                                                  (format nil "~D. " number) "- "))
                                      (width (length marker)))
                                 (append (list (cons marker item))
                                         (indent (inline (list-item-parts item)) width)
                                         (loop for child in (list-item-blocks item)
                                               append (append (list (cons (format nil "~%~vA" width "") item))
                                                              (indent (render-part child) width))))))
                 (string #\Newline)))
               (blockquote (body (blockquote-parts part)))
               (t (list (cons (render-block part) part)))))
           (body (parts)
             (separate (mapcar (lambda (part) (if (listp part) (inline part) (render-part part)))
                               (body-blocks parts))
                       (format nil "~%~%")))
           (section (item level)
             (cons (append (list (cons (format nil "~v,,,'#A " level "") item)
                                 (cons (section-title item) (section-title item)))
                           (when (section-body item)
                             (append (list (cons (format nil "~%~%") item))
                                     (body (section-body item)))))
                   (loop for child in (section-children item)
                         append (section child (1+ level))))))
    (let ((*document-path* (document-layout-path document)))
      (merge-provenance
       (append
        (separate (append
                   (when (document-option document :title)
                     (list (list (cons "# " document)
                                 (cons (document-option document :title) (document-option document :title)))))
                   (when (document-preamble document) (list (body (document-preamble document))))
                   (loop for item in (document-sections document) append (section item 2)))
                  (format nil "~%~%"))
        (list (cons (string #\Newline) document)))))))

(defun prose-blocks (markdown &optional origins)
  "The paragraphs, list items, and headings of MARKDOWN as one string each. Code blocks and tables are left out."
  (let ((blocks '()) (maps '()) (current '()) (fenced nil) (offset 0))
    (labels ((piece (line start end)
               (cons (subseq line start end)
                     (and origins (subseq origins (+ offset start) (+ offset end)))))
             (finish ()
               (when current
                 (multiple-value-bind (text map)
                     (merge-provenance
                      (loop for (fragment . rest) on (reverse current)
                            append (append (list fragment) (when rest (list (cons " " nil))))))
                   (push text blocks)
                   (push map maps))
                 (setf current '())))
             (add-block (fragment)
               (push (car fragment) blocks)
               (push (cdr fragment) maps)))
      (dolist (line (uiop:split-string markdown :separator '(#\Newline)))
        (let* ((size (length line))
               (start (or (position #\Space line :test-not #'char=) size))
               (end (1+ (or (position #\Space line :test-not #'char= :from-end t) -1)))
               (trimmed (if (< start end) (subseq line start end) "")))
          (cond ((uiop:string-prefix-p "```" trimmed) (finish) (setf fenced (not fenced)))
                (fenced)
                ((or (zerop (length trimmed)) (char= (char trimmed 0) #\|)) (finish))
                ((char= (char trimmed 0) #\#)
                 (finish)
                 (let ((heading-start (or (position-if-not (lambda (char) (find char "# ")) line :start start) end)))
                   (add-block (piece line heading-start end))))
                ((list-marker-end line) (finish) (push (piece line (list-marker-end line) size) current))
                (t (push (piece line start end) current))))
        (incf offset (1+ (length line))))
      (finish))
    (values (nreverse blocks) (nreverse maps))))

(defun sentences (block &optional origins)
  (loop for (sentence . position) in (cl-text-similarity-kit:sentences-with-positions block)
        do (when origins
             (remember-source-line sentence (source-line (aref origins position))))
        collect sentence))

(defun document-sentences (document)
  "The distinct sentences of DOCUMENT's paragraphs, list items, and headings, normalized."
  (multiple-value-bind (text origins)
      (let ((*quote-markers* nil))
        (if (source-line document)
            (document-provenance document)
            (values (render-document document :frontmatter nil) nil)))
    (multiple-value-bind (blocks maps) (prose-blocks text origins)
      (remove-duplicates
       (loop for block in blocks for map in maps append (sentences block map))
       :test #'string=))))

(defparameter *full-stops* "。！？"
  "Characters that end a sentence in text written without spaces.")

(defparameter *closing-marks* "」』）】"
  "Closing brackets and quotes that stay with the sentence a full stop ends.")

(defun full-stop-pieces (block)
  "BLOCK split after each full stop and the closing marks that follow it, as (start . end) pairs."
  (let ((pieces '()) (start 0) (length (length block)))
    (loop with index = 0
          while (< index length)
          do (if (find (char block index) *full-stops*)
                 (let ((end (1+ index)))
                   (loop while (and (< end length) (find (char block end) *closing-marks*))
                         do (incf end))
                   (push (cons start end) pieces)
                   (setf start end index end))
                 (incf index)))
    (when (< start length) (push (cons start length) pieces))
    (nreverse pieces)))

(defun char-sentences (block &optional origins)
  "The sentences of BLOCK split at full stops as well as where SENTENCES splits, normalized."
  (loop for (start . end) in (full-stop-pieces block)
        append (loop for (sentence . position)
                       in (cl-text-similarity-kit:sentences-with-positions (subseq block start end))
                     do (when origins
                          (remember-source-line sentence
                                                (source-line (aref origins (+ start position)))))
                     collect sentence)))

(defun document-char-sentences (document)
  "The distinct sentences of DOCUMENT's paragraphs, list items, and headings, split at full stops
too, normalized."
  (multiple-value-bind (text origins)
      (let ((*quote-markers* nil))
        (if (source-line document)
            (document-provenance document)
            (values (render-document document :frontmatter nil) nil)))
    (multiple-value-bind (blocks maps) (prose-blocks text origins)
      (remove-duplicates
       (loop for block in blocks for map in maps append (char-sentences block map))
       :test #'string=))))

(defun char-count (sentence)
  "The number of characters in SENTENCE that are not whitespace."
  (count-if-not (lambda (char) (member char '(#\Space #\Tab #\Newline #\Return))) sentence))

(defstruct similarity-run
  (text "" :type string :read-only t)
  (origins #() :type vector :read-only t)
  (identifiers '() :type list :read-only t))
(defstruct similarity-sentence
  (document nil :type (or null document) :read-only t)
  (text "" :type string :read-only t)
  (normalized "" :type string :read-only t)
  (tokens '() :type list :read-only t)
  (line nil :type (or null (integer 1)) :read-only t))
(defstruct similarity-diagnostic
  (first nil :type (or null similarity-sentence) :read-only t)
  (second nil :type (or null similarity-sentence) :read-only t)
  (shared 0 :type (integer 0) :read-only t)
  (union 1 :type (integer 1) :read-only t))

(defun similarity-runs (document)
  (let ((runs '()))
    (labels ((inline (parts)
               (let ((text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
                     (origins (make-array 0 :adjustable t :fill-pointer 0)))
                 (labels ((put (char source offset)
                            (vector-push-extend char text)
                            (vector-push-extend (and source (cons source offset)) origins))
                          (walk (items)
                            (dolist (part items)
                              (typecase part
                                (string (loop for char across part for offset from 0
                                              do (put char part offset)))
                                (rule (walk (rule-body part)))
                                (link (if (link-parts part) (walk (link-parts part))
                                          (put #\Null nil 0)))
                                (t (put #\Null nil 0))))))
                   (walk parts))
                 (push (make-similarity-run :text text :origins origins) runs)))
             (authored-block (part)
               (typecase part
                 (item-list (dolist (item (item-list-items part))
                              (inline (list-item-parts item))
                              (mapc #'authored-block (list-item-blocks item))))
                 (blockquote (body (blockquote-parts part)))))
             (body (parts)
               (dolist (part (body-blocks parts))
                 (if (listp part) (inline part) (authored-block part)))))
      (body (document-preamble document))
      (walk-sections (lambda (section) (body (section-body section))) (document-sections document)))
    (nreverse runs)))

(defun similarity-blocks (run)
  (let ((text (similarity-run-text run)) (origins (similarity-run-origins run))
        (blocks '()) (parts '()) (fenced nil) (table nil) (offset 0))
    (labels ((finish ()
               (when parts
                 (multiple-value-bind (content mapping) (merge-provenance (nreverse parts))
                   (push (make-similarity-run :text content :origins mapping) blocks))
                 (setf parts nil)))
             (add (start end)
               (when parts (push (cons (string #\Newline) (vector nil)) parts))
               (push (cons (subseq text start end) (subseq origins start end)) parts))
             (separator-p (line)
               (and line (find #\- line) (find #\| line)
                    (every (lambda (char) (member char '(#\Space #\Tab #\Return #\| #\: #\-))) line))))
      (loop for (line . remaining) on (uiop:split-string text :separator '(#\Newline))
            do
        (let* ((length (length line))
               (start (or (position-if-not (lambda (char) (member char '(#\Space #\Tab #\Return))) line) length))
               (trimmed (subseq line start))
               (marker (list-marker-end line))
               (fence (when (and (plusp (length trimmed)) (find (char trimmed 0) "`~"))
                        (let ((end (or (position (char trimmed 0) trimmed :test-not #'char=) (length trimmed))))
                          (when (>= end 3) (cons (char trimmed 0) end))))))
          (when (and table (not (find #\| line))) (setf table nil))
          (cond (fenced
                 (when (and fence (char= (car fence) (car fenced)) (>= (cdr fence) (cdr fenced))
                            (every (lambda (char) (member char '(#\Space #\Tab #\Return)))
                                   (subseq trimmed (cdr fence))))
                   (setf fenced nil)))
                (fence (finish) (setf fenced fence))
                (table)
                ((and (find #\| line) (separator-p (first remaining))) (finish) (setf table t))
                ((or (zerop (length trimmed)) (find (char trimmed 0) "#|")) (finish))
                (marker (finish) (add (+ offset marker) (+ offset length)))
                (t (add offset (+ offset length)))))
        (incf offset (1+ (length line))))
      (finish))
    (nreverse blocks)))

(defun similarity-clean (run)
  (let* ((text (similarity-run-text run)) (origins (similarity-run-origins run))
         (clean (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
         (mapped (make-array 0 :adjustable t :fill-pointer 0))
         (identifiers '())
         (length (length text)))
    (labels ((put (index)
               (vector-push-extend (char text index) clean)
               (vector-push-extend (aref origins index) mapped))
             (copy-range (start end)
               (loop for index from start below end do (put index)))
             (closing (start open close)
               (loop with depth = 1 with index = (1+ start)
                     while (< index length)
                     do (let ((char (char text index)))
                          (cond ((char= char #\Null) (return nil))
                                ((char= char #\\) (incf index))
                                ((char= char open) (incf depth))
                                ((char= char close)
                                 (decf depth)
                                 (when (zerop depth) (return index)))))
                        (incf index))))
      (loop with index = 0 while (< index length)
            do (cond
                 ((char= (char text index) #\`)
                  (let* ((end (or (position #\` text :start index :test-not #'char=) length))
                         (fence (subseq text index end))
                         (close (loop for start = (search fence text :start2 end)
                                        then (search fence text :start2 (1+ start))
                                      while start
                                      when (let ((after (+ start (length fence))))
                                             (or (= after length) (char/= (char text after) #\`)))
                                        return start)))
                    (if close
                        (let ((start (length clean)))
                          (copy-range end close)
                          (when (< start (length clean)) (push (cons start (length clean)) identifiers))
                          (setf index (+ close (length fence))))
                        (progn (copy-range index end) (setf index end)))))
                 ((char= (char text index) #\[)
                  (let* ((close (closing index #\[ #\]))
                         (end (and close (< (1+ close) length)
                                   (char= (char text (1+ close)) #\()
                                   (closing (1+ close) #\( #\)))))
                    (if end
                        (progn (copy-range (1+ index) close) (setf index (1+ end)))
                        (progn (put index) (incf index)))))
                 ((find (char text index) "*~") (incf index))
                 (t (put index) (incf index)))))
    (make-similarity-run :text clean :origins mapped :identifiers (nreverse identifiers))))

(defun similarity-tokens (run start end)
  (let ((text (similarity-run-text run)) (tokens '()) (position start))
    (dolist (identifier (similarity-run-identifiers run))
      (when (and (<= start (car identifier)) (<= (cdr identifier) end))
        (setf tokens (nconc tokens (cl-text-similarity-kit:words (subseq text position (car identifier)))))
        (setf tokens (nconc tokens
                            (list (format nil "~C~{~6,'0X~}" (code-char #xE000)
                                          (map 'list #'char-code
                                               (string-downcase (subseq text (car identifier) (cdr identifier))))))))
        (setf position (cdr identifier))))
    (nconc tokens (cl-text-similarity-kit:words (subseq text position end)))))

(defun similarity-sentences (document)
  (let ((result '()) (seen (make-hash-table :test #'equal)))
    (dolist (run (similarity-runs document))
      (dolist (block (similarity-blocks run))
        (let* ((clean (similarity-clean block)) (text (similarity-run-text clean))
               (split-text (substitute #\“ #\「 (substitute #\Space #\Newline text)))
               (origins (similarity-run-origins clean)) (segment-start 0))
          (dolist (identifier (similarity-run-identifiers clean))
            (loop for index from (car identifier) below (cdr identifier)
                  when (find (char split-text index) ".?!。！？")
                    do (setf (char split-text index) #\_)))
          (labels ((segment (start end)
                     (loop for (piece-start . piece-end) in (full-stop-pieces (subseq split-text start end))
                           for base = (+ start piece-start)
                           for piece = (subseq split-text base (+ start piece-end))
                           for positions = (sort (copy-list (cl-text-similarity-kit:sentences-with-positions piece)) #'< :key #'cdr)
                           do (loop for entry in positions
                                    for pos = (cdr entry)
                                    for previous in (cons nil positions)
                                    for next in (append (rest positions) (list nil))
                                    for first = (+ base pos)
                                    for last = (if next (+ base (cdr next)) (+ start piece-end))
                                    for scoring-raw = (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq text first last))
                                    for previous-stop = (and previous
                                                             (position-if (lambda (char) (find char ".?!")) split-text
                                                                          :start (+ base (cdr previous)) :end first :from-end t))
                                    for display-floor = (if previous-stop
                                                            (loop for index from (1+ previous-stop) below first
                                                                  while (find (char text index) '(#\” #\’ #\" #\' #\) #\] #\} #\」 #\』 #\） #\】))
                                                                  finally (return index))
                                                            base)
                                    for raw-start = (loop for index downfrom (1- first) to display-floor
                                                          while (find (char text index) '(#\Space #\Tab #\Newline #\Return #\“ #\‘ #\" #\' #\( #\[ #\{ #\「 #\『 #\（))
                                                          finally (return (1+ index)))
                                    for display-start = (or (position-if-not (lambda (char) (find char '(#\Space #\Tab #\Newline #\Return))) text :start raw-start :end first) first)
                                    for display-end = (if next
                                                          (let ((stop (position-if (lambda (char) (find char ".?!"))
                                                                                   split-text :start first :end last :from-end t)))
                                                            (if stop
                                                                (loop for index from (1+ stop) below last
                                                                      while (find (char text index) '(#\” #\’ #\" #\' #\) #\] #\} #\」 #\』 #\） #\】))
                                                                      finally (return index))
                                                                last))
                                                          last)
                                    for raw = (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq text display-start display-end))
                                    for normalized = (string-trim "\"'()“”‘’* " (cl-text-similarity-kit:normalized scoring-raw))
                                    for origin = (and (< display-start (length origins)) (aref origins display-start))
                                    for source = (car origin)
                                    for line = (and source (source-line source)
                                                    (+ (source-line source) (count #\Newline source :end (cdr origin))))
                                    unless (gethash normalized seen)
                                      do (setf (gethash normalized seen) t)
                                         (push (make-similarity-sentence :document document :text raw
                                                                         :normalized normalized
                                                                         :tokens (similarity-tokens clean first last)
                                                                         :line line) result)))))
            (loop for index from 0 to (length text)
                  when (or (= index (length text)) (char= (char text index) #\Null))
                    do (segment segment-start index) (setf segment-start (1+ index)))))))
    (nreverse result)))

(defun repeated-char-sentence-errors (documents project)
  "With :unique-sentence-chars, every sentence of at least that many characters that two documents
both contain."
  (let ((limit (and project (project-unique-sentence-chars project)))
        (owners (make-hash-table :test #'equal))
        (errors '()))
    (when limit
      (dolist (document documents)
        (dolist (sentence (document-char-sentences document))
          (when (>= (char-count sentence) limit)
            (let ((first (gethash sentence owners)))
              (if first
                  (push (format nil "~@[~A: ~]~A shares a sentence with ~A: ~S; keep it in one ~
document and refer to it from the other"
                                (source-location (document-source-path document) sentence)
                                (document-label document) (document-label first) sentence)
                        errors)
                  (setf (gethash sentence owners) document)))))))
    (nreverse errors)))

(defun word-count (sentence)
  "The number of words in the normalized SENTENCE."
  (1+ (count #\Space sentence)))

(defun repeated-sentence-errors (documents project sentence-cache)
  "With :unique-sentence-words, every sentence of at least that many words that two documents both
contain, which would drift apart when only one of them is edited."
  (let ((limit (and project (project-unique-sentence-words project)))
        (owners (make-hash-table :test #'equal))
        (errors '()))
    (when limit
      (dolist (document documents)
        (dolist (sentence (cdr (assoc document sentence-cache :test #'eq)))
          (when (>= (word-count sentence) limit)
            (let ((first (gethash sentence owners)))
              (if first
                  (push (format nil "~@[~A: ~]~A repeats a sentence of ~A: ~S; keep it in one ~
document and refer to it from the other"
                                (source-location (document-source-path document) sentence) (document-label document)
                                (document-label first) sentence)
                        errors)
                  (setf (gethash sentence owners) document)))))))
    (nreverse errors)))

(defun block-error (text place)
  (when (or (zerop (length text))
            (char= (char text 0) #\Newline)
            (char= (char text (1- (length text))) #\Newline))
    (list (format nil "~A is empty or starts or ends with a line break; blocks are separated by ~
one blank line already" place))))

(defun ordered-marker (line)
  "The number and the position after a numbered-list marker such as \"12.\" at the start of
LINE, or NIL."
  (let ((digits (or (position-if-not #'digit-char-p line) (length line))))
    (when (and (<= 1 digits 9) (< digits (length line)) (find (char line digits) ".)"))
      (values (parse-integer line :end digits) (1+ digits)))))

(defun blank-char-p (char)
  (find char '(#\Space #\Tab)))

(defun markdown-block-syntax (line first)
  "What LINE would start in Markdown as a line of a text block, with the form that writes it
instead, or NIL when it is an ordinary line. FIRST is true for a line that starts a paragraph;
other lines continue one, which a numbered item interrupts only when it is numbered 1."
  (let ((marks (remove-if #'blank-char-p line)))
    (flet ((marker-p (end) (or (= end (length line)) (blank-char-p (char line end)))))
      (cond ((zerop (length line)) nil)
            ((blank-char-p (char line 0))
             "an indented line, which Markdown may read as code or a list continuation")
            ((and (find (char line 0) "-*+") (marker-p 1)) "a list item; write the list with (ul ...)")
            ((multiple-value-bind (number end) (ordered-marker line)
               (and end (marker-p end) (or first (= number 1))))
             "a numbered item; write the list with (ol ...)")
            ((or (uiop:string-prefix-p "~~~" line)
                 (and (uiop:string-prefix-p "```" line)
                      (let ((info (position #\` line :test-not #'char=)))
                        (or (null info) (not (find #\` line :start info))))))
             "a code fence; write the code with (code-block ...)")
            ((or (char= (char line 0) #\|)
                 (and (find #\- marks) (find-if (lambda (char) (find char "|:")) marks)
                      (every (lambda (char) (find char "|:-")) marks)))
             "a table row; write the table with (table ...)")
            ((let ((hashes (or (position #\# line :test-not #'char=) (length line))))
               (and (<= 1 hashes 6) (marker-p hashes)))
             "a heading; write it with (section ...)")
            ((char= (char line 0) #\>) "a block quote")
            ((uiop:string-prefix-p "<!--" line)
             "an HTML comment, which Markdown hides and Claude Code strips from CLAUDE.md")
            ((or (every (lambda (char) (char= char #\=)) marks)
                 (every (lambda (char) (char= char #\-)) marks)
                 (and (>= (length marks) 3) (find (char marks 0) "*_")
                      (every (lambda (char) (char= char (char marks 0))) marks)))
             "a thematic break or a heading underline")))))

(defun text-errors (text place)
  "Problems with TEXT, rendered from inline parts, as one block at PLACE."
  (or (block-error text place)
      (loop for line in (uiop:split-string text :separator '(#\Newline))
            and previous = nil then line
            for first = (or (null previous) (zerop (length previous)))
            for syntax = (markdown-block-syntax line first)
            when syntax
              collect (format nil "~A: line ~S would render as ~A" place line syntax))))

(defun item-errors (item place)
  (let ((text (render-parts (list-item-parts item))))
    (located-messages (append (if (search (format nil "~%~%") text) (list (format nil "~A has a blank line, which would end the list" place)) (text-errors text place)) (loop for block in (list-item-blocks item) append (block-part-errors block place))) item)))

(defun block-part-errors (block place)
  (etypecase block
    (item-list
     (loop for item in (item-list-items block)
           for index from 1
           append (item-errors item (format nil "~A, list item ~D" place index))))
    (code-block
     (block-error (code-block-text block) (format nil "~A, code block" place)))
    (table
     (located-messages (loop for cell in (append (table-columns block) (reduce #'append (table-rows block))) for text = (render-parts cell) unless (notany #'line-break-or-control-p text) collect (format nil "~A: table cell ~S is not one line" place text)) block))
    (blockquote
     (located-messages (body-errors (blockquote-parts block) (format nil "~A, block quote" place)) block))
    (index (block-part-errors (index-table block) place))
    (glossary '())))

(defun body-errors (parts place)
  (loop for block in (body-blocks parts)
        append (if (listp block)
                   (text-errors (render-parts block) place)
                   (block-part-errors block place))))

(defun section-errors (sections level)
  "Heading depth and sibling titles, which Markdown readers and anchors cannot tell apart."
  (loop for (section . rest) on sections
        append (append
                (when (> level 6)
                  (located-messages (list (format nil "section ~S is a level-~D heading; Markdown stops at 6" (section-title section) level)) section))
                (when (find (section-title section) rest :key #'section-title :test #'string=)
                  (located-messages (list (format nil "two sibling sections are titled ~S" (section-title section))) section))
                (section-errors (section-children section) (1+ level)))))

(defun block-errors (document)
  (let ((errors (when (document-preamble document)
                  (located-messages (body-errors (document-preamble document) "the text before the first section") document))))
    (walk-sections (lambda (section)
                     (when (section-body section)
                       (setf errors (append errors
                                            (located-messages (body-errors (section-body section) (format nil "section ~S" (section-title section))) section)))))
                   (document-sections document))
    (append errors (section-errors (document-sections document) 2))))

(defun link-errors (document documents)
  "Document links to missing documents, and links that cross between pages, which sit at the
output root, and the other kinds, which each target writes under its own directory."
  (loop with page-p = (eq (document-kind document) :page)
        for part in (document-parts document)
        for (kind . id) = (and (link-p part) (consp (link-target part)) (link-target part))
        for message = (cond ((null kind) nil)
                            ((not (find-document documents kind id))
                             (format nil "link to missing ~(~A~) ~S" kind id))
                            ((and page-p (not (eq kind :page)))
                             (format nil "a page links only to pages and URLs, not to ~(~A~) ~S" kind id))
                            ((and (not page-p) (eq kind :page))
                             (format nil "links to page ~S, but only a page links to a page" id))
                            (t (link-target-error part (find-document documents kind id))))
        when message
          collect (remember-source-line message (source-line part))))

(defun link-target-error (link target)
  "Why LINK, to the document TARGET, cannot render: a missing or unusable section or title."
  (let ((section (link-section link)) (label (document-label target)))
    (cond (section
           (let ((count (length (sections-titled-in target section))))
             (cond ((zerop count) (format nil "link to missing section ~S in ~A" section label))
                   ((> count 1) (format nil "link to section ~S is ambiguous: ~D sections in ~A"
                                        section count label))
                   ((section-link-problem section)
                    (format nil "cannot link to section ~S of ~A: ~A" section label
                            (section-link-problem section))))))
          ((link-parts link) nil)
          ((null (document-option target :title))
           (format nil "link to ~A has no text, and the page has no :title" label))
          ((find-if (lambda (char) (find char "[]")) (document-option target :title))
           (format nil "cannot use the title of ~A as link text: it contains [ or ]" label)))))

(defun record-link-error (record)
  "Why a link to RECORD's heading cannot be written, or NIL."
  (let ((section (record-section record)))
    (when (and section (section-link-problem (section-title section)))
      (format nil "cannot link to ~A ~S: its heading ~A" (template-name (record-template record))
              (record-id record)
              (subseq (section-link-problem (section-title section)) 10)))))

(defun use-errors (document documents)
  "Uses of missing records, uses outside pages, and links to headings that cannot be addressed."
  (let ((records (all-records documents)) (page-p (eq (document-kind document) :page)))
    (loop for part in (document-parts document)
          when (use-ref-p part)
            append (let ((record (find-record records (use-ref-template part) (use-ref-id part))))
                     (located-messages
                      (cond ((not page-p)
                             (list (format nil "use of ~A ~S stands in ~A; use is for pages"
                                           (use-ref-template part) (use-ref-id part)
                                           (document-label document))))
                            ((and (null record) (not (use-ref-field part)))
                             (list (format nil "use names missing ~A ~S" (use-ref-template part)
                                           (use-ref-id part))))
                            ((and record (record-link-error record))
                             (list (record-link-error record))))
                      part)))))

(defun index-title-error (index record)
  "Why RECORD's title cannot be the link text of INDEX's first column, or NIL."
  (let ((title (record-title record)))
    (when (and (eq (first (first (index-columns index))) :title) title (find-if (lambda (char) (find char "[]")) title))
      (format nil "cannot use the title of ~A ~S as link text: it contains [ or ]"
              (template-name (record-template record)) (record-id record)))))

(defun index-errors (document documents)
  "Indexes outside pages, of missing templates, or that select no use."
  (let ((records (all-records documents)))
    (loop for part in (document-parts document)
          when (index-p part)
            append (let* ((name (index-template-name part))
                          (selected (index-records part records)))
                     (located-messages
                      (cond ((not (eq (document-kind document) :page))
                             (list (format nil "(index ~S) stands in ~A; an index is for pages" name
                                           (document-label document))))
                            ((not (template-p (index-template part)))
                             (list (format nil "(index ~S) names missing template ~S" name name)))
                            ((null selected)
                             (list (format nil "(index ~S) selects no use; check :where" name)))
                            (t (remove nil (mapcar (lambda (record)
                                                     (or (record-link-error record)
                                                         (index-title-error part record)))
                                                   selected))))
                      part)))))

(defun section-use-errors (document)
  "Section uses outside pages."
  (unless (eq (document-kind document) :page)
    (let ((errors '()))
      (walk-sections (lambda (section)
                       (when (section-template section)
                         (push (remember-source-line
                                (format nil "section template ~S is used in ~A; section templates are ~
for pages" (template-name (section-template section)) (document-label document))
                                (source-line section))
                               errors)))
                     (document-sections document))
      (nreverse errors))))

(defun plain-source-link-errors (document)
  "Plain links to the URL of a declared principle, which (principle ...) would cite."
  (flet ((trimmed (url) (if (uiop:string-suffix-p url "/") (subseq url 0 (1- (length url))) url)))
    (loop for part in (document-parts document)
          for url = (and (link-p part) (stringp (link-target part)) (link-target part))
          for principle = (and url (find (trimmed url) *principles*
                                         :key (lambda (entry) (trimmed (second entry)))
                                         :test #'string=))
          when principle
            collect (remember-source-line
                     (format nil "links to ~S, the source of principle ~S; write (principle ~S)"
                             url (first principle) (first principle))
                     (source-line part)))))

(defun shell-position-errors (document)
  "Shell substitutions that follow other text without a space, which Claude Code leaves as text."
  (let ((text (render-document document)))
    (loop for part in (remove-duplicates (remove-if-not (lambda (part)
                                                           (and (substitution-p part)
                                                                (eq (substitution-kind part) :shell)))
                                                         (document-parts document))
                                          :test #'equalp)
          for shell = (render-substitution part)
          when (loop for start = (search shell text) then (search shell text :start2 (1+ start))
                     while start
                     thereis (and (plusp start)
                                  (not (member (char text (1- start)) '(#\Space #\Tab #\Newline)))))
            collect (remember-source-line (format nil "~A follows other text without a space, so Claude Code would not run ~
it" shell) (source-line part)))))

(defun source-location (path object)
  (when path
    (format nil "~A~@[:~D~]" path (source-line object))))

(defun located-messages (messages object)
  (let ((line (source-line object)))
    (dolist (message messages messages) (unless (source-line message) (remember-source-line message line)))))

(defun document-errors (document documents targets titles)
  (append
   (located-messages
    (let ((source (document-source-path document)))
      (when (and source (string/= source (mirrored-source-path document)))
        (list (format nil "source path should be ~A for ~A"
                      (mirrored-source-path document) (document-label document)))))
    document)
   (located-messages
    (when (eq (document-kind document) :reference)
      (let ((skill (reference-parts (document-id document))))
        (unless (find-document documents :skill skill)
          (list (format nil "reference belongs to missing skill ~S" skill)))))
    document)
   (ref-errors document documents)
   (append (ref-name-errors document documents) (reference-and-instruction-errors document documents targets))
   (plain-mention-errors document titles)
   (link-errors document documents)
   (use-errors document documents)
   (index-errors document documents)
   (section-use-errors document)
   (plain-source-link-errors document)
   (located-messages (claude-reference-errors document documents) document)
   (located-messages (substitution-errors document
                        (some (lambda (target)
                                (and (eq (target-format target) :claude-code) (writes-p target document)))
                              targets)) document)
   (located-messages (shell-position-errors document) document)
   (fact-errors document)
   (principle-errors document)
   (block-errors document)
   (located-messages (limit-errors document) document)))

(defun budget-errors (documents project)
  (let ((budget (and project (project-description-budget project))))
    (when budget
      (let ((used (loop for document in documents
                        when (member (document-kind document) *budgeted-kinds*)
                          sum (utf-8-length (document-option document :description)))))
        (when (> used budget)
          (list (format nil "~@[~A: ~]descriptions use ~D bytes, over :description-budget ~D"
                        (source-location (project-source-path project) project) used budget)))))))

(defun duplicate-errors (documents)
  "Documents of one kind whose ids collide, compared case-insensitively because macOS and Windows
file systems are case-insensitive by default."
  (let ((seen (make-hash-table :test #'equalp)) (errors '()))
    (dolist (document documents)
      (let* ((path (document-layout-path document))
             (previous (gethash path seen)))
        (if previous
            (push (format nil "~@[~A: ~]~A is also defined by ~A"
                          (source-location (document-source-path document) document)
                          (document-label document) (document-source-path previous))
                  errors)
            (setf (gethash path seen) document))))
    (nreverse errors)))

(defun phrase-errors (documents project)
  "Required phrases a document lacks and forbidden phrases a document contains."
  (when project
    (let ((prefix (project-source-path project))
          (texts (mapcar (lambda (document) (normalized (render-document document))) documents)))
      (append
       (loop for entry in (project-required-phrases project)
             for (kind id phrase) = entry
             for position = (position-if (lambda (document)
                                           (and (eq (document-kind document) kind)
                                                (string= (document-id document) id)))
                                         documents)
             if (null position)
               collect (format nil "~@[~A: ~]requires a phrase in missing ~(~A~) ~S"
                               (source-location prefix entry) kind id)
             else
               unless (search (normalized phrase) (nth position texts))
                 collect (format nil "~@[~A: ~]~A does not contain the required phrase ~S"
                                 (source-location prefix entry)
                                 (document-label (nth position documents)) phrase))
       (loop for phrase in (project-forbidden-phrases project)
             append (forbidden-phrase-errors phrase documents texts prefix))))))

(defun forbidden-phrase-errors (phrase documents texts prefix)
  "The documents that contain PHRASE without an exception, and the exceptions that name a missing
document or one that no longer contains PHRASE. TEXTS are the documents' normalized renderings."
  (let ((key (normalized (forbidden-phrase-text phrase)))
        (exceptions (forbidden-phrase-exceptions phrase)))
    (flet ((contains-p (text) (whole-word-positions key text))
           (excepted-p (document)
             (find-if (lambda (exception)
                        (and (eq (first exception) (document-kind document))
                             (string= (second exception) (document-id document))))
                      exceptions)))
      (append
       (loop for document in documents
             for text in texts
             when (and (not (excepted-p document)) (contains-p text))
               collect (format nil "~@[~A: ~]~A contains the forbidden phrase ~S~@[: ~A~]" (source-location prefix phrase) (document-label document) (forbidden-phrase-text phrase) (forbidden-phrase-reason phrase)))
       (loop for (kind id) in exceptions
             for position = (position-if (lambda (document)
                                           (and (eq (document-kind document) kind)
                                                (string= (document-id document) id)))
                                         documents)
             if (null position)
               collect (format nil "~@[~A: ~]the forbidden phrase ~S excepts missing ~(~A~) ~S" (source-location prefix phrase) (forbidden-phrase-text phrase) kind id)
             else
               unless (contains-p (nth position texts))
                 collect (format nil "~@[~A: ~]the forbidden phrase ~S excepts ~A, which no longer ~
contains it; remove the exception" (source-location prefix phrase) (forbidden-phrase-text phrase) (document-label (nth position documents))))))))

(defun validate (documents &optional project)
  "Every problem in DOCUMENTS and PROJECT as a list of messages, each prefixed with the source
path it concerns. An empty list means the sources can be generated."
  (with-project-values (project documents)
    (let ((titles (section-title-index documents))
          (sentence-cache
            (when (and project (or (project-unique-sentence-words project)
                                   (project-max-sentence-words project)))
              (mapcar (lambda (document) (cons document (document-sentences document))) documents))))
      (append
       (duplicate-errors documents)
       (loop for document in documents
             append (mapcar (lambda (message)
                              (format nil "~@[~A: ~]~A"
                                      (source-location (document-source-path document) message) message))
                            (document-errors document documents (project-target-list project)
                                             titles)))
       (unused-fact-errors documents project)
       (unused-principle-errors documents project)
       (repeated-sentence-errors documents project sentence-cache)
       (repeated-char-sentence-errors documents project)
       (long-sentence-errors documents project sentence-cache)
       (similar-sentence-errors documents project sentence-cache)
       (shared-phrase-errors documents project)
       (shared-character-errors documents project)
       (budget-errors documents project)
       (rule-errors documents project)
       (structure-errors documents project)
       (target-errors documents project)
       (phrase-errors documents project)
       (label-set-errors documents project)
       (template-errors documents)
       (guarded-fact-errors documents project)
       (guarded-exception-errors documents project)
       (fact-relation-errors project)))))
