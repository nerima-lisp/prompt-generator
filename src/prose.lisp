(in-package #:prompt-generator)

;;; Checks on the plain text of documents: the strings a writer typed, outside code spans, as
;;; opposed to the text that forms such as REF render. A word character is a letter, a digit,
;;; or an underscore.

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
                          (run cell)))
                 (blockquote (body (blockquote-parts block)))))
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

(defvar *text-origins* (make-hash-table :test #'eq :weakness :key :synchronized t))
(defvar *text-parts* (make-hash-table :test #'eq :weakness :key :synchronized t))
(defun positioned-run-text (parts)
  (let* ((raw (with-output-to-string (out)
                (dolist (part parts)
                  (if (stringp part) (write-string part out) (write-char #\Newline out)))))
         (raw-origins (make-array (length raw)))
         (clean (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
         (origins (make-array 0 :adjustable t :fill-pointer 0))
         (offset 0))
    (dolist (part parts)
      (let ((length (if (stringp part) (length part) 1)))
        (fill raw-origins part :start offset :end (+ offset length))
        (incf offset length)))
    (labels ((put (char index)
               (vector-push-extend char clean)
               (vector-push-extend (aref raw-origins index) origins)))
      (loop with index = 0
            while (< index (length raw))
            do (if (char= (char raw index) #\`)
                   (let* ((end (or (position #\` raw :start index :test-not #'char=) (length raw)))
                          (fence (subseq raw index end))
                          (close (loop for start = (search fence raw :start2 end)
                                       then (search fence raw :start2 (1+ start))
                                       while start
                                       when (let ((after (+ start (length fence))))
                                              (or (= after (length raw)) (char/= (char raw after) #\`)))
                                         return start)))
                     (if close
                         (progn (put #\Space index) (setf index (+ close (length fence))))
                         (loop while (< index end) do (put (char raw index) index) (incf index))))
                   (progn (put (char raw index) index) (incf index)))))
    (let ((text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
          (mapped (make-array 0 :adjustable t :fill-pointer 0))
          (space nil))
      (loop for char across clean
            for origin across origins
            do (cond ((member char '(#\Space #\Tab #\Return)) (setf space origin))
                     (t (when (and space (char/= char #\Newline))
                          (vector-push-extend #\Space text) (vector-push-extend space mapped))
                        (setf space nil)
                        (vector-push-extend (if (char= char #\’) #\' (char-downcase char)) text)
                        (vector-push-extend origin mapped))))
      (setf (gethash text *text-origins*) mapped)
      text)))
(defun text-origin (text position)
  (let* ((parts (gethash text *text-parts*))
         (positioned (and parts (positioned-run-text parts)))
         (origins (and positioned (gethash positioned *text-origins*))))
    (when (and origins (< position (length origins)))
      (aref origins position))))
(defun plain-texts (document)
  "The plain text of each inline run of DOCUMENT, normalized as RUN-TEXT does."
  (mapcar (lambda (parts)
            (let ((text (run-text parts)))
              (setf (gethash text *text-parts*) parts)
              text))
          (inline-runs document)))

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

(defun mention-message (entry)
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
                           do (push (remember-source-line (mention-message (mention-target document entries))
                                                          (source-line (text-origin text start)))
                                    errors)
                              (fill remaining #\Space :start start :end end))
                   (loop for (key . entries) in bare
                         do (dolist (position (whole-word-positions key remaining))
                              (push (remember-source-line (mention-message (mention-target document entries))
                                                          (source-line (text-origin text position)))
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
                                (and error (located-messages (list error) before))))))
(defun reference-and-instruction-errors (document documents targets)
  (let ((links (loop for part in (document-parts document)
                     when (link-p part) collect (link-parts part))))
    (loop for run in (inline-runs document)
          unless (member run links :test #'eq)
            append
            (append
             (multiple-value-bind (text origins)
                 (merge-provenance
                  (mapcar (lambda (part)
                            (if (stringp part) (cons part part) (cons (string #\Null) part)))
                          run))
               (loop for start = (search "references/" text)
                       then (search "references/" text :start2 (1+ start))
                     while start
                     for name-start = (+ start (length "references/"))
                     for end = (search ".md" text :start2 name-start)
                     when (and end (id-segment-p (subseq text name-start end)))
                       append
                       (let* ((path (subseq text start (+ end 3)))
                              (name (subseq text name-start end))
                              (matches (loop for other in documents
                                             when (and (eq (document-kind other) :reference)
                                                       (string= name (nth-value 1 (reference-parts (document-id other)))))
                                               collect (document-id other)))
                              (message (if matches
                                           (format nil "names ~A in plain text; write ~{(link (:reference ~S) ...)~^ or ~}" path matches)
                                           (format nil "names ~A, which no reference generates" path))))
                         (list (remember-source-line message (source-line (aref origins start)))))))
             (loop for (before part) on run
                   when (and (stringp before) (ref-p part) (eq (ref-kind part) :instructions))
                     append
                     (let* ((text (string-right-trim '(#\Space #\Tab #\Newline #\Return) before))
                            (name (find-if (lambda (name) (uiop:string-suffix-p text name))
                                           '("CLAUDE.md" "AGENTS.md"))))
                       (when name
                         (loop for target in targets
                               for actual = (instruction-file (target-format target))
                               when (and (writes-p target document) (string/= name actual))
                                 collect (remember-source-line
                                          (format nil "writes ~A before ref ~S, but ~A writes the instructions as ~A; drop the file name"
                                                  name (ref-title part) (target-label target) actual)
                                          (source-line before))))))))))

;;; Sentence checks over the rendered prose, split and counted as :unique-sentence-words does.

(defun long-sentence-errors (documents project sentence-cache)
  "With :max-sentence-words, every sentence with more words than it allows."
  (let ((limit (and project (project-max-sentence-words project))))
    (when limit
      (loop for document in documents
            append (loop for sentence in (cdr (assoc document sentence-cache :test #'eq))
                         for count = (word-count sentence)
                         when (> count limit)
                           collect (format nil "~@[~A: ~]~A has a sentence of ~D words, over ~
:max-sentence-words ~D: \"~{~A~^ ~}~:[~; ...~]\""
                                           (source-location (document-source-path document) sentence)
                                           (document-label document) count limit
                                           (subseq (uiop:split-string sentence :separator " ")
                                                   0 (min count 12))
                                           (> count 12)))))))

(defun japanese-script-p (character)
  (let ((code (char-code character)))
    (or (<= #x3040 code #x30ff) (<= #x31f0 code #x31ff)
        (<= #x3400 code #x4dbf) (<= #x4e00 code #x9fff)
        (<= #xff66 code #xff9f) (<= #x1aff0 code #x1afff)
        (<= #x1b000 code #x1b16f) (<= #x20000 code #x2a6df)
        (<= #x2a700 code #x2ee5f)
        (<= #x30000 code #x3347f))))

(defun similarity-eligible-p (sentence project)
  (let ((text (similarity-sentence-normalized sentence))
        (chars (project-similar-sentence-chars project))
        (words (project-unique-sentence-words project)))
    (if (and chars (some #'japanese-script-p text))
        (>= (char-count text) chars)
        (and words (>= (word-count text) words)))))

(defun similarity-diagnostics (documents project)
  (let ((percent (and project (project-similar-sentence-percent project))))
    (when percent
      (let* ((units (loop for document in documents
                          append (loop for sentence in (similarity-sentences document)
                                       for text = (similarity-sentence-normalized sentence)
                                       when (similarity-eligible-p sentence project)
                                         collect (cl-text-similarity-kit:make-unit
                                                  :group document :location sentence :text text
                                                  :tokens (similarity-sentence-tokens sentence)))))
             (vector (coerce units 'vector))
             (pairs (cl-text-similarity-kit:search-pairs units :measure :bilingual :scope :all
                                                         :threshold (/ percent 100))))
        (loop for pair in pairs
              collect (make-similarity-diagnostic
                       :first (cl-text-similarity-kit:unit-location (aref vector (cl-text-similarity-kit:pair-first pair)))
                       :second (cl-text-similarity-kit:unit-location (aref vector (cl-text-similarity-kit:pair-second pair)))
                       :shared (cl-text-similarity-kit:pair-shared pair)
                       :union (cl-text-similarity-kit:pair-union pair)))))))

(defun similarity-location (sentence)
  (let ((path (document-source-path (similarity-sentence-document sentence)))
        (line (similarity-sentence-line sentence)))
    (and path (if line (format nil "~A:~D" path line) path))))

(defun similar-sentence-errors (documents project sentence-cache)
  (declare (ignore sentence-cache))
  (loop for diagnostic in (similarity-diagnostics documents project)
        for first = (similarity-diagnostic-first diagnostic)
        for second = (similarity-diagnostic-second diagnostic)
        for document = (similarity-sentence-document first)
        for other = (similarity-sentence-document second)
        for score = (floor (* 100 (similarity-diagnostic-shared diagnostic))
                           (similarity-diagnostic-union diagnostic))
        collect (if (eq document other)
                    (format nil "~@[~A: ~]~A has two sentences ~D% similar, over :similar-sentence-percent ~D: ~S and ~S; keep one"
                            (similarity-location second) (document-label other) score
                            (project-similar-sentence-percent project)
                            (similarity-sentence-text first) (similarity-sentence-text second))
                    (format nil "~@[~A: ~]~A has a sentence ~D% similar to one in ~A, over :similar-sentence-percent ~D: ~S and ~S; keep it in one document and refer to it from the other"
                            (similarity-location second) (document-label other) score (document-label document)
                            (project-similar-sentence-percent project)
                            (similarity-sentence-text second) (similarity-sentence-text first)))))
(defun shared-phrase-units (documents)
  (labels ((unit-for (document parts)
                 (multiple-value-bind (text origins)
                     (merge-provenance
                      (mapcar (lambda (part)
                                (if (stringp part)
                                    (cons part (map 'vector (lambda (index) (cons part index))
                                                    (loop for index below (length part) collect index)))
                                    (cons (string #\Null) (vector nil))))
                              parts))
                   (let ((tokens '()) (sources '()) (starts '()) (ends '())
                         (start nil) (index 0) (length (length text)))
                     (labels ((finish (end)
                                (when start
                                  (push (string-downcase (subseq text start end)) tokens)
                                  (push (car (aref origins start)) sources)
                                  (push (aref origins start) starts)
                                  (let ((last (aref origins (1- end))))
                                    (push (cons (car last) (1+ (cdr last))) ends))
                                  (setf start nil)))
                              (break-at (end)
                                (finish end)
                                (push :break tokens)
                                (push nil sources)
                                (push nil starts)
                                (push nil ends)))
                       (loop while (< index length)
                             for char = (char text index)
                             do (cond
                                  ((char= char #\Null) (break-at index) (incf index))
                                  ((char= char #\`)
                                   (let* ((end (or (position #\` text :start index :test-not #'char=) length))
                                          (fence (subseq text index end))
                                          (close (loop for at = (search fence text :start2 end)
                                                         then (search fence text :start2 (1+ at))
                                                       while (and at (not (position #\Null text :start end :end at)))
                                                       when (let ((after (+ at (length fence))))
                                                              (or (= after length)
                                                                  (char/= (char text after) #\`)))
                                                         return at)))
                                     (finish index)
                                     (if close
                                         (progn (break-at index) (setf index (+ close (length fence))))
                                         (setf index end))))
                                  ((word-char-p char)
                                   (unless start (setf start index))
                                   (incf index))
                                  (t (finish index) (incf index))))
                       (finish length))
                     (let* ((tokens (nreverse tokens))
                            (location (list document tokens (coerce (nreverse sources) 'vector)
                                            (coerce (nreverse starts) 'vector)
                                            (coerce (nreverse ends) 'vector))))
                       (cl-text-similarity-kit:make-unit :group document :location location
                                                          :text "" :tokens tokens)))))
               (units-for (document)
                 (let ((links (loop for part in (document-parts document)
                                    when (link-p part) collect (link-parts part))))
                   (loop for parts in (inline-runs document)
                         unless (member parts links :test #'eq)
                           collect (unit-for document parts)))))
    (loop for document in documents append (units-for document))))
(defun shared-phrase-errors (documents project)
  (let ((minimum (and project (project-shared-phrase-words project))))
    (when minimum
      (let* ((units (shared-phrase-units documents))
             (runs (cl-text-similarity-kit:shared-runs units minimum))
             (pairs (make-hash-table :test #'equal)))
        (dolist (run runs)
          (let* ((first (cl-text-similarity-kit:shared-run-first-location run))
                 (second (cl-text-similarity-kit:shared-run-second-location run)))
            (push run (gethash (cons (first first) (first second)) pairs))))
        (loop for (first . rest) on documents
              append (loop for second in rest
                           for runs = (nreverse (gethash (cons first second) pairs))
                           when runs
                             collect (let* ((run (first runs))
                                            (location (cl-text-similarity-kit:shared-run-second-location run))
                                            (tokens (cl-text-similarity-kit:shared-run-tokens run))
                                            (position (search tokens (second location) :test #'equal))
                                            (source (and position (aref (third location) position))))
                                       (format nil "~@[~A: ~]~A shares ~D run~:P of ~D words with ~A, such as ~S; keep the text in one document and refer to it from the other"
                                               (source-location (document-source-path second) source)
                                               (document-label second) (length runs) minimum
                                               (document-label first) (format nil "~{~A~^ ~}" tokens)))))))))

(defun similarity-clean-blocks (document)
  (loop for run in (similarity-runs document)
        append (mapcar #'similarity-clean (similarity-blocks run))))

(defun same-source-position-p (first second)
  (and first second (eq (car first) (car second)) (= (cdr first) (cdr second))))

(defun word-run-range (run firstp)
  (let* ((location (if firstp (cl-text-similarity-kit:shared-run-first-location run)
                       (cl-text-similarity-kit:shared-run-second-location run)))
         (start (if firstp (cl-text-similarity-kit:shared-run-first-start run)
                    (cl-text-similarity-kit:shared-run-second-start run)))
         (end (+ start (length (cl-text-similarity-kit:shared-run-tokens run)) -1)))
    (cons (aref (fourth location) start) (aref (fifth location) end))))

(defun matching-word-run-p (run first-start first-end second-start second-end)
  (let ((first (word-run-range run t)) (second (word-run-range run nil)))
    (and (same-source-position-p first-start (car first))
         (same-source-position-p first-end (cdr first))
         (same-source-position-p second-start (car second))
         (same-source-position-p second-end (cdr second)))))

(defun shared-character-run (first-blocks second-blocks minimum word-run)
  (flet ((eligible-block-p (block)
           (let ((text (similarity-run-text block)))
             (and (>= (char-count text) minimum)
                  (some #'japanese-script-p text)))))
    (unless (and (some #'eligible-block-p first-blocks)
                 (some #'eligible-block-p second-blocks))
      (return-from shared-character-run nil)))
  (let ((indexes
          (loop for second in second-blocks
                for text = (similarity-run-text second)
                for index = (make-hash-table :test #'equal)
                do (loop for j from 0 to (- (length text) 4)
                         for key = (subseq text j (+ j 4))
                         unless (find #\Null key)
                           do (push j (gethash key index)))
                   (maphash (lambda (key positions) (setf (gethash key index) (nreverse positions))) index)
                collect (cons second index))))
  (dolist (first first-blocks)
    (let ((a (similarity-run-text first)) (a-origins (similarity-run-origins first)))
      (loop for i from 0 to (- (length a) 4)
            for key = (subseq a i (+ i 4))
            do (dolist (indexed indexes)
                 (let* ((second (car indexed)) (b (similarity-run-text second))
                        (b-origins (similarity-run-origins second)))
                   (loop for j in (gethash key (cdr indexed))
                         when (and (char/= (char a i) #\Null)
                                   (char= (char a i) (char b j))
                                   (not (and (plusp i) (plusp j)
                                             (char/= (char a (1- i)) #\Null)
                                             (char= (char a (1- i)) (char b (1- j))))))
                           do (let ((length 0) (count 0) (japanese nil))
                                (loop while (and (< (+ i length) (length a))
                                                 (< (+ j length) (length b))
                                                 (char/= (char a (+ i length)) #\Null)
                                                 (char= (char a (+ i length)) (char b (+ j length))))
                                      do (let ((char (char a (+ i length))))
                                           (unless (member char '(#\Space #\Tab #\Newline #\Return)) (incf count))
                                           (when (japanese-script-p char) (setf japanese t)))
                                         (incf length))
                                (when (and japanese (>= count minimum))
                                  (let* ((first-start (aref a-origins i))
                                         (second-start (aref b-origins j))
                                         (a-last (aref a-origins (+ i length -1)))
                                         (b-last (aref b-origins (+ j length -1)))
                                         (first-end (and a-last (cons (car a-last) (1+ (cdr a-last)))))
                                         (second-end (and b-last (cons (car b-last) (1+ (cdr b-last))))))
                                    (unless (and word-run (matching-word-run-p word-run first-start first-end
                                                                              second-start second-end))
                                      (return-from shared-character-run
                                        (list (subseq a i (+ i length))
                                              (or second-start
                                                  (find-if #'identity b-origins :start j :end (+ j length)))))))))))))))))

(defun shared-character-errors (documents project)
  (let ((minimum (and project (project-shared-phrase-chars project))))
    (when minimum
      (let* ((word-minimum (project-shared-phrase-words project))
             (word-runs (and word-minimum
                             (cl-text-similarity-kit:shared-runs (shared-phrase-units documents) word-minimum)))
             (blocks (mapcar (lambda (document) (cons document (similarity-clean-blocks document))) documents)))
        (loop for (first . rest) on documents
              append (loop for second in rest
                           for word-run = (find-if (lambda (run)
                                                     (and (eq first (first (cl-text-similarity-kit:shared-run-first-location run)))
                                                          (eq second (first (cl-text-similarity-kit:shared-run-second-location run)))))
                                                   word-runs)
                           for match = (shared-character-run (cdr (assoc first blocks :test #'eq))
                                                             (cdr (assoc second blocks :test #'eq)) minimum word-run)
                           when match
                             collect (let* ((origin (second match))
                                            (source (car origin))
                                            (line (and source (source-line source)
                                                       (+ (source-line source) (count #\Newline source :end (cdr origin)))))
                                            (path (document-source-path second)))
                                       (format nil "~@[~A: ~]~A shares a run of at least ~D characters with ~A, such as ~S; keep the text in one document and refer to it from the other"
                                               (and path (if line (format nil "~A:~D" path line) path))
                                               (document-label second) minimum (document-label first) (first match)))))))))

;;; Label sets: a word that labels a status or a class means one thing per set. A label that two
;;; sets share is ambiguous in plain text, and an alias a set avoids stands in for its labels.

(defun label-set-form-errors (document sets)
  "The LABEL, LABELS, and GLOSSARY forms in DOCUMENT that name an undeclared set, the LABEL forms
whose text is not a label of their set, and the GLOSSARY forms of a set without definitions."
  (loop for part in (document-parts document)
        for name = (typecase part
                     (label-use (label-use-set part))
                     (label-list (label-list-set part))
                     (glossary (glossary-set part)))
        for set = (and name (find name sets :key #'label-set-name :test #'string=))
        when name
          append (located-messages (cond ((null set) (list (format nil "~A uses undeclared label set ~S" (document-label document) name))) ((and (label-use-p part) (not (member (label-use-text part) (label-set-labels set) :test #'string-equal))) (list (format nil "~A writes ~S, which is not a label of the set ~S; its ~
labels are ~{~S~^, ~}" (document-label document) (label-use-text part) name (label-set-labels set)))) ((and (glossary-p part) (null (label-set-definitions set))) (list (format nil "~A has (glossary ~S), but the set has no :definitions" (document-label document) name)))) part)))

(defun shared-labels (sets)
  "Each label, normalized, that two or more of SETS hold, with the names of those sets."
  (let ((owners (make-hash-table :test #'equal)) (shared '()))
    (dolist (set sets)
      (dolist (label (label-set-labels set))
        (pushnew (label-set-name set) (gethash (normalized label) owners) :test #'string=)))
    (maphash (lambda (label names)
               (when (rest names) (push (cons label (reverse names)) shared)))
             owners)
    (sort shared #'string< :key #'car)))

(defun plain-label-errors (document sets shared)
  "The shared labels and the avoided aliases that DOCUMENT writes in plain text, one message for
each occurrence."
  (loop for text in (plain-texts document)
        append (append
                (loop for (label . names) in shared
                      append (loop for position in (whole-word-positions label text)
                                   collect (remember-source-line
                                            (format nil "~A writes ~S in plain text, a label of the ~
sets ~{~S~^ and ~}; write (label \"<set>\" ~S) for the one it means, or reword it"
                                                    (document-label document) label names label)
                                            (source-line (text-origin text position)))))
                (loop for set in sets
                      append (loop for (alias reason) in (label-set-avoid set)
                                   append (loop for position in (whole-word-positions (normalized alias) text)
                                                collect (remember-source-line
                                                         (format nil "~A writes ~S, which label set ~S ~
avoids: ~A; use ~{~S~^ or ~}" (document-label document) alias (label-set-name set) reason
                                                                 (label-set-labels set))
                                                         (source-line (text-origin text position)))))))))

(defun label-set-errors (documents project)
  (let ((sets (and project (project-label-sets project)))
        (prefix (and project (project-source-path project))))
    (append
     (loop for document in documents
           append (mapcar (lambda (message)
                            (format nil "~@[~A: ~]~A" (source-location (document-source-path document) message) message))
                          (append (label-set-form-errors document sets)
                                  (when sets
                                    (plain-label-errors document sets (shared-labels sets))))))
     (loop for set in sets
           for name = (label-set-name set)
           for forms = (loop for document in documents
                             append (loop for part in (document-parts document)
                                          when (equal name (typecase part
                                                             (label-use (label-use-set part))
                                                             (label-list (label-list-set part))
                                                             (glossary (glossary-set part))))
                                            collect part))
           when (null forms)
             collect (format nil "~@[~A: ~]label set ~S is not used by any document" (source-location prefix set) name)
           when (and (label-set-definitions set)
                     (/= 1 (count-if #'glossary-p forms)))
             collect (format nil "~@[~A: ~]label set ~S has definitions, so exactly one ~
(glossary ~S) must render them; found ~D" (source-location prefix set) name name (count-if #'glossary-p forms))))))

