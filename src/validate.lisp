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
                                          (inline (link-parts part))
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

(defparameter *abbreviations* '("e.g." "i.e." "vs." "etc." "cf.")
  "Abbreviations whose period does not end a sentence.")

(defun abbreviation-before-p (block end)
  "True when the text of BLOCK before END is one of *ABBREVIATIONS* as a whole word."
  (some (lambda (abbreviation)
          (let ((start (- end (length abbreviation))))
            (and (>= start 0)
                 (string-equal abbreviation block :start2 start :end2 end)
                 (or (zerop start) (not (alpha-char-p (char block (1- start))))))))
        *abbreviations*))

(defun sentences (block &optional origins)
  "The normalized sentences of BLOCK, with their source lines when ORIGINS are supplied."
  (let ((start 0) (result '()) (length (length block)))
    (labels ((add-sentence (end)
               (let* ((raw (subseq block start end))
                      (sentence (string-trim "\"'()“”‘’* " (normalized raw)))
                      (first (position-if-not
                              (lambda (char) (find char "\"'()“”‘’* " ))
                              raw)))
                 (unless (string= sentence "")
                   (when (and origins first)
                     (remember-source-line sentence (source-line (aref origins (+ start first)))))
                   (push sentence result)))))
      (loop for position from 0 below length
            when (find (char block position) ".?!")
              do (let ((end (or (position-if-not (lambda (char) (find char "\"')”’*`")) block
                                                 :start (1+ position))
                                length)))
                   (when (and (not (abbreviation-before-p block (1+ position)))
                              (or (= end length)
                                  (and (char= (char block end) #\Space)
                                       (< (1+ end) length)
                                       (let ((next (char block (1+ end))))
                                         (or (upper-case-p next) (find next "\"'(`*[“‘"))))))
                     (add-sentence end)
                     (setf start end))))
      (when (< start length) (add-sentence length)))
    result))

(defun document-sentences (document)
  "The distinct sentences of DOCUMENT's paragraphs, list items, and headings, normalized."
  (multiple-value-bind (text origins)
      (if (source-line document)
          (document-provenance document)
          (values (render-document document :frontmatter nil) nil))
    (multiple-value-bind (blocks maps) (prose-blocks text origins)
      (remove-duplicates
       (loop for block in blocks for map in maps append (sentences block map))
       :test #'string=))))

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
  (loop for part in (document-parts document)
        when (and (link-p part) (consp (link-target part))
                  (not (find-document documents (car (link-target part)) (cdr (link-target part)))))
          collect (remember-source-line (format nil "link to missing ~(~A~) ~S" (car (link-target part)) (cdr (link-target part))) (source-line part))))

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
   (ref-name-errors document documents)
   (plain-mention-errors document titles)
   (link-errors document documents)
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

(defun normalized (text)
  "TEXT in lower case with each run of whitespace reduced to one space, so that a phrase matches
however the Markdown wraps it."
  (string-trim " "
               (with-output-to-string (out)
                 (let ((space nil))
                   (loop for char across text
                         do (if (member char '(#\Space #\Tab #\Newline #\Return))
                                (setf space t)
                                (progn (when space (write-char #\Space out))
                                       (setf space nil)
                                       (write-char (char-downcase char) out))))))))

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
  (with-project-values (project)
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
       (long-sentence-errors documents project sentence-cache)
       (similar-sentence-errors documents project sentence-cache)
       (budget-errors documents project)
       (rule-errors documents project)
       (structure-errors documents project)
       (target-errors documents project)
       (phrase-errors documents project)
       (label-set-errors documents project)))))
