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

(defun prose-blocks (markdown)
  "The paragraphs, list items, and headings of MARKDOWN as one string each. Code blocks and tables
are left out."
  (let ((blocks '()) (current '()) (fenced nil))
    (flet ((finish ()
             (when current
               (push (format nil "~{~A~^ ~}" (reverse current)) blocks)
               (setf current '()))))
      (dolist (line (uiop:split-string markdown :separator '(#\Newline)))
        (let ((trimmed (string-trim " " line)))
          (cond ((uiop:string-prefix-p "```" trimmed) (finish) (setf fenced (not fenced)))
                (fenced)
                ((or (zerop (length trimmed)) (char= (char trimmed 0) #\|)) (finish))
                ((char= (char trimmed 0) #\#)
                 (finish)
                 (push (string-left-trim "# " trimmed) blocks))
                ((list-marker-end line)
                 (finish)
                 (push (subseq line (list-marker-end line)) current))
                (t (push trimmed current)))))
      (finish))
    (nreverse blocks)))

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

(defun sentences (block)
  "The sentences of BLOCK, normalized. A sentence ends at a period, question mark, or exclamation
mark, after any closing quotes or brackets, that a space and a capital letter or an opening mark
follow, and not after an abbreviation in *ABBREVIATIONS*. Quotes, brackets, and emphasis around a
sentence are dropped."
  (let ((start 0) (result '()) (length (length block)))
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
                   (push (subseq block start end) result)
                   (setf start end))))
    (when (< start length)
      (push (subseq block start) result))
    (remove "" (mapcar (lambda (sentence)
                         (string-trim "\"'()“”‘’* " (normalized sentence)))
                       result)
            :test #'string=)))

(defun prose-fragments (document)
  (let ((fragments '()))
    (labels ((add (text object) (push (cons text object) fragments))
             (boundary (object) (add (string #\Null) object))
             (parts (items)
               (dolist (item items)
                 (typecase item
                   (rule (parts (rule-body item)))
                   (link (add "[" item) (parts (link-parts item))
                         (add (format nil "](~A)" (let ((*document-path* (document-layout-path document))) (link-href item))) item))
                   (t (add (render-parts (list item)) item)))))
             (visit-block (item)
               (typecase item
                 (item-list (dolist (entry (item-list-items item))
                              (boundary entry)
                              (parts (list-item-parts entry))
                              (dolist (child (list-item-blocks entry)) (visit-block child))))
                 (t (boundary item))))
             (body (items)
               (dolist (item (body-blocks items))
                 (boundary item)
                 (if (listp item) (parts item) (visit-block item))))
             (section (item)
               (boundary item)
               (add (section-title item) (section-title item))
               (body (section-body item))
               (dolist (child (section-children item)) (section child))))
      (when (document-option document :title)
        (add (document-option document :title) (document-option document :title)))
      (body (document-preamble document))
      (dolist (item (document-sections document)) (section item)))
    (nreverse fragments)))
(defun normalized-fragments (fragments)
  (let ((characters (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (origins (make-array 0 :adjustable t :fill-pointer 0))
        (space nil))
    (dolist (fragment fragments)
      (loop for char across (car fragment)
            do (if (member char '(#\Space #\Tab #\Newline #\Return))
                   (setf space (cdr fragment))
                   (progn
                     (when (and space (plusp (length characters)))
                       (vector-push-extend #\Space characters)
                       (vector-push-extend space origins))
                     (setf space nil)
                     (vector-push-extend char characters)
                     (vector-push-extend (cdr fragment) origins)))))
    (values characters origins)))
(defun positioned-sentences (text origins)
  (let ((entries '()))
    (labels ((segment (start end)
               (let* ((raw (subseq text start end))
                      (sentence (string-trim "\"'()“”‘’* " (normalized raw)))
                      (first (position-if-not (lambda (char) (find char "\"'()“”‘’* ")) raw)))
                 (when (and first (plusp (length sentence)))
                   (push (cons sentence (aref origins (+ start first))) entries))))
             (block-sentences (start end)
               (let ((block (subseq text start end)) (begin 0) (length (- end start)))
                 (loop for position from 0 below length
                       when (find (char block position) ".?!")
                         do (let ((finish (or (position-if-not
                                               (lambda (char) (find char "\"')”’*`"))
                                               block :start (1+ position))
                                              length)))
                              (when (and (not (abbreviation-before-p block (1+ position)))
                                         (or (= finish length)
                                             (and (char= (char block finish) #\Space)
                                                  (< (1+ finish) length)
                                                  (let ((next (char block (1+ finish))))
                                                    (or (upper-case-p next) (find next "\"'(`*[“‘"))))))
                                (segment (+ start begin) (+ start finish))
                                (setf begin finish))))
                 (when (< begin length) (segment (+ start begin) end)))))
      (loop for start = 0 then (1+ end)
            for end = (position #\Null text :start start)
            do (block-sentences start (or end (length text)))
            while end))
    (nreverse entries)))
(defun sentence-origin (document sentence)
  (when (source-line document)
    (multiple-value-bind (text origins) (normalized-fragments (prose-fragments document))
      (cdr (find sentence (positioned-sentences text origins) :key #'car :test #'string= :from-end t)))))
(defun document-sentences (document)
  "The distinct sentences of DOCUMENT's paragraphs, list items, and headings, normalized."
  (remove-duplicates (mapcan #'sentences (prose-blocks (render-document document :frontmatter nil)))
                     :test #'string=))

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
                                (source-location (document-source-path document) (sentence-origin document sentence)) (document-label document)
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
                  (body-errors (document-preamble document) "the text before the first section"))))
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
            collect (format nil "~A follows other text without a space, so Claude Code would not run ~
it" shell))))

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
   (claude-reference-errors document documents)
   (substitution-errors document
                        (some (lambda (target)
                                (and (eq (target-format target) :claude-code) (writes-p target document)))
                              targets))
   (shell-position-errors document)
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
       (loop for (kind id phrase) in (project-required-phrases project)
             for position = (position-if (lambda (document)
                                           (and (eq (document-kind document) kind)
                                                (string= (document-id document) id)))
                                         documents)
             if (null position)
               collect (format nil "~@[~A: ~]requires a phrase in missing ~(~A~) ~S" prefix kind id)
             else
               unless (search (normalized phrase) (nth position texts))
                 collect (format nil "~@[~A: ~]~A does not contain the required phrase ~S" prefix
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
