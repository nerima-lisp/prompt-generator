(in-package #:prompt-generator)

;;; Mutation analysis of the checks: seed a defect of a known class into valid source forms, parse
;;; and validate the result. A defect of a targeted class is caught when the check it targets reports
;;; it; any other defect is caught when validation reports any problem.
;;; Mutants are built from the forms in memory, in source order, without randomness.

(defun source-symbol (name)
  (intern name '#:prompt-generator.source))

(defun leading-options (list)
  "The leading keyword-value pairs of LIST, and the rest."
  (let ((options '()))
    (loop while (and (keywordp (first list)) (rest list))
          do (push (pop list) options)
             (push (pop list) options))
    (values (nreverse options) list)))

(defun with-body (form head-length function)
  "FORM with FUNCTION applied to its body: what follows the first HEAD-LENGTH elements and the
keyword options after them."
  (multiple-value-bind (options body) (leading-options (nthcdr head-length form))
    (append (subseq form 0 head-length) options (funcall function body))))

(defun map-part-lists (function form)
  "FORM, a document form, with FUNCTION applied to every list of parts in it, outermost first.
FUNCTION returns the list to use instead. The strings inside forms such as ref and code-block
are arguments, not parts, and are left alone."
  (labels ((parts (list)
             (mapcar #'part (funcall function list)))
           (cells (list)
             (mapcar (lambda (cell)
                       (if (operator-name-p cell "CELL") (cons (first cell) (parts (rest cell))) cell))
                     (parts list)))
           (part (item)
             (cond ((or (operator-name-p item "SECTION") (operator-name-p item "LINK"))
                    (list* (first item) (second item) (parts (cddr item))))
                   ((operator-name-p item "RULE") (with-body item 2 #'parts))
                   ((operator-name-p item "ITEM") (cons (first item) (parts (rest item))))
                   ((or (operator-name-p item "UL") (operator-name-p item "OL"))
                    (with-body item 1 #'parts))
                   ((operator-name-p item "TABLE")
                    (multiple-value-bind (options rows) (leading-options (rest item))
                      (list* (first item)
                             (append (loop for (key value) on options by #'cddr
                                           collect key
                                           collect (if (eq key :columns) (cells value) value))
                                     (mapcar (lambda (row)
                                               (if (operator-name-p row "ROW")
                                                   (cons (first row) (cells (rest row)))
                                                   row))
                                             rows)))))
                   (t item))))
    (with-body form 2 #'parts)))

(defun edit-nth (n predicate edit form)
  "FORM with EDIT applied to the Nth position, counted from 0 across all part lists, at which
PREDICATE holds. PREDICATE and EDIT receive a part list and an index into it; EDIT returns the
new list. Returns the new form and whether the position existed."
  (let ((seen 0) (done nil))
    (values (map-part-lists (lambda (list)
                              (if done
                                  list
                                  (loop for index from 0 below (length list)
                                        when (funcall predicate list index)
                                          do (when (= seen n)
                                               (setf done t)
                                               (return (funcall edit list index)))
                                             (incf seen)
                                        finally (return list))))
                            form)
            done)))

(defun count-sites (predicate form)
  (let ((count 0))
    (map-part-lists (lambda (list)
                      (loop for index from 0 below (length list)
                            when (funcall predicate list index) do (incf count))
                      list)
                    form)
    count))

(defun replace-at (list index &rest items)
  (append (subseq list 0 index) items (nthcdr (1+ index) list)))

(defun inline-item-p (item)
  (or (stringp item)
      (and (consp item)
           (not (some (lambda (name) (operator-name-p item name))
                      '("SECTION" "UL" "OL" "CODE-BLOCK" "SHELL-BLOCK" "TABLE" "GLOSSARY"))))))

(defun insert-paragraph (form parts)
  "FORM with PARTS appended as a new paragraph to the last text block of its first section, or of
its preamble when it has no section."
  (flet ((append-paragraph (body)
           (let* ((end (or (position-if (lambda (item) (operator-name-p item "SECTION")) body)
                           (length body)))
                  (last (and (plusp end) (nth (1- end) body))))
             (append (subseq body 0 end)
                     (if (inline-item-p last) (cons (format nil "~%~%") parts) parts)
                     (nthcdr end body)))))
    (with-body form 2
      (lambda (body)
        (let ((section (position-if (lambda (item) (operator-name-p item "SECTION")) body)))
          (if section
              (replace-at body section
                          (let ((form (nth section body)))
                            (list* (first form) (second form) (append-paragraph (cddr form)))))
              (append-paragraph body)))))))

(defun rename-section (form title)
  "FORM with the first section titled TITLE renamed."
  (let ((done nil))
    (labels ((walk (item)
               (cond ((and (not done) (operator-name-p item "SECTION") (equal (second item) title))
                      (setf done t)
                      (list* (first item) (format nil "~A (renamed)" title) (cddr item)))
                     ((operator-name-p item "SECTION")
                      (list* (first item) (second item) (mapcar #'walk (cddr item))))
                     (t item))))
      (with-body form 2 (lambda (body) (mapcar #'walk body))))))

;;; A mutant is (class label description entries): the mutated source ENTRIES, each
;;; (label . form), with the document it changed and what it did.

(defstruct (mutant-class (:constructor make-mutant-class (name targeted enabled build)))
  "A class of seeded defects. TARGETED, for a class aimed at one check, is a fragment of that
check's messages. ENABLED tells, from the parsed sources, whether the checks it targets are active;
BUILD returns the class's mutants, at most LIMIT of them."
  (name "" :type string :read-only t)
  (targeted nil :type (or null string) :read-only t)
  (enabled nil :read-only t)
  (build nil :read-only t))

(defun document-entries (entries)
  "The entries of ENTRIES that hold documents, with their positions."
  (loop for (label . form) in entries
        for position from 0
        unless (or (operator-name-p form "PROJECT") (operator-name-p form "TEMPLATE"))
          collect (list position label form)))

(defun mutate-entry (entries position form)
  (replace-at entries position (cons (car (nth position entries)) form)))

(defun part-mutants (class entries limit predicate edit describe)
  "One mutant for every site where PREDICATE holds, in source order, up to LIMIT."
  (let ((mutants '()))
    (loop for (position label form) in (document-entries entries)
          do (dotimes (n (count-sites predicate form))
               (when (>= (length mutants) limit) (return))
               (let* ((description nil)
                      (mutated (edit-nth n predicate
                                         (lambda (list index)
                                           (setf description (funcall describe list index))
                                           (funcall edit list index))
                                         form)))
                 (push (list class label description (mutate-entry entries position mutated))
                       mutants))))
    (nreverse mutants)))

(defun insertion-mutants (class entries limit texts)
  "One mutant for each (document-position parts description) in TEXTS, up to LIMIT, inserting
PARTS as a new paragraph of that document."
  (loop for (position parts description) in texts
        for count from 0 below limit
        for (label . form) = (nth position entries)
        collect (list class label description
                      (mutate-entry entries position (insert-paragraph form parts)))))

(defun next-document-position (entries position)
  "The position of the next document after POSITION in source order, wrapping around to the
first."
  (let ((positions (mapcar #'first (document-entries entries))))
    (or (find-if (lambda (other) (> other position)) positions)
        (first positions))))

(defun first-word (string words)
  "The position of the earliest whole-word occurrence in STRING of one of WORDS, ignoring case,
and that word."
  (let ((best nil) (best-word nil))
    (dolist (word words)
      (let ((position (first (whole-word-positions word (string-downcase string)))))
        (when (and position (or (null best) (< position best)))
          (setf best position best-word word))))
    (values best best-word)))

(defun ref-form-p (item)
  (operator-name-p item "REF"))

(defun ref-name-site (list index documents)
  "When the part at INDEX of LIST is a ref that the string before it names, as in \"the testing
skill's \", the start of that name in the string and the id of another document of the ref's
kind to name instead."
  (let ((ref (nth index list)) (before (and (plusp index) (nth (1- index) list))))
    (when (and (ref-form-p ref) (keywordp (second ref)) (stringp before))
      (let* ((text (string-right-trim " " (substitute #\Space #\Newline before)))
             (suffix (format nil " ~(~A~)'s" (second ref)))
             (end (- (length text) (length suffix)))
             (name (and (uiop:string-suffix-p text suffix) (name-before text end)))
             (other (and name
                         (find-if (lambda (document)
                                    (and (eq (document-kind document) (second ref))
                                         (string-not-equal (document-id document) name)))
                                  documents))))
        (when other
          (values (- end (length name)) (length name) (document-id other)))))))

(defun replace-principle (form n principles)
  "FORM with its Nth (principle ...) outside link text replaced by a plain link to the
principle's URL, and the principle's name; NIL when there is no Nth one."
  (let ((seen 0) (name nil))
    (labels ((walk (item)
               (cond ((atom item) item)
                     ((operator-name-p item "LINK") item)
                     ((and (operator-name-p item "PRINCIPLE") (stringp (second item))
                           (assoc (second item) principles :test #'string=))
                      (if (and (null name) (= seen n))
                          (progn (setf name (second item))
                                 (remember-source-line
                                  (list (source-symbol "LINK")
                                        (second (assoc (second item) principles :test #'string=))
                                        (second item))
                                  (source-line item)))
                          (progn (incf seen) item)))
                     (t (let ((walked (mapcar #'walk item)))
                          (if (source-line item) (remember-source-line walked (source-line item)) walked))))))
      (let ((result (walk form)))
        (values result name)))))

(defun mutant-classes ()
  (list
   (make-mutant-class
    "renamed-section" "ref to missing section" (constantly t)
    (lambda (entries documents project limit)
      (declare (ignore project))
      (let ((targets '()))
        (loop for (nil nil form) in (document-entries entries)
              do (map-part-lists (lambda (list)
                                   (dolist (item list list)
                                     (when (and (ref-form-p item) (fourth item))
                                       (pushnew (rest item) targets :test #'equal))))
                                 form))
        (loop for (kind id title) in (reverse targets)
              for document = (find-document documents kind id)
              for template = (and document (document-template document))
              for position = (and document
                                  (not (and template
                                            (member title (template-sections template)
                                                    :test #'string=)))
                                  (position (document-source-path document) entries
                                            :key #'car :test #'equal))
              when position
                count t into count
              while (<= count limit)
              when position
                collect (list "renamed-section" (car (nth position entries))
                              (format nil "renamed section ~S" title)
                              (mutate-entry entries position
                                            (rename-section (cdr (nth position entries)) title)))))))
   (make-mutant-class
    "plain-mention" "in plain text; write (ref" (constantly t)
    (lambda (entries documents project limit)
      (declare (ignore documents project))
      (part-mutants "plain-mention" entries limit
                    (lambda (list index)
                      (and (ref-form-p (nth index list)) (fourth (nth index list))))
                    (lambda (list index)
                      (replace-at list index (format nil "\"~A\"" (fourth (nth index list)))))
                    (lambda (list index)
                      (format nil "wrote ref ~S as quoted text" (fourth (nth index list)))))))
   (make-mutant-class
    "wrong-ref-name" "; the ref names " (constantly t)
    (lambda (entries documents project limit)
      (declare (ignore project))
      (part-mutants "wrong-ref-name" entries limit
                    (lambda (list index) (ref-name-site list index documents))
                    (lambda (list index)
                      (multiple-value-bind (start length other) (ref-name-site list index documents)
                        (let ((before (nth (1- index) list)))
                          (replace-at list (1- index)
                                      (concatenate 'string (subseq before 0 start) other
                                                   (subseq before (+ start length)))))))
                    (lambda (list index)
                      (format nil "named another document before ref ~S" (fourth (nth index list)))))))
   (make-mutant-class
    "plain-reference-path" "names references/"
    (lambda (documents project)
      (declare (ignore project))
      (some (lambda (document)
              (some (lambda (part)
                      (and (link-p part) (consp (link-target part))
                           (eq (car (link-target part)) :reference)))
                    (document-parts document)))
            documents))
    (lambda (entries documents project limit)
      (declare (ignore documents project))
      (part-mutants "plain-reference-path" entries limit
                    (lambda (list index)
                      (let ((item (nth index list)))
                        (and (operator-name-p item "LINK")
                             (consp (second item))
                             (eq (first (second item)) :reference)
                             (stringp (second (second item))))))
                    (lambda (list index)
                      (replace-at list index
                                  (format nil "references/~A.md"
                                          (nth-value 1 (reference-parts (second (second (nth index list))))))))
                    (lambda (list index)
                      (format nil "wrote reference ~S as a plain path" (second (second (nth index list))))))))
   (make-mutant-class
    "contradicting-rule" "disagree on" (lambda (documents project)
                             (declare (ignore project))
                             (rule-entries documents))
    (lambda (entries documents project limit)
      (declare (ignore documents project))
      (let ((ids '()) (rules '()))
        (loop for (position nil form) in (document-entries entries)
              do (map-part-lists (lambda (list)
                                   (dolist (item list list)
                                     (when (operator-name-p item "RULE")
                                       (push (second item) ids)
                                       (push (cons position item) rules))))
                                 form))
        (loop for (position . rule) in (reverse rules)
              for count from 0 below limit
              for options = (leading-options (cddr rule))
              for verdict = (find (getf options :verdict) *verdicts* :test-not #'eq)
              for id = (loop for suffix from 1
                             for candidate = (format nil "mutant-~A~:[-~D~;~*~]" (second rule)
                                                     (= suffix 1) suffix)
                             unless (member candidate ids :test #'string=)
                               return candidate)
              for target = (next-document-position entries position)
              do (push id ids)
              collect (list "contradicting-rule" (car (nth target entries))
                            (format nil "added rule ~S, which gives ~(~A~) where ~S gives ~(~A~)"
                                    id verdict (second rule) (getf options :verdict))
                            (mutate-entry entries target
                                          (insert-paragraph
                                           (cdr (nth target entries))
                                           (list (list* (source-symbol "RULE") id
                                                        (append (list :action (getf options :action))
                                                                (when (getf options :when)
                                                                  (list :when (getf options :when)))
                                                                (list :verdict verdict
                                                                      "Mutant rule.")))))))))))
   (make-mutant-class
    "repeated-sentence" "repeats a sentence" (lambda (documents project)
                            (declare (ignore documents))
                            (and project (project-unique-sentence-words project)))
    (lambda (entries documents project limit)
      (let* ((positions (mapcar #'first (document-entries entries)))
             (minimum (project-unique-sentence-words project)))
        (insertion-mutants
         "repeated-sentence" entries limit
         (loop for document in documents
               for position in positions
               for sentence = (find-if (lambda (sentence) (>= (word-count sentence) minimum))
                                       (document-sentences document))
               for target = (next-document-position entries position)
               when (and sentence target)
                 collect (list target (list sentence)
                               (format nil "copied a sentence of ~A" (document-label document))))))))
   (make-mutant-class
    "repeated-chars-sentence" "shares a sentence" (lambda (documents project)
                                  (declare (ignore documents))
                                  (and project (project-unique-sentence-chars project)))
    (lambda (entries documents project limit)
      (let* ((positions (mapcar #'first (document-entries entries)))
             (minimum (project-unique-sentence-chars project)))
        (insertion-mutants
         "repeated-chars-sentence" entries limit
         (loop for document in documents
               for position in positions
               for sentence = (find-if (lambda (sentence) (>= (char-count sentence) minimum))
                                       (document-char-sentences document))
               for target = (next-document-position entries position)
               when (and sentence target (/= target position))
                 collect (list target (list sentence)
                               (format nil "copied a sentence of ~A" (document-label document))))))))
   (make-mutant-class
    "plain-source-link" "the source of principle"
    (lambda (documents project)
      (and project
           (some (lambda (document) (some #'principle-ref-p (document-parts document))) documents)))
    (lambda (entries documents project limit)
      (declare (ignore documents))
      (let ((mutants '()))
        (loop for (position label form) in (document-entries entries)
              do (loop for n from 0
                       for (mutated name) = (multiple-value-list
                                             (replace-principle form n (project-principles project)))
                       while (and name (< (length mutants) limit))
                       do (push (list "plain-source-link" label
                                      (format nil "wrote principle ~S as a plain link" name)
                                      (mutate-entry entries position mutated))
                                mutants)))
        (nreverse mutants))))
   (make-mutant-class
    "shared-phrase" " shares " (lambda (documents project)
                                  (declare (ignore documents))
                                  (and project (project-shared-phrase-words project)))
    (lambda (entries documents project limit)
      (let ((positions (mapcar #'first (document-entries entries)))
            (minimum (project-shared-phrase-words project)))
        (insertion-mutants
         "shared-phrase" entries limit
         (loop for document in documents
               for position in positions
               for words = (loop for unit in (shared-phrase-units (list document))
                                 thereis (loop for tail on (cl-text-similarity-kit:unit-tokens unit)
                                               while (>= (length tail) minimum)
                                               for prefix = (subseq tail 0 minimum)
                                               when (every #'stringp prefix) return prefix))
               for target = (next-document-position entries position)
               when (and words target)
                 collect (list target (list (format nil "Recall ~{~A~^ ~}." words))
                               (format nil "copied a phrase of ~A" (document-label document))))))))
   (make-mutant-class
    "forbidden-phrase" "contains the forbidden phrase" (lambda (documents project)
                           (declare (ignore documents))
                           (and project (project-forbidden-phrases project)))
    (lambda (entries documents project limit)
      (let ((positions (mapcar #'first (document-entries entries))))
        (insertion-mutants
         "forbidden-phrase" entries limit
         (loop for phrase in (project-forbidden-phrases project)
               for index = (position-if-not
                            (lambda (document)
                              (find-if (lambda (exception)
                                         (and (eq (first exception) (document-kind document))
                                              (string= (second exception) (document-id document))))
                                       (forbidden-phrase-exceptions phrase)))
                            documents)
               when index
                 collect (list (nth index positions)
                               (list (format nil "Do this ~A." (forbidden-phrase-text phrase)))
                               (format nil "wrote ~S" (forbidden-phrase-text phrase))))))))
   (make-mutant-class
    "avoided-alias" "which label set" (lambda (documents project)
                        (declare (ignore documents))
                        (and project (some #'label-set-avoid (project-label-sets project))))
    (lambda (entries documents project limit)
      (declare (ignore documents))
      (let ((position (first (first (document-entries entries)))))
        (insertion-mutants
         "avoided-alias" entries limit
         (loop for set in (project-label-sets project)
               append (loop for (alias) in (label-set-avoid set)
                            collect (list position (list (format nil "Use the ~A." alias))
                                          (format nil "wrote ~S" alias))))))))
   (make-mutant-class
    "unmarked-shared-label" "in plain text, a label of the sets" (lambda (documents project)
                                (and project
                                     (let ((shared (shared-labels (project-label-sets project))))
                                       (some (lambda (document)
                                               (some (lambda (part)
                                                       (and (label-use-p part)
                                                            (assoc (normalized (label-use-text part))
                                                                   shared :test #'string=)))
                                                     (document-parts document)))
                                             documents))))
    (lambda (entries documents project limit)
      (declare (ignore documents))
      (let ((shared (shared-labels (project-label-sets project))))
        (part-mutants "unmarked-shared-label" entries limit
                      (lambda (list index)
                        (let ((item (nth index list)))
                          (and (operator-name-p item "LABEL") (stringp (third item))
                               (assoc (normalized (third item)) shared :test #'string=))))
                      (lambda (list index) (replace-at list index (third (nth index list))))
                      (lambda (list index)
                        (format nil "wrote label ~S as plain text" (third (nth index list))))))))
   (make-mutant-class
    "long-sentence" "over :max-sentence-words" (lambda (documents project)
                        (declare (ignore documents))
                        (and project (project-max-sentence-words project)))
    (lambda (entries documents project limit)
      (declare (ignore documents))
      (let ((count (1+ (project-max-sentence-words project))))
        (insertion-mutants
         "long-sentence" entries limit
         (loop for (position) in (document-entries entries)
               collect (list position
                             (list (format nil "Word~{ ~A~}." (make-list (1- count)
                                                                         :initial-element "word")))
                             (format nil "wrote a sentence of ~D words" count)))))))
   (make-mutant-class
    "copied-fact" "the value of fact" (lambda (documents project)
                                        (declare (ignore documents))
                                        (and project (project-guarded-facts project)))
    (lambda (entries documents project limit)
      (let ((guarded (project-guarded-facts project))
            (positions (mapcar #'first (document-entries entries))))
        (insertion-mutants
         "copied-fact" entries limit
         (loop for (name value) in (project-facts project)
               for text = (if (listp value) (first value) value)
               for index = (position-if-not (lambda (document)
                                              (guarded-exception-p project name document))
                                            documents)
               when (and index (or (eq guarded :all) (member name guarded :test #'string=)))
                 collect (list (nth index positions) (list (format nil "Keep it at ~A." text))
                               (format nil "wrote the value of fact ~S" name)))))))
   (make-mutant-class
    "negated-sentence" nil (constantly t)
    (lambda (entries documents project limit)
      (declare (ignore documents project))
      (flet ((verb (string)
               (multiple-value-bind (start word) (first-word string '("do" "does" "is" "are"))
                 (and start (+ start (length word))))))
        (part-mutants "negated-sentence" entries limit
                      (lambda (list index)
                        (let ((item (nth index list)))
                          (and (stringp item) (verb item))))
                      (lambda (list index)
                        (let* ((item (nth index list)) (end (verb item)))
                          (replace-at list index
                                      (concatenate 'string (subseq item 0 end) " not"
                                                   (subseq item end)))))
                      (lambda (list index)
                        (format nil "negated ~S" (subseq (nth index list) 0
                                                         (min 40 (length (nth index list))))))))))
   (make-mutant-class
    "dropped-condition" nil (constantly t)
    (lambda (entries documents project limit)
      (declare (ignore documents project))
      (flet ((clause (string)
               (let* ((start (first-word string '("when" "if" "unless" "only")))
                      (comma (and start (position #\, string :start start))))
                 (when comma (values start (1+ comma))))))
        (part-mutants "dropped-condition" entries limit
                      (lambda (list index)
                        (let ((item (nth index list)))
                          (and (stringp item) (clause item))))
                      (lambda (list index)
                        (let ((item (nth index list)))
                          (multiple-value-bind (start end) (clause item)
                            (replace-at list index
                                        (concatenate 'string (subseq item 0 start)
                                                     (string-left-trim " " (subseq item end)))))))
                      (lambda (list index)
                        (let ((item (nth index list)))
                          (multiple-value-bind (start end) (clause item)
                            (format nil "dropped ~S" (subseq item start end)))))))))
   (make-mutant-class
    "rule-text-changed" nil (constantly t)
    (lambda (entries documents project limit)
      (declare (ignore documents project))
      (part-mutants "rule-text-changed" entries limit
                    (lambda (list index) (operator-name-p (nth index list) "RULE"))
                    (lambda (list index)
                      (replace-at list index
                                  (multiple-value-bind (options)
                                      (leading-options (cddr (nth index list)))
                                    (append (subseq (nth index list) 0 2) options
                                            (list "do this")))))
                    (lambda (list index)
                      (format nil "replaced the text of rule ~S" (second (nth index list)))))))))

(defun mutant-messages (entries validator)
  "The messages VALIDATOR reports for the sources ENTRIES, including a parse error."
  (handler-case (multiple-value-bind (documents project) (parse-sources entries)
                  (funcall validator documents project))
    (source-error (condition) (list (princ-to-string condition)))))

(defun run-mutants (entries &key (limit 50) (validator #'validate)
                              (jobs (max 1 (sb-alien:alien-funcall
                                            (sb-alien:extern-alien "sysconf" (function sb-alien:long sb-alien:int))
                                            sb-unix:sc-nprocessors-onln))))
  "Mutation analysis of the source ENTRIES, each (label . form). Returns the baseline problems
when there are any; otherwise NIL and a list of (class targeted enabled mutants survivors), where
each survivor is (label description)."
  (labels ((messages-for (mutants)
             (let* ((items (coerce mutants 'vector))
                    (results (make-array (length items)))
                    (next 0)
                    (lock (sb-thread:make-mutex)))
               (flet ((work ()
                        (loop for index = (sb-thread:with-mutex (lock) (prog1 next (incf next)))
                              while (< index (length items))
                              do (setf (aref results index)
                                       (handler-case
                                           (cons :ok (mutant-messages (fourth (aref items index)) validator))
                                         (error (condition) (cons :error condition)))))))
                 (let ((threads (loop repeat (min jobs (length items))
                                      collect (sb-thread:make-thread #'work))))
                   (mapc #'sb-thread:join-thread threads)))
               (loop for result across results
                     collect (if (eq (car result) :error)
                                 (error (cdr result))
                                 (cdr result))))))
    (let ((baseline (mutant-messages entries validator)))
      (if baseline
          (values baseline '())
          (multiple-value-bind (documents project) (parse-sources entries)
            (values '()
                    (with-project-values (project documents)
                      (loop for class in (mutant-classes)
                            for enabled = (and (funcall (mutant-class-enabled class) documents project) t)
                            for mutants = (and enabled (funcall (mutant-class-build class) entries documents project limit))
                            for results = (messages-for mutants)
                            collect (list (mutant-class-name class) (mutant-class-targeted class) enabled
                                          (length mutants)
                                          (loop with targeted = (mutant-class-targeted class)
                                                for (nil label description nil) in mutants
                                                for messages in results
                                                unless (if targeted (find targeted messages :test #'search) messages)
                                                  collect (list label description)))))))))))

(defun report-mutants (rows stream)
  "Write the table of ROWS and the targeted survivors to STREAM. Returns true when every enabled
targeted class has mutants and none survived."
  (format stream "class mutants caught survived~%")
  (loop for (name nil enabled count survivors) in rows
        do (format stream "~A ~:[-~*~;~D~] ~:[-~*~;~D~] ~:[-~*~;~D~]~%" name
                   enabled count enabled (- count (length survivors)) enabled (length survivors)))
  (let ((ok t))
    (loop for (name targeted enabled count survivors) in rows
          when (and targeted enabled)
            do (when (zerop count)
                 (setf ok nil)
                 (format stream "~A has no mutants, so its check is not exercised~%" name))
               (loop for (label description) in survivors
                     do (setf ok nil)
                        (format stream "survived ~A in ~A: ~A~%" name label description)))
    ok))
