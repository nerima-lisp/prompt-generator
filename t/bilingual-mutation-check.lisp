(require :asdf)

(let* ((script (or *load-truename* (error "Unable to determine script location.")))
       (root (merge-pathnames "../" (uiop:pathname-directory-pathname script))))
  (asdf:initialize-source-registry `(:source-registry (:tree ,root) :inherit-configuration)))

(asdf:load-system "prompt-generator/test")

(defun mutate-source-function (path name predicate replacement)
  (let ((*package* (find-package :prompt-generator)))
    (with-open-file (input path)
      (loop for form = (read input nil nil)
            while form
            when (and (consp form) (eq (first form) 'defun) (eq (second form) name))
              return (let* ((matches 0)
                            (mutant (subst-if replacement (lambda (node)
                                                            (when (funcall predicate node)
                                                              (incf matches))) form)))
                       (unless (= matches 1) (error "Expected one mutation in ~A, found ~D" name matches))
                       (multiple-value-bind (function warnings failure)
                           (compile nil `(lambda ,(third mutant) (block ,name ,@(cdddr mutant))))
                         (declare (ignore warnings))
                         (when failure (error "Mutant compilation failed: ~A" name))
                         function))
            finally (error "Function not found: ~A" name)))))

(defun japanese-range-mutants ()
  (let ((ranges '((#x3040 #x30ff) (#x31f0 #x31ff) (#x3400 #x4dbf) (#x4e00 #x9fff)
                  (#xff66 #xff9f) (#x1aff0 #x1afff) (#x1b000 #x1b16f)
                  (#x20000 #x2a6df) (#x2a700 #x2ee5f) (#x30000 #x3347f)))
        (cases '()))
    (loop for range in ranges for index from 0
          do (dolist (change '(:delete :lower-in :lower-out :upper-in :upper-out))
               (unless (or (and (= (first range) #x1b000) (eq change :lower-out))
                           (and (= (second range) #x1afff) (eq change :upper-out)))
                 (let ((mutated (copy-tree ranges)))
                   (case change
                     (:delete (setf mutated (remove (nth index mutated) mutated :test #'eq)))
                     (:lower-in (incf (first (nth index mutated))))
                     (:lower-out (decf (first (nth index mutated))))
                     (:upper-in (decf (second (nth index mutated))))
                     (:upper-out (incf (second (nth index mutated)))))
                   (push (list 'prompt-generator::japanese-script-p
                               (lambda (character)
                                 (let ((code (char-code character)))
                                   (some (lambda (bounds) (<= (first bounds) code (second bounds))) mutated)))
                               "matches Japanese script range boundaries") cases)))))
    (nreverse cases)))

(let ((cases (list
              (list 'prompt-generator::similarity-blocks #'list "does not close a fenced block with a shorter fence")
              (list 'prompt-generator::similarity-clean #'identity "extracts authored link labels")
              (list 'prompt-generator::similarity-sentences (lambda (&rest arguments) (declare (ignore arguments)) nil)
                    "splits Japanese sentences and keeps the first occurrence")
              (list 'prompt-generator::similarity-tokens
                    (lambda (run start end)
                      (cl-text-similarity-kit:words (subseq (prompt-generator::similarity-run-text run) start end)))
                    "treats inline code as a single identifier when scoring")
              (list 'prompt-generator::similarity-tokens
                    (lambda (run start end)
                      (cl-text-similarity-kit:words (subseq (prompt-generator::similarity-run-text run) start end)))
                    "treats mixed-script inline code as one identifier when scoring")
              (list 'prompt-generator::similarity-eligible-p (lambda (&rest arguments) (declare (ignore arguments)) t)
                    "does not use the word limit for short Japanese sentences")
              (list 'prompt-generator::similarity-eligible-p (lambda (&rest arguments) (declare (ignore arguments)) t)
                    "does not apply the character limit to English sentences")
              (list 'prompt-generator::similarity-eligible-p (lambda (&rest arguments) (declare (ignore arguments)) nil)
                    "reports inflections within a document")
              (list 'prompt-generator::char-count (lambda (&rest arguments) (declare (ignore arguments)) 1000)
                    "does not use the word limit for short Japanese sentences")
              (list 'prompt-generator::similarity-eligible-p
                    (lambda (sentence project)
                      (> (prompt-generator::char-count (prompt-generator::similarity-sentence-normalized sentence))
                         (prompt-generator::project-similar-sentence-chars project)))
                    "includes Japanese sentences exactly at the character minimum")
              (list 'prompt-generator::shared-character-run (lambda (&rest arguments) (declare (ignore arguments)) nil)
                    "reports shared Japanese character runs")
              (list 'prompt-generator::japanese-script-p (lambda (&rest arguments) (declare (ignore arguments)) nil)
                    "reports shared Japanese character runs")
              (list 'prompt-generator::matching-word-run-p (lambda (&rest arguments) (declare (ignore arguments)) nil)
                    "suppresses a character run with the exact same endpoints"))))
  (setf cases
        (nconc cases
               (list
                (list 'prompt-generator::shared-character-run
                      (mutate-source-function "src/prose.lisp" 'prompt-generator::shared-character-run
                                              (lambda (form) (equal form '(- (length prompt-generator::a) 4)))
                                              0)
                      "locates shared character runs beginning inside both documents")
                (list 'prompt-generator::shared-character-run
                      (mutate-source-function "src/prose.lisp" 'prompt-generator::shared-character-run
                                              (lambda (form)
                                                (equal form '(not (and (plusp prompt-generator::i) (plusp prompt-generator::j)
                                                                       (char/= (char prompt-generator::a (1- prompt-generator::i)) #\Null)
                                                                       (char= (char prompt-generator::a (1- prompt-generator::i))
                                                                              (char prompt-generator::b (1- prompt-generator::j)))))))
                                              '(or (zerop prompt-generator::i) (zerop prompt-generator::j)))
                      "locates shared character runs beginning inside both documents")
                (list 'prompt-generator::shared-character-errors
                      (mutate-source-function "src/prose.lisp" 'prompt-generator::shared-character-errors
                                              (lambda (form)
                                                (equal form '(and prompt-generator::source (prompt-generator::source-line prompt-generator::source)
                                                                  (+ (prompt-generator::source-line prompt-generator::source)
                                                                     (count #\Newline prompt-generator::source :end (cdr prompt-generator::origin))))))
                                              '(prompt-generator::source-line prompt-generator::source))
                      "locates shared character runs beginning inside both documents")
                (list 'prompt-generator::shared-character-errors
                      (mutate-source-function "src/prose.lisp" 'prompt-generator::shared-character-errors
                                              (lambda (form) (equal form '(prompt-generator::document-source-path second)))
                                              '(prompt-generator::document-source-path first))
                      "locates shared character runs beginning inside both documents")
                (list 'prompt-generator::same-source-position-p
                      (mutate-source-function "src/prose.lisp" 'prompt-generator::same-source-position-p
                                              (lambda (form) (equal form '(eq (car first) (car second))))
                                              t)
                      "distinguishes source strings with the same offset")
                (list 'prompt-generator::shared-character-run
                      (mutate-source-function "src/prose.lisp" 'prompt-generator::shared-character-run
                                              (lambda (form) (equal form '(>= prompt-generator::count prompt-generator::minimum)))
                                              '(> prompt-generator::count prompt-generator::minimum))
                      "includes shared character runs exactly at the minimum")
                (list 'prompt-generator::char-count
                      (let ((original (symbol-function 'prompt-generator::char-count)))
                        (lambda (text) (1+ (funcall original text))))
                      "excludes Japanese sentences below the character minimum")
                (list 'prompt-generator::shared-character-run
                      (mutate-source-function "src/prose.lisp" 'prompt-generator::shared-character-run
                                              (lambda (form)
                                                (equal form '(member prompt-generator::char '(#\Space #\Tab #\Newline #\Return))))
                                              '(member prompt-generator::char '(#\Space #\Tab #\Return)))
                      "excludes newlines from the shared character minimum")
                (list 'prompt-generator::similarity-sentences
                      (mutate-source-function "src/validate.lisp" 'prompt-generator::similarity-sentences
                                              (lambda (form)
                                                (and (consp form) (eq (first form) 'dolist)
                                                     (equal (second form) '(prompt-generator::identifier
                                                                            (prompt-generator::similarity-run-identifiers prompt-generator::clean)))))
                                              nil)
                      "does not split sentence punctuation inside an identifier"))
               (japanese-range-mutants)))
  (dolist (case cases)
    (destructuring-bind (name replacement filter) case
      (unless (cl-weave:run-all :name-filter filter :pass-with-no-tests nil :stream (make-broadcast-stream))
        (error "Baseline test did not pass: ~A" filter))
      (let ((original (symbol-function name)))
        (unwind-protect
             (progn (setf (symbol-function name) replacement)
                    (when (cl-weave:run-all :name-filter filter :pass-with-no-tests nil :stream (make-broadcast-stream))
                      (error "Mutant survived: ~A for ~A" name filter)))
          (setf (symbol-function name) original)))
      (format t "Killed ~A for ~A~%" name filter))))
