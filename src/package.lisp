(defpackage #:prompt-generator
  (:use #:cl)
  (:export
   ;; Conditions
   #:source-error
   #:source-error-path
   #:source-error-message
   ;; Reading
   #:parse-form
   #:load-sources
   #:document-kind
   #:document-id
   #:document-output-path
   #:document-source-path
   ;; Rendering
   #:render-document
   #:render-facts-json
   #:yaml-scalar
   ;; Validation
   #:validate
   ;; Trees
   #:generate-tree
   #:check-tree
   #:managed-output-p
   #:make-target
   #:*default-targets*
   ;; Command line
   #:run
   #:main))

(defpackage #:prompt-generator.source
  (:use)
  (:documentation "Symbols read from prompt sources are interned here, never in a code package."))
