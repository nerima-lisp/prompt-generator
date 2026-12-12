(defpackage #:prompt-generator/test
  (:use #:cl #:prompt-generator)
  (:shadowing-import-from #:cl-weave #:describe)
  (:import-from #:cl-weave
                #:expect #:it #:it-each #:it-property
                #:gen-list #:gen-member #:gen-string #:gen-integer #:gen-tuple))
