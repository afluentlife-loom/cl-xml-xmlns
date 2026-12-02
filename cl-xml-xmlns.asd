;;;; cl-xml-xmlns.asd — XML namespace context management

(asdf:defsystem #:cl-xml-xmlns
  :description "XML namespace context via package-local-nicknames — shared infrastructure for XML vocabulary packages"
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.1.0"
  :serial t
  :depends-on (#:fxml
               #:fxml/xpath
               #:named-readtables
               #:alexandria
               #:trivial-package-local-nicknames)
  :components ((:module "src"
                :components
                ((:file "xmlns-vocabulary")
                 (:file "package")
                 (:file "registry")
                 (:file "context")
                 (:file "generic-dom-builder")
                 (:file "generic-serialiser")
                 (:file "generic-sax-builder")
                 (:file "define-vocabulary")
                 (:file "reader-macro")
                 (:file "uri-reader-macro"))))
  :in-order-to ((test-op (test-op #:cl-xml-xmlns/test))))

(asdf:defsystem #:cl-xml-xmlns/test
  :description "cl-xml-xmlns's own checks: the namespace registry and EMIT-SEXP's name-only fallback"
  :depends-on (#:cl-xml-xmlns)
  :components ((:module "tests"
                :serial t
                :components ((:file "registry-tests")
                             (:file "serialiser-tests"))))
  :perform (test-op (o c)
             (multiple-value-bind (pass fail)
                 (uiop:symbol-call '#:cl-xml-xmlns/test '#:run)
               (declare (ignore pass))
               (unless (zerop fail)
                 (error "cl-xml-xmlns/test: ~d check(s) failed" fail)))))
