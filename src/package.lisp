;;;; package.lisp — CL-XML-XMLNS machinery package.

(defpackage #:cl-xml-xmlns
  (:use #:cl)
  (:local-nicknames (:dom :fxml.dom)
                    (:sax :fxml.sax)
                    (:rune-dom :fxml.rune-dom)
                    (:xmlns #:|com.afluentlife.xmlns|))
  (:documentation "XML namespace context management via package-local-nicknames.

Shared infrastructure for XML vocabulary packages. Provides:
  - The xmlns symbol (shared identity across all vocabularies)
  - Namespace URI ↔ CL package registry
  - Reading/printing context via package-local-nicknames
  - Generic SAX builder, DOM builder, and serialiser")

  ;; Registry
  (:export #:register-namespace
           #:find-namespace-package
           #:find-namespace-uri
           #:find-prefix-package
           #:all-registered-prefixes
           #:namespace-package-conflict
           #:namespace-package-conflict-package
           #:namespace-package-conflict-registered-uri
           #:namespace-package-conflict-requested-uri
           #:namespace-registration-conflict
           #:namespace-uri-conflict
           #:namespace-uri-conflict-uri
           #:namespace-uri-conflict-registered-package
           #:namespace-uri-conflict-requested-package
           #:namespace-uri-conflict-provisional-p
           #:namespace-provisional-p)

  ;; Context
  (:export #:with-namespace-context
           #:ensure-reading-package
           #:make-document)

  ;; Vocabulary definition macro
  (:export #:define-xml-vocabulary)

  ;; Reader macros
  (:export #:install-xml-reader-macro
           #:install-uri-reader-macro
           #:read-uri-literal)

  ;; Generic builder/serialiser
  (:export #:make-sax-builder
           #:build-dom
           #:emit-sexp
           #:attribute-list-p
           #:declaration-key-p
           #:write-sexp
           #:sexp-to-string
           #:read-sexp-from-string
           #:dom-to-string))
