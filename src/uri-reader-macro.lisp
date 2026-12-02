;;;; uri-reader-macro.lisp — `#U` dispatch for URI symbols.
;;;;
;;;; `#U"http://..."` reads a URI string, resolves it to its
;;;; registered vocabulary package (via FIND-NAMESPACE-PACKAGE),
;;;; and interns the URI string as a symbol there. The URI
;;;; symbol's package IS the vocabulary's package — no separate
;;;; hashtable lookup needed to go from URI to vocabulary. When
;;;; no vocabulary is registered for a URI, the symbol goes into
;;;; the fallback `cl-xml-uris` package.
;;;;
;;;; Prefixes are already handled by the existing cl-xml-xmlns
;;;; infrastructure: REGISTER-NAMESPACE with :PREFIX sets up the
;;;; prefix-to-package binding and WITH-NAMESPACE-CONTEXT layers
;;;; package-local-nicknames for reading. The URI symbol's
;;;; package-qualified name prints as `xs:|http://...|` under any
;;;; reading context that has `xs` as a local-nickname for the
;;;; vocabulary — no extra machinery beyond the existing.

(in-package #:cl-xml-xmlns)

;;; ---------------------------------------------------------------
;;; Fallback package for unregistered URIs
;;; ---------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "CL-XML-URIS")
    (make-package "CL-XML-URIS" :use nil)))

;;; ---------------------------------------------------------------
;;; The #U dispatch reader
;;; ---------------------------------------------------------------

(defun read-uri-literal (stream subchar arg)
  "Reader dispatch function for `#U`.

   Reads a single CL form — expected to be a string — from STREAM.
   Resolves the URI string to its registered vocabulary package
   via FIND-NAMESPACE-PACKAGE; falls back to CL-XML-URIS if no
   package is registered for the URI. Interns AND exports the
   symbol (so printing uses single-colon and do-external-symbols
   enumerates it).

   Returns the interned symbol. Two `#U`-reads of the same URI
   yield the same symbol (EQ), regardless of which reads came
   first — interning is idempotent."
  (declare (ignore subchar arg))
  (let ((uri (read stream t nil t)))
    (unless (stringp uri)
      (error "#U expects a string URI, got ~S" uri))
    (let* ((pkg (or (find-namespace-package uri)
                    (find-package "CL-XML-URIS")))
           (sym (intern uri pkg)))
      (export sym pkg)
      sym)))

(defun install-uri-reader-macro (&optional (readtable *readtable*))
  "Install the `#U` dispatch macro on READTABLE. Returns the readtable."
  (set-dispatch-macro-character #\# #\U #'read-uri-literal readtable)
  readtable)

;; Install on the :xml-preserve-case readtable — the same one
;; #X lives on, so both macros are available together in any
;; with-namespace-context form.
(install-uri-reader-macro
 (named-readtables:ensure-readtable :xml-preserve-case))
