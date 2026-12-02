;;;; xmlns-vocabulary.lisp — The xmlns package.
;;;;
;;;; Exports a single symbol: xmlns. This is the keyword of XML
;;;; namespace declarations. Every vocabulary package imports it
;;;; so that (xmlns . "http://www.w3.org/2000/svg") resolves to
;;;; the same symbol everywhere.
;;;;
;;;; The xmlns package also serves as the home for prefix symbols.
;;;; When register-namespace is called with :prefix "svg", the
;;;; symbol svg is interned and exported from this package. This
;;;; allows (xmlns:svg . "http://...") to read correctly — the
;;;; reader resolves xmlns as a package (via local-nickname) and
;;;; svg as a symbol in that package.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let* ((*readtable* (copy-readtable))
         (*package* (or (find-package "com.afluentlife.xmlns")
                        (make-package "com.afluentlife.xmlns"
                                      :nicknames '("xmlns")))))
    (setf (readtable-case *readtable*) :preserve)
    (let ((exports
            (with-input-from-string
                (s (concatenate 'string "(" "xmlns" ")"))
              (read s))))
      (export exports *package*))))
