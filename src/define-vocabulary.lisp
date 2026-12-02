;;;; define-vocabulary.lisp — Hygienic macro for XML vocabulary definitions.
;;;;
;;;; Usage:
;;;;
;;;;   (cl-xml-xmlns:define-xml-vocabulary svg
;;;;     :full-name "com.afluentlife.svg"
;;;;     :uri "http://www.w3.org/2000/svg"
;;;;     :exports ("svg" "g" "circle" "rect" "path"
;;;;               "viewBox" "preserveAspectRatio" ...))
;;;;
;;;; Expands to:
;;;; 1. Vocabulary package with preserve-case lowercase exports
;;;; 2. xmlns symbol imported from the shared xmlns package
;;;; 3. Namespace registration in the global registry

(in-package #:cl-xml-xmlns)

(defmacro define-xml-vocabulary (short-name
                                 &key full-name uri exports)
  "Define an XML vocabulary package.

   SHORT-NAME — a symbol. Used to derive the package nickname
   and the prefix for namespace registration.

   FULL-NAME — the full reverse-domain package name string.
   Defaults to \"com.afluentlife.SHORT-NAME\".

   URI — the XML namespace URI string, or NIL for vocabularies
   without XML namespaces (e.g. DITA).

   EXPORTS — a list of strings naming elements and attributes.
   Read under a preserve-case readtable so camelCase symbols
   (viewBox, preserveAspectRatio) are preserved.

   The macro creates the vocabulary package at compile/load/execute
   time, imports the shared xmlns symbol, exports all listed names,
   and registers the namespace in the global registry.

   When no package is named FULL-NAME and URI's home is a PROVISIONAL one
   (REGISTER-NAMESPACE :PROVISIONAL: an XSD walk that reached URI through
   xs:import before this vocabulary loaded), that package is ADOPTED
   rather than refused: renamed FULL-NAME, with the prefix as its
   nickname, its provisional mark cleared, and the names the walk
   interned there are this vocabulary's names. The namespace is owned by
   its own vocabulary whichever loads first (cl-xml-vocabularies
   plan-0111). Any other package already the URI's home is still a
   forward re-point, refused (NAMESPACE-URI-CONFLICT).

   The generic builder, serialiser, and SAX builder from cl-xml-xmlns
   work with any registered vocabulary — no per-vocabulary wrappers
   needed. Use (with-namespace-context :PREFIX ...) for reading and
   printing in a vocabulary's context."
  (let* ((prefix (string-downcase (symbol-name short-name)))
         (full (or full-name (format nil "com.afluentlife.~A" prefix)))
         (export-string (format nil "(~{~A~^ ~})" exports)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (let* ((*readtable* (copy-readtable))
              (*package* (or (find-package ,full)
                             ;; a provisional home of URI (an XSD walk's,
                             ;; made before this vocabulary loaded) becomes
                             ;; this package: cl-xml-vocabularies plan-0111
                             (adopt-provisional-home ,uri ,full ,prefix)
                             (make-package ,full
                                           :nicknames '(,prefix)))))
         (setf (readtable-case *readtable*) :preserve)
         ;; Import the shared xmlns symbol
         (let ((xmlns-sym (find-symbol "xmlns"
                                       (find-package "com.afluentlife.xmlns"))))
           (when (and xmlns-sym (not (find-symbol "xmlns" *package*)))
             (import xmlns-sym *package*))
           (when xmlns-sym
             (export xmlns-sym *package*)))
         ;; Read and export vocabulary symbols
         (let ((syms (with-input-from-string (s ,export-string)
                       (read s))))
           (export syms *package*))
         ;; Register in the namespace registry
         (register-namespace ,uri *package* :prefix ,prefix)
         *package*))))
