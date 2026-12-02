;;;; context.lisp — Reading/printing context via package-local-nicknames.
;;;;
;;;; Creates a reading package per primary vocabulary. The reading
;;;; package :USE-s the primary vocabulary (so its exports resolve
;;;; unqualified) and has local-nicknames for all registered
;;;; vocabularies and the xmlns package.
;;;;
;;;; with-namespace-context binds *readtable* and *package* for
;;;; both reading (READ) and printing (PRIN1) in the correct context.

(in-package #:cl-xml-xmlns)

;;; ---------------------------------------------------------------
;;; READTABLE
;;; ---------------------------------------------------------------

(named-readtables:defreadtable :xml-preserve-case
  (:merge :common-lisp)
  (:case :preserve))

;;; ---------------------------------------------------------------
;;; DOCUMENT FACTORY
;;; ---------------------------------------------------------------

(defun make-document ()
  "Create a new empty FXML DOM document."
  (dom:create-document 'rune-dom:implementation nil nil nil))

;;; ---------------------------------------------------------------
;;; READING PACKAGE CONSTRUCTION
;;; ---------------------------------------------------------------

(defun make-reading-package-name (primary-package)
  "Generate a name for the reading package."
  (format nil "~A/reader" (package-name primary-package)))

(defun ensure-reading-package (primary-package)
  "Return (creating if needed) a reading package for PRIMARY-PACKAGE.

   The reading package :USE-s PRIMARY-PACKAGE so its exports resolve
   unqualified. It has local-nicknames for:
   - Every registered vocabulary prefix → vocabulary package
   - \"xmlns\" → com.afluentlife.xmlns

   Cached in *reading-package-cache*."
  (or (gethash primary-package *reading-package-cache*)
      (let* ((name (make-reading-package-name primary-package))
             (existing (find-package name))
             (pkg (or existing
                      (make-package name :use (list primary-package)))))
        ;; Ensure the reading package uses the primary vocabulary
        (unless existing
          ;; Import xmlns symbol from the xmlns package
          (let ((xmlns-sym (find-symbol "xmlns"
                                        (find-package "com.afluentlife.xmlns"))))
            (when xmlns-sym
              (import xmlns-sym pkg))))
        ;; Add local-nicknames for all registered vocabularies
        (dolist (entry (all-registered-prefixes))
          (destructuring-bind (prefix . vocab-pkg) entry
            (unless (eq vocab-pkg primary-package)
              (trivial-package-local-nicknames:add-package-local-nickname
               prefix vocab-pkg pkg))))
        ;; Add xmlns as a local-nickname
        (let ((xmlns-pkg (find-package "com.afluentlife.xmlns")))
          (when xmlns-pkg
            (trivial-package-local-nicknames:add-package-local-nickname
             "xmlns" xmlns-pkg pkg)))
        (setf (gethash primary-package *reading-package-cache*) pkg)
        pkg)))

;;; ---------------------------------------------------------------
;;; CONTEXT MACRO
;;; ---------------------------------------------------------------

(defun resolve-primary-package (designator)
  "Resolve a vocabulary designator to a package.
   Accepts a keyword (:dita, :svg, :xhtml5, :mathml),
   a package nickname string, or a package object."
  (etypecase designator
    (package designator)
    (keyword (or (find-prefix-package (string-downcase
                                       (symbol-name designator)))
                 (find-package designator)
                 (error "Unknown vocabulary: ~S" designator)))
    (string (or (find-package designator)
                (error "Unknown package: ~S" designator)))))

(defmacro with-namespace-context (primary-vocab &body body)
  "Execute BODY with *readtable* set to preserve-case and *package*
   bound to a reading package for PRIMARY-VOCAB.

   PRIMARY-VOCAB is a keyword (:dita, :svg, :xhtml5, :mathml),
   a package nickname string, or a package object.

   Symbols from the primary vocabulary read unqualified.
   Symbols from other registered vocabularies read with their
   prefix (e.g. svg:circle when primary is xhtml5).
   xmlns:PREFIX declarations read correctly."
  `(let* ((*readtable* (named-readtables:ensure-readtable :xml-preserve-case))
          (*package* (ensure-reading-package
                      (resolve-primary-package ,primary-vocab))))
     ,@body))
