;;;; registry.lisp — Bidirectional namespace URI ↔ CL package mapping.
;;;;
;;;; Each XML vocabulary registers its namespace URI and conventional
;;;; prefix. The registry provides:
;;;;
;;;; - URI → package lookup (for SAX builder: resolve namespace-uri
;;;;   from XML events to the correct vocabulary package)
;;;; - Package → URI lookup (for serialiser: emit xmlns declarations
;;;;   when symbols from non-primary packages appear)
;;;; - Prefix management: exports prefix symbols from the xmlns
;;;;   package so xmlns:PREFIX reads correctly

(in-package #:cl-xml-xmlns)

;;; ---------------------------------------------------------------
;;; STORAGE
;;; ---------------------------------------------------------------

(defvar *uri-to-package* (make-hash-table :test 'equal)
  "Maps namespace URI strings to CL package objects.")

(defvar *package-to-uri* (make-hash-table :test 'eq)
  "Maps CL package objects to namespace URI strings.")

(defvar *prefix-to-package* (make-hash-table :test 'equal)
  "Maps conventional prefix strings to CL package objects.")

(defvar *reading-package-cache* (make-hash-table :test 'eq)
  "Cache of reading packages, keyed by primary vocabulary package.
   Invalidated when a new namespace is registered.")

(defvar *provisional-homes* (make-hash-table :test 'eq)
  "The packages registered :PROVISIONAL as a URI's home that no vocabulary
   has adopted yet (key the package, value T). A provisional home is made by
   a registrar that needs a package for a URI before the URI's own
   vocabulary has loaded — an XSD walk reaching a namespace through
   xs:import — and the vocabulary's DEFINE-XML-VOCABULARY adopts it
   (ADOPT-PROVISIONAL-HOME). cl-xml-vocabularies plan-0111.")

(define-condition namespace-registration-conflict (error)
  ()
  (:documentation "Signalled by REGISTER-NAMESPACE when the mapping asked for
   would rewrite one already registered; neither table is written. Its two
   kinds: NAMESPACE-PACKAGE-CONFLICT (a package that has a namespace asked
   for another) and NAMESPACE-URI-CONFLICT (a URI that has a package asked
   for another)."))

(define-condition namespace-package-conflict (namespace-registration-conflict)
  ((package :initarg :package :reader namespace-package-conflict-package)
   (registered-uri :initarg :registered-uri
                   :reader namespace-package-conflict-registered-uri)
   (requested-uri :initarg :requested-uri
                  :reader namespace-package-conflict-requested-uri))
  (:report (lambda (c stream)
             (format stream "register-namespace: package ~a is already the ~
                             home of namespace ~s; refusing to re-point it to ~s"
                     (package-name (namespace-package-conflict-package c))
                     (namespace-package-conflict-registered-uri c)
                     (namespace-package-conflict-requested-uri c))))
  (:documentation "Signalled by REGISTER-NAMESPACE when PACKAGE already has a
   namespace URI registered (REGISTERED-URI, possibly NIL: a vocabulary
   registered without a namespace) and a different one (REQUESTED-URI) is
   asked for. Each symbol in a package answers its package's URI, so a
   re-point would silently change the namespace of every name already
   interned there; neither table is written."))

(define-condition namespace-uri-conflict (namespace-registration-conflict)
  ((uri :initarg :uri :reader namespace-uri-conflict-uri)
   (registered-package :initarg :registered-package
                       :reader namespace-uri-conflict-registered-package)
   (requested-package :initarg :requested-package
                      :reader namespace-uri-conflict-requested-package)
   (provisional :initarg :provisional :initform nil
                :reader namespace-uri-conflict-provisional-p))
  (:report (lambda (c stream)
             (format stream "register-namespace: namespace ~s already finds ~
                             package ~a~:[~;, a provisional home only the ~
                             namespace's DEFINE-XML-VOCABULARY adopts~]; ~
                             refusing to re-point it to ~a"
                     (namespace-uri-conflict-uri c)
                     (package-name (namespace-uri-conflict-registered-package c))
                     (namespace-uri-conflict-provisional-p c)
                     (package-name (namespace-uri-conflict-requested-package c)))))
  (:documentation "Signalled by REGISTER-NAMESPACE when URI already finds a
   package (REGISTERED-PACKAGE) and a different one (REQUESTED-PACKAGE) is
   asked for. A re-point would leave the first package's reverse entry
   claiming a URI that no longer finds it, and every reader that resolves
   the URI would switch packages under names already read; neither table
   is written. PROVISIONAL is true when the registered package is a
   provisional home (*PROVISIONAL-HOMES*): it is refused all the same,
   since only the URI's own DEFINE-XML-VOCABULARY adopts one, by renaming
   it (cl-xml-vocabularies plan-0111)."))

;;; ---------------------------------------------------------------
;;; REGISTRATION
;;; ---------------------------------------------------------------

(defun register-namespace (uri package &key prefix provisional)
  "Register a namespace URI ↔ CL package mapping.

   URI is a namespace URI string (e.g. \"http://www.w3.org/2000/svg\")
   or NIL for vocabularies without XML namespaces (e.g. DITA).

   PACKAGE is the vocabulary package.

   PREFIX is the conventional short prefix (e.g. \"svg\"). When
   provided, the prefix symbol is interned and exported from the
   xmlns package, enabling (xmlns:svg . \"...\") to read correctly.
   The prefix is also recorded for reading package construction.

   A package has ONE namespace. When PACKAGE already has a URI
   registered and URI is a different one (compared by EQUAL, so NIL
   and a string differ), NAMESPACE-PACKAGE-CONFLICT is signalled and
   nothing is written: re-pointing the reverse entry would change the
   namespace every symbol already in PACKAGE answers (plan-0095 S1 in
   cl-xml-vocabularies measured it: a document declaring the URI
   \"com.afluentlife.fn\" made fn:concat answer that URI). Registering
   the same URI for the same package again is a no-op for the mapping.

   A URI has ONE package, too. When URI already finds a package and
   PACKAGE is another, NAMESPACE-URI-CONFLICT is signalled and nothing
   is written: the forward re-point would leave the first package's
   reverse entry claiming a URI that no longer finds it (plan-0104 in
   cl-xml-vocabularies). Both conditions are a
   NAMESPACE-REGISTRATION-CONFLICT.

   PROVISIONAL true marks PACKAGE a PROVISIONAL home of URI when this
   call makes it URI's home (cl-xml-vocabularies plan-0111): a registrar
   that needs a package for a namespace before the namespace's own
   vocabulary has loaded — an XSD walk reaching it through xs:import —
   says the package is a stand-in. The namespace's own
   DEFINE-XML-VOCABULARY then ADOPTS it: renames it to the vocabulary's
   name, clears the mark, and registers it as before, so the names
   already interned there are the vocabulary's names. To every other
   registrar a provisional home is a home like any other, and a second
   package asked for its URI is refused (NAMESPACE-URI-CONFLICT, its
   PROVISIONAL-P true). With URI NIL, or a URI that already finds
   PACKAGE, PROVISIONAL changes nothing."
  (multiple-value-bind (registered present-p) (gethash package *package-to-uri*)
    (when (and present-p (not (equal registered uri)))
      (error 'namespace-package-conflict
             :package package :registered-uri registered :requested-uri uri)))
  (let ((home (and uri (gethash uri *uri-to-package*))))
    (when (and home (not (eq home package)))
      (error 'namespace-uri-conflict
             :uri uri :registered-package home :requested-package package
             :provisional (gethash home *provisional-homes*)))
    (when (and provisional uri (null home))
      (setf (gethash package *provisional-homes*) t)))
  (when uri
    (setf (gethash uri *uri-to-package*) package))
  (setf (gethash package *package-to-uri*) uri)
  (when prefix
    (setf (gethash prefix *prefix-to-package*) package)
    ;; Export prefix symbol from xmlns package so xmlns:PREFIX reads
    (let ((xmlns-pkg (find-package "com.afluentlife.xmlns")))
      (let ((*readtable* (copy-readtable)))
        (setf (readtable-case *readtable*) :preserve)
        (let ((sym (intern prefix xmlns-pkg)))
          (export sym xmlns-pkg)))))
  ;; Invalidate reading package cache — new nickname needed
  (clrhash *reading-package-cache*)
  package)

(defun adopt-provisional-home (uri full-name prefix)
  "DEFINE-XML-VOCABULARY's adoption (cl-xml-vocabularies plan-0111): when
   URI's home is a provisional one (REGISTER-NAMESPACE :PROVISIONAL) and no
   package is named FULL-NAME yet, rename the home FULL-NAME with PREFIX as
   its nickname, clear its provisional mark and return it; otherwise NIL,
   and nothing is changed. The renamed package keeps every symbol a walk
   interned in it, and its registration (URI both ways) is untouched, so
   the vocabulary's own REGISTER-NAMESPACE then finds its URI already its
   home."
  (let ((home (and uri (gethash uri *uri-to-package*))))
    (when (and home
               (gethash home *provisional-homes*)
               (not (find-package full-name)))
      (rename-package home full-name (list prefix))
      (remhash home *provisional-homes*)
      (clrhash *reading-package-cache*)
      home)))

;;; ---------------------------------------------------------------
;;; LOOKUP
;;; ---------------------------------------------------------------

(defun find-namespace-package (uri)
  "Return the CL package registered for namespace URI, or NIL."
  (gethash uri *uri-to-package*))

(defun find-namespace-uri (package)
  "Return the namespace URI registered for PACKAGE, or NIL."
  (gethash package *package-to-uri*))

(defun namespace-provisional-p (uri)
  "True when URI's home is a provisional one (REGISTER-NAMESPACE
   :PROVISIONAL) that its vocabulary has not adopted yet; NIL for a URI
   with no home or an ordinary one (cl-xml-vocabularies plan-0111)."
  (let ((home (and uri (gethash uri *uri-to-package*))))
    (and home (gethash home *provisional-homes*) t)))

(defun find-prefix-package (prefix)
  "Return the CL package registered for PREFIX, or NIL."
  (gethash prefix *prefix-to-package*))

(defun all-registered-prefixes ()
  "Return an alist of (prefix . package) for all registered namespaces."
  (let ((result '()))
    (maphash (lambda (prefix pkg) (push (cons prefix pkg) result))
             *prefix-to-package*)
    result))
