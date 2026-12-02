;;;; tests/registry-tests.lisp — the registry's own checks: a namespace URI
;;;; and its package registered both ways, REGISTER-NAMESPACE refusing to
;;;; re-point a package that already has a namespace or a URI that already
;;;; has a package, and a PROVISIONAL home adopted by its own vocabulary's
;;;; DEFINE-XML-VOCABULARY, whichever comes first (cl-xml-vocabularies
;;;; plan-0111). RUN also runs serialiser-tests.lisp's checks of EMIT-SEXP's
;;;; name-only fallback (plan-0120) and of EMIT-ATTRIBUTES skipping namespace
;;;; declarations (plan-0125).
;;;;
;;;;   (asdf:test-system "cl-xml-xmlns")
;;;;   (cl-xml-xmlns/test:run)   ; => (values PASS FAIL)
;;;;
;;;; Every package a check makes is fresh, named so it collides with
;;;; nothing, and taken out of both tables and deleted afterwards, so the
;;;; suite leaves the image's registry as it found it.

(defpackage #:cl-xml-xmlns/test
  (:use #:cl)
  (:export #:run))

(in-package #:cl-xml-xmlns/test)

(defmacro with-fresh-packages ((&rest vars) &body body)
  "Bind each of VARS to a new package no other package's name can collide
   with, run BODY, then take each out of both registry tables and delete
   it, whatever BODY did."
  `(let ,(loop for v in vars
               collect `(,v (make-package (format nil "cl-xml-xmlns/test ~a ~a"
                                                  ',v (gensym))
                                          :use '())))
     (unwind-protect (progn ,@body)
       (dolist (p (list ,@vars))
         (let ((uri (gethash p cl-xml-xmlns::*package-to-uri*)))
           (when (and uri (eq (gethash uri cl-xml-xmlns::*uri-to-package*) p))
             (remhash uri cl-xml-xmlns::*uri-to-package*)))
         (remhash p cl-xml-xmlns::*package-to-uri*)
         (remhash p cl-xml-xmlns::*provisional-homes*)
         (delete-package p)))))

(defun refusal-of (thunk)
  "The NAMESPACE-PACKAGE-CONFLICT THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (cl-xml-xmlns:namespace-package-conflict (c) c)))

(defun uri-refusal-of (thunk)
  "The NAMESPACE-URI-CONFLICT THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (cl-xml-xmlns:namespace-uri-conflict (c) c)))

(defun walk-home (uri name)
  "What an XSD walk does for a namespace it reaches (cl-xml-vocabularies'
   ENSURE-VOCABULARY after plan-0111): the package URI finds, or a fresh
   one registered :PROVISIONAL; NAME interned there either way. The
   package."
  (let ((p (or (cl-xml-xmlns:find-namespace-package uri)
               (let ((fresh (make-package (format nil "cl-xml-xmlns/test walk ~a" (gensym))
                                          :use '())))
                 (cl-xml-xmlns:register-namespace uri fresh :provisional t)
                 fresh))))
    (intern name p)
    p))

(defun define-vocabulary (full-name uri prefix exports)
  "Evaluate a DEFINE-XML-VOCABULARY of FULL-NAME for URI (short name the
   keyword PREFIX upcased, so its prefix is PREFIX, which must be lower
   case), exporting EXPORTS.
   The package it returns."
  (eval `(cl-xml-xmlns:define-xml-vocabulary ,(intern (string-upcase prefix) :keyword)
           :full-name ,full-name :uri ,uri :exports ,exports)))

(defun forget-vocabulary (package &optional prefix)
  "Take PACKAGE (a designator; nothing when no such package) out of every
   registry table and delete it; take PREFIX, when given, out of the
   prefix table."
  (let ((p (find-package package)))
    (when p
      (let ((uri (gethash p cl-xml-xmlns::*package-to-uri*)))
        (when (and uri (eq (gethash uri cl-xml-xmlns::*uri-to-package*) p))
          (remhash uri cl-xml-xmlns::*uri-to-package*)))
      (remhash p cl-xml-xmlns::*package-to-uri*)
      (remhash p cl-xml-xmlns::*provisional-homes*)
      (when (package-name p) (delete-package p))))
  (when prefix (remhash prefix cl-xml-xmlns::*prefix-to-package*)))

(defun run (&key verbose)
  "Run the registry checks; print a line per failure (per check when
   VERBOSE) and the totals. (values PASS FAIL)."
  (let ((pass 0) (fail 0))
    (flet ((check (label ok)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;ok  ~] ~a~%" ok label)))
           (uri (tag) (format nil "urn:cl-xml-xmlns-test:~a:~a" tag (gensym))))
      ;; a fresh registration answers both ways
      (with-fresh-packages (p)
        (let ((a (uri "a")))
          (check "register-namespace returns the package"
                 (eq p (cl-xml-xmlns:register-namespace a p)))
          (check "URI -> package" (eq p (cl-xml-xmlns:find-namespace-package a)))
          (check "package -> URI" (equal a (cl-xml-xmlns:find-namespace-uri p)))
          ;; the same pair again: a no-op
          (check "the same URI for the same package again: no refusal"
                 (null (refusal-of (lambda () (cl-xml-xmlns:register-namespace a p)))))
          (check "…and both entries as they were"
                 (and (eq p (cl-xml-xmlns:find-namespace-package a))
                      (equal a (cl-xml-xmlns:find-namespace-uri p))))))
      ;; a re-point is refused, and nothing is written
      (with-fresh-packages (p)
        (let* ((a (uri "a")) (b (uri "b"))
               (prefix (format nil "cl-xml-xmlns-test-~a" (gensym)))
               (c (progn (cl-xml-xmlns:register-namespace a p)
                         (refusal-of (lambda ()
                                       (cl-xml-xmlns:register-namespace b p :prefix prefix))))))
          (check "a second URI for a registered package: NAMESPACE-PACKAGE-CONFLICT"
                 (typep c 'cl-xml-xmlns:namespace-package-conflict))
          (check "…an ERROR"
                 (typep c 'error))
          (check "…naming the package"
                 (and c (eq p (cl-xml-xmlns:namespace-package-conflict-package c))))
          (check "…the URI it has"
                 (and c (equal a (cl-xml-xmlns:namespace-package-conflict-registered-uri c))))
          (check "…and the URI asked for"
                 (and c (equal b (cl-xml-xmlns:namespace-package-conflict-requested-uri c))))
          (check "…reported with both URIs"
                 (and c (let ((s (princ-to-string c))) (and (search a s) (search b s) t))))
          (check "after the refusal the package still answers its URI"
                 (equal a (cl-xml-xmlns:find-namespace-uri p)))
          (check "…its URI still finds it"
                 (eq p (cl-xml-xmlns:find-namespace-package a)))
          (check "…and the refused URI finds nothing"
                 (null (cl-xml-xmlns:find-namespace-package b)))
          (check "…nor was the refused call's prefix recorded"
                 (null (cl-xml-xmlns:find-prefix-package prefix)))))
      ;; a package registered with no namespace (URI NIL) has one, too
      (with-fresh-packages (p)
        (let ((a (uri "a")))
          (cl-xml-xmlns:register-namespace nil p)
          (check "a no-namespace package again with NIL: no refusal"
                 (null (refusal-of (lambda () (cl-xml-xmlns:register-namespace nil p)))))
          (let ((c (refusal-of (lambda () (cl-xml-xmlns:register-namespace a p)))))
            (check "a URI for a no-namespace package: refused, the registered URI NIL"
                   (and c (null (cl-xml-xmlns:namespace-package-conflict-registered-uri c)))))
          (check "…and the URI finds nothing"
                 (null (cl-xml-xmlns:find-namespace-package a)))))
      ;; a URI registered for one package, asked for another: refused, nothing written
      (with-fresh-packages (p q)
        (let* ((a (uri "a"))
               (prefix (format nil "cl-xml-xmlns-test-~a" (gensym)))
               (c (progn (cl-xml-xmlns:register-namespace a p)
                         (handler-case (progn (cl-xml-xmlns:register-namespace a q :prefix prefix) nil)
                           (cl-xml-xmlns:namespace-registration-conflict (c) c)))))
          (check "a registered URI for a second package: NAMESPACE-URI-CONFLICT"
                 (typep c 'cl-xml-xmlns:namespace-uri-conflict))
          (check "…a NAMESPACE-REGISTRATION-CONFLICT, as the reverse refusal is"
                 (and (typep c 'cl-xml-xmlns:namespace-registration-conflict)
                      (subtypep 'cl-xml-xmlns:namespace-package-conflict
                                'cl-xml-xmlns:namespace-registration-conflict)))
          (check "…naming the URI and both packages"
                 (and c (equal a (cl-xml-xmlns:namespace-uri-conflict-uri c))
                      (eq p (cl-xml-xmlns:namespace-uri-conflict-registered-package c))
                      (eq q (cl-xml-xmlns:namespace-uri-conflict-requested-package c))))
          (check "…reported with the URI"
                 (and c (search a (princ-to-string c)) t))
          (check "after the refusal the URI still finds the first package"
                 (eq p (cl-xml-xmlns:find-namespace-package a)))
          (check "…the second package has no namespace"
                 (null (nth-value 1 (gethash q cl-xml-xmlns::*package-to-uri*))))
          (check "…nor was the refused call's prefix recorded"
                 (null (cl-xml-xmlns:find-prefix-package prefix)))
          (check "…and the first package registered again: a no-op"
                 (null (handler-case (progn (cl-xml-xmlns:register-namespace a p) nil)
                         (cl-xml-xmlns:namespace-registration-conflict (c) c))))))
      ;; plan-0111: a provisional home (an XSD walk's, made before the
      ;; namespace's vocabulary loaded) is adopted by that vocabulary,
      ;; whichever comes first; any other registrar is still refused
      (let* ((tag (gensym))
             (a (uri "walk-first")) (b (uri "vocabulary-first"))
             (fa (format nil "cl-xml-xmlns/test adopted ~a" tag))
             (fb (format nil "cl-xml-xmlns/test owner-first ~a" tag))
             (pa (string-downcase (format nil "cl-xml-xmlns-test-a-~a" tag)))
             (pb (string-downcase (format nil "cl-xml-xmlns-test-b-~a" tag)))
             (names (lambda (p)
                      (let ((out '()))
                        (do-symbols (s p)
                          (when (eq (symbol-package s) p)
                            (push (list (symbol-name s)
                                        (nth-value 1 (find-symbol (symbol-name s) p)))
                                  out)))
                        (sort out #'string< :key #'first))))
             (w (walk-home a "walked")))
        (unwind-protect
             (progn
               (check "a walk's home registered :provisional: its URI finds it"
                      (eq w (cl-xml-xmlns:find-namespace-package a)))
               (check "…and the home is provisional"
                      (cl-xml-xmlns:namespace-provisional-p a))
               (check "an unregistered URI is not provisional"
                      (null (cl-xml-xmlns:namespace-provisional-p (uri "none"))))
               ;; a registrar that is not the URI's vocabulary: refused
               (with-fresh-packages (q)
                 (let ((c (uri-refusal-of (lambda () (cl-xml-xmlns:register-namespace a q)))))
                   (check "another package asked for a provisional home's URI: NAMESPACE-URI-CONFLICT"
                          (typep c 'cl-xml-xmlns:namespace-uri-conflict))
                   (check "…its PROVISIONAL-P true"
                          (and c (cl-xml-xmlns:namespace-uri-conflict-provisional-p c) t))
                   (check "…reported as a provisional home"
                          (and c (search "provisional" (princ-to-string c)) t))
                   (check "…the URI still finds the walk's package, still provisional"
                          (and (eq w (cl-xml-xmlns:find-namespace-package a))
                               (cl-xml-xmlns:namespace-provisional-p a)))))
               ;; walk first, vocabulary second: adopted
               (let ((v (handler-case (define-vocabulary fa a pa '("owned"))
                          (error () nil))))
                 (check "walk first: the vocabulary is the walk's package, renamed"
                        (and (eq v w) (equal fa (package-name w))))
                 (check "…its prefix the nickname"
                        (and (member pa (package-nicknames w) :test #'equal) t))
                 (check "…no longer provisional"
                        (null (cl-xml-xmlns:namespace-provisional-p a)))
                 (check "…its URI finds it, and it answers its URI"
                        (and (eq w (cl-xml-xmlns:find-namespace-package a))
                             (equal a (cl-xml-xmlns:find-namespace-uri w))))
                 (check "…its prefix finds it"
                        (eq w (cl-xml-xmlns:find-prefix-package pa)))
                 (check "…the name the walk interned is the vocabulary's"
                        (eq (symbol-package (find-symbol "walked" (find-package fa))) w))
                 (check "…and its own exports are exported"
                        (eq :external (nth-value 1 (find-symbol "owned" w))))
                 (check "…defined again: the same package, no refusal"
                        (eq w (handler-case (define-vocabulary fa a pa '("owned"))
                                (error () nil)))))
               ;; vocabulary first, walk second: the walk finds the vocabulary
               (let* ((v (define-vocabulary fb b pb '("owned")))
                      (w2 (walk-home b "walked")))
                 (check "vocabulary first: the walk finds the vocabulary's package"
                        (eq v w2))
                 (check "…which is not provisional"
                        (null (cl-xml-xmlns:namespace-provisional-p b)))
                 (check "…the same names, and the same exported ones, in both orders"
                        (equal (funcall names v) (funcall names w)))))
          (forget-vocabulary w pa)
          (forget-vocabulary fb pb)))
      ;; a provisional home whose vocabulary's name a package already has:
      ;; not adopted, the forward re-point refused
      (let* ((tag (gensym))
             (a (uri "name-taken"))
             (f (format nil "cl-xml-xmlns/test taken ~a" tag))
             (pre (string-downcase (format nil "cl-xml-xmlns-test-t-~a" tag)))
             (w (walk-home a "walked"))
             (taken (make-package f :use '())))
        (unwind-protect
             (let ((c (uri-refusal-of (lambda () (define-vocabulary f a pre '("x"))))))
               (check "a provisional home, its vocabulary's name already a package's: refused"
                      (typep c 'cl-xml-xmlns:namespace-uri-conflict))
               (check "…the walk's package keeps its name and its mark"
                      (and (not (equal f (package-name w)))
                           (cl-xml-xmlns:namespace-provisional-p a))))
          (forget-vocabulary w)
          (forget-vocabulary taken pre)))
      ;; an ordinary home met by DEFINE-XML-VOCABULARY: refused, as 95fec58
      (with-fresh-packages (p)
        (let* ((tag (gensym))
               (a (uri "ordinary"))
               (f (format nil "cl-xml-xmlns/test refused ~a" tag))
               (pre (string-downcase (format nil "cl-xml-xmlns-test-r-~a" tag))))
          (cl-xml-xmlns:register-namespace a p)
          (unwind-protect
               (let ((c (uri-refusal-of (lambda () (define-vocabulary f a pre '("x"))))))
                 (check "an ordinary (not provisional) home met by DEFINE-XML-VOCABULARY: refused"
                        (typep c 'cl-xml-xmlns:namespace-uri-conflict))
                 (check "…its PROVISIONAL-P false"
                        (and c (not (cl-xml-xmlns:namespace-uri-conflict-provisional-p c))))
                 (check "…the home keeps its name, and the URI finds it"
                        (and (not (equal f (package-name p)))
                             (eq p (cl-xml-xmlns:find-namespace-package a)))))
            (forget-vocabulary f pre))))
      ;; :provisional for a URI that already finds the package: no mark
      (with-fresh-packages (p)
        (let ((a (uri "already")))
          (cl-xml-xmlns:register-namespace a p)
          (cl-xml-xmlns:register-namespace a p :provisional t)
          (check ":provisional for a URI already the package's: not marked"
                 (null (cl-xml-xmlns:namespace-provisional-p a)))))
      ;; two packages, two URIs: independent
      (with-fresh-packages (p q)
        (let ((a (uri "a")) (b (uri "b")))
          (cl-xml-xmlns:register-namespace a p)
          (check "a second package with its own URI: no refusal"
                 (null (refusal-of (lambda () (cl-xml-xmlns:register-namespace b q)))))
          (check "…each answers its own"
                 (and (equal a (cl-xml-xmlns:find-namespace-uri p))
                      (equal b (cl-xml-xmlns:find-namespace-uri q))))))
      ;; EMIT-SEXP's name-only fallback (serialiser-tests.lisp)
      (serialiser-checks #'check)
      ;; EMIT-ATTRIBUTES skips namespace declarations (serialiser-tests.lisp)
      (declaration-checks #'check)
      ;; a name in an unregistered namespace: (URI . LOCAL) (plan-0153)
      (unregistered-name-checks #'check))
    (format t "~&  cl-xml-xmlns registry and serialiser: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))
