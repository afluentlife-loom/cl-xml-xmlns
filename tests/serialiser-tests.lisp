;;;; tests/serialiser-tests.lisp — EMIT-SEXP's name-only fallback
;;;; (INTERN-NAME): a name with no namespace is the PRIMARY package's
;;;; external symbol of that name or a string, never another registered
;;;; vocabulary's (cl-xml-vocabularies plan-0120), and a string under a
;;;; primary that has a namespace URI (plan-0183); a name in an
;;;; unregistered namespace is (URI . LOCAL) whatever the primary exports
;;;; (plan-0153, plan-0173). The
;;;; same answers whichever vocabulary registered first, and after another
;;;; vocabulary exports more names (as a schema walk does). And EMIT-ATTRIBUTES:
;;;; a namespace declaration, told by its namespace URI (plan-0125), is
;;;; emitted first in its element's attribute list as an xmlns-package key,
;;;; and BUILD-DOM makes it a declaration again (DECLARATION-CHECKS,
;;;; plan-0139). Both run by RUN in
;;;; registry-tests.lisp; the vocabularies made here are taken out of
;;;; every registry table and deleted afterwards.

(in-package #:cl-xml-xmlns/test)

(defun emitted-names (xml primary)
  "EMIT-SEXP of XML (its document element's children, each an empty
   element) with PRIMARY as :PRIMARY-PACKAGE: each child's name, a symbol,
   a string or a (URI . LOCAL) cons. The document element's attribute
   place, when there is one, is skipped as every reader skips it, by
   ATTRIBUTE-LIST-P: its declarations, or the NIL EMIT-SEXP writes before
   a cons-named first child (cl-xml-vocabularies plan-0153, plan-0173)."
  (let ((form (cl-xml-xmlns:emit-sexp (fxml:parse xml (cl-xml-xmlns:make-sax-builder))
                                      :primary-package primary)))
    (mapcar #'first
            (if (and (rest form) (cl-xml-xmlns:attribute-list-p (second form)))
                (cddr form)
                (rest form)))))

(defun serialiser-checks (check)
  "The fallback's checks, each reported through CHECK (LABEL OK)."
  (dolist (order '(:a-first :b-first))
    (let* ((tag (gensym))
           (fa (format nil "cl-xml-xmlns/test emit-a ~a" tag))
           (fb (format nil "cl-xml-xmlns/test emit-b ~a" tag))
           (pa (string-downcase (format nil "cl-xml-xmlns-test-ea-~a" tag)))
           (pb (string-downcase (format nil "cl-xml-xmlns-test-eb-~a" tag)))
           (ua (format nil "urn:cl-xml-xmlns-test:emit-a:~a" tag))
           (ub (format nil "urn:cl-xml-xmlns-test:emit-b:~a" tag))
           (fc (format nil "cl-xml-xmlns/test emit-c ~a" tag))
           (pc (string-downcase (format nil "cl-xml-xmlns-test-ec-~a" tag)))
           (doc "<r><shared/><own-a/><own-b/><later/><nowhere/></r>")
           (a nil) (b nil) (c nil))
      (unwind-protect
           (flet ((define-a () (setf a (define-vocabulary fa ua pa '("shared" "own-a"))))
                  (define-b () (setf b (define-vocabulary fb ub pb '("shared" "own-b"))))
                  (say (label) (format nil "~(~a~): ~a" order label)))
             (if (eq order :a-first)
                 (progn (define-a) (define-b))
                 (progn (define-b) (define-a)))
             (funcall check (say "no primary: every no-namespace name a string")
                      (equal (emitted-names doc nil)
                             '("shared" "own-a" "own-b" "later" "nowhere")))
             ;; a and b each have a namespace URI, so a primary's symbol is a
             ;; name in that URI (cl-xml-vocabularies plan-0183, decision 206).
             ;; RE-STATED: these two checks were plan-0120's "primary b: b's
             ;; own names b's, a's a string" and "primary a: a's own names
             ;; a's, b's a string", and expected b's (a's) symbols for the
             ;; no-namespace shared and own-b (own-a). That answer was the
             ;; loss: the symbol is a name in ub (ua), so <shared/> came back
             ;; from the s-xml form in ub, not in no namespace. plan-0120's
             ;; rule is kept for a primary with NO namespace URI: c, below.
             (funcall check (say "primary b, which has a URI: every no-namespace name a string, its own included")
                      (equal (emitted-names doc b)
                             '("shared" "own-a" "own-b" "later" "nowhere")))
             (funcall check (say "primary a, which has a URI: every no-namespace name a string, its own included")
                      (equal (emitted-names doc a)
                             '("shared" "own-a" "own-b" "later" "nowhere")))
             (funcall check (say "BUILD-DOM of primary b's form: every element back in no namespace")
                      (let ((dom (cl-xml-xmlns:build-dom (emitted doc b))))
                        (every (lambda (el) (null (fxml.dom:namespace-uri el)))
                               (cons (fxml.dom:document-element dom)
                                     (coerce (fxml.dom:child-nodes (fxml.dom:document-element dom)) 'list)))))
             ;; another vocabulary exports a name later, as a schema walk does
             (export (intern "later" a) a)
             (funcall check (say "a exports later: still a string with no primary or primary b")
                      (and (equal (emitted-names doc nil)
                                  '("shared" "own-a" "own-b" "later" "nowhere"))
                           (equal (fourth (emitted-names doc b)) "later")))
             ;; RE-STATED: this was plan-0120's "…and a's symbol with a
             ;; primary", which expected a's later: a name in ua, the same
             ;; loss as above (plan-0183). c carries the widening check.
             (funcall check (say "…and a string with primary a, which has a URI")
                      (equal (fourth (emitted-names doc a)) "later"))
             ;; plan-0120's rule, for a primary with NO namespace URI (as
             ;; cl-dita's is): its own externals are its symbols, which are
             ;; names in no namespace, so the answer loses nothing.
             (setf c (define-vocabulary fc nil pc '("shared" "own-a")))
             (funcall check (say "primary c, which has no URI: c's own names c's, the rest strings")
                      (equal (emitted-names doc c)
                             (list (find-symbol "shared" c) (find-symbol "own-a" c)
                                   "own-b" "later" "nowhere")))
             (export (intern "later" c) c)
             (funcall check (say "c exports later: c's symbol with primary c, a string with b or none")
                      (and (eq (fourth (emitted-names doc c)) (find-symbol "later" c))
                           (equal (fourth (emitted-names doc b)) "later")
                           (equal (fourth (emitted-names doc nil)) "later")))
             (intern "nowhere" c)
             (funcall check (say "an internal symbol of primary c: a string")
                      (equal (fifth (emitted-names doc c)) "nowhere"))
             (funcall check (say "BUILD-DOM of primary c's form: c's names back in no namespace")
                      (let ((el (fxml.dom:first-child
                                 (fxml.dom:document-element (cl-xml-xmlns:build-dom (emitted doc c))))))
                        (and (null (fxml.dom:namespace-uri el))
                             (equal (fxml.dom:node-name el) "shared"))))
             (funcall check (say "a's namespace with primary c: a's symbols")
                      (equal (emitted-names (format nil "<r><u:shared xmlns:u='~a'/></r>" ua) c)
                             (list (find-symbol "shared" a))))
             ;; an internal symbol of the primary is not its name
             (intern "nowhere" b)
             (funcall check (say "an internal symbol of the primary: a string")
                      (equal (fifth (emitted-names doc b)) "nowhere"))
             ;; an unregistered namespace is the (URI . LOCAL) cons, the
             ;; primary's export of the local name or not (cl-xml-vocabularies
             ;; plan-0173, decision 153). RE-STATED: this check was plan-0120's
             ;; "an unregistered namespace the same as none", then plan-0153's
             ;; "the primary's, else (URI . LOCAL)", and expected b's symbol
             ;; for u:shared. That answer was the loss: b's shared is a name
             ;; in b's namespace (ub), so u:shared came back from the s-xml
             ;; form in ub, not in its own. (Each child declares u: before
             ;; plan-0125 EMIT-SEXP emitted a declaration as an attribute
             ;; pair, which on the root would have been its first child.)
             (funcall check (say "an unregistered namespace: (URI . LOCAL), though primary b exports shared")
                      (equal (emitted-names "<r><u:shared xmlns:u='urn:cl-xml-xmlns-test:unregistered'/><u:own-a xmlns:u='urn:cl-xml-xmlns-test:unregistered'/></r>" b)
                             (list (cons "urn:cl-xml-xmlns-test:unregistered" "shared")
                                   (cons "urn:cl-xml-xmlns-test:unregistered" "own-a"))))
             (funcall check (say "…the same with primary a, which exports both, and with none")
                      (let ((expected (list (cons "urn:cl-xml-xmlns-test:unregistered" "shared")
                                            (cons "urn:cl-xml-xmlns-test:unregistered" "own-a"))))
                        (and (equal (emitted-names "<r><u:shared xmlns:u='urn:cl-xml-xmlns-test:unregistered'/><u:own-a xmlns:u='urn:cl-xml-xmlns-test:unregistered'/></r>" a)
                                    expected)
                             (equal (emitted-names "<r><u:shared xmlns:u='urn:cl-xml-xmlns-test:unregistered'/><u:own-a xmlns:u='urn:cl-xml-xmlns-test:unregistered'/></r>" nil)
                                    expected))))
             (funcall check (say "an unregistered prefixed attribute the primary exports: (URI . LOCAL)")
                      (equal (car (find-if-not #'cl-xml-xmlns:declaration-key-p
                                               (second (emitted "<r xmlns:u='urn:cl-xml-xmlns-test:unregistered' u:shared='1'/>" b))
                                               :key #'car))
                             (cons "urn:cl-xml-xmlns-test:unregistered" "shared")))
             (funcall check (say "an unregistered DEFAULT namespace's name the primary exports: (URI . LOCAL)")
                      (equal (emitted-names "<r xmlns='urn:cl-xml-xmlns-test:unregistered'><shared/></r>" b)
                             (list (cons "urn:cl-xml-xmlns-test:unregistered" "shared"))))
             (funcall check (say "BUILD-DOM of it: back in its own namespace, not b's")
                      (let ((el (fxml.dom:first-child
                                 (fxml.dom:document-element
                                  (cl-xml-xmlns:build-dom
                                   (emitted "<r xmlns:u='urn:cl-xml-xmlns-test:unregistered'><u:shared/></r>" b))))))
                        (and (equal (fxml.dom:namespace-uri el) "urn:cl-xml-xmlns-test:unregistered")
                             (equal (fxml.dom:local-name el) "shared"))))
             ;; a registered namespace: the URI decides, whatever the primary
             (funcall check (say "a's namespace with primary b: a's symbols")
                      (equal (emitted-names (format nil "<r><u:shared xmlns:u='~a'/><u:own-a xmlns:u='~:*~a'/></r>" ua) b)
                             (list (find-symbol "shared" a) (find-symbol "own-a" a)))))
        (forget-vocabulary fa pa)
        (forget-vocabulary fb pb)
        (forget-vocabulary fc pc)))))

(defun emitted (xml &optional primary)
  "EMIT-SEXP of XML, parsed by make-sax-builder, with PRIMARY as
   :PRIMARY-PACKAGE."
  (cl-xml-xmlns:emit-sexp (fxml:parse xml (cl-xml-xmlns:make-sax-builder))
                          :primary-package primary))

(defun xmlns-key (name)
  "The xmlns package's symbol NAME: a declaration's key in the s-xml form."
  (intern name "com.afluentlife.xmlns"))

(defun declaration-checks (check)
  "EMIT-ATTRIBUTES's checks for namespace declarations, each reported
   through CHECK (LABEL OK). A declaration is told by its namespace URI
   (cl-xml-vocabularies plan-0125) and emitted FIRST in its element's
   attribute list as an xmlns-package key, the default namespace's key the
   symbol xmlns (plan-0139; plan-0125's checks asserted it was dropped).
   Attribute order within each group is the DOM's, so pairs compare as
   sets, and the declarations-first order is checked by position."
  (let* ((tag (gensym))
         (full (format nil "cl-xml-xmlns/test decl ~a" tag))
         (prefix (string-downcase (format nil "cl-xml-xmlns-test-d-~a" tag)))
         (uri (format nil "urn:cl-xml-xmlns-test:decl:~a" tag))
         (fresh (string-downcase (format nil "p139-fresh-~a" tag)))
         (v nil))
    (flet ((same-pairs (a b) (alexandria:set-equal a b :test #'equal))
           (declarations-first-p (pairs)
             (let ((n (count-if #'cl-xml-xmlns:declaration-key-p pairs :key #'car)))
               (every #'cl-xml-xmlns:declaration-key-p (mapcar #'car (subseq pairs 0 n))))))
      (unwind-protect
           (progn
             ;; v exports u and k, the prefixes the documents below declare
             (setf v (define-vocabulary full uri prefix '("u" "k" "item" "kind")))
             (funcall check "a prefixed and a default declaration: xmlns-package pairs, before the attribute"
                      (let ((form (emitted "<r xmlns='urn:cl-xml-xmlns-test:default' xmlns:u='urn:cl-xml-xmlns-test:u' a='1'/>")))
                        ;; r is in the unregistered default namespace: (URI . LOCAL)
                        ;; since cl-xml-vocabularies plan-0153, "r" before
                        (and (equal (first form) (cons "urn:cl-xml-xmlns-test:default" "r"))
                             (same-pairs (second form)
                                         (list (cons (xmlns-key "xmlns") "urn:cl-xml-xmlns-test:default")
                                               (cons (xmlns-key "u") "urn:cl-xml-xmlns-test:u")
                                               (cons "a" "1")))
                             (declarations-first-p (second form))
                             (equal (car (car (last (second form)))) "a"))))
             (funcall check "the default namespace's key is the xmlns package's external symbol xmlns"
                      (let ((key (car (first (second (emitted "<r xmlns='urn:cl-xml-xmlns-test:default'/>"))))))
                        (multiple-value-bind (sym status) (find-symbol "xmlns" "com.afluentlife.xmlns")
                          (and (eq key sym) (eq status :external)))))
             (funcall check "an element whose only attributes are declarations: its declarations' list"
                      (equal (emitted "<r xmlns:u='urn:cl-xml-xmlns-test:u'><k xmlns:k='urn:cl-xml-xmlns-test:k'/>t</r>")
                             (list "r" (list (cons (xmlns-key "u") "urn:cl-xml-xmlns-test:u"))
                                   (list "k" (list (cons (xmlns-key "k") "urn:cl-xml-xmlns-test:k")))
                                   "t")))
             (funcall check "a primary package exporting the prefix's name: still the xmlns package's key"
                      (let ((form (emitted "<r xmlns:u='urn:cl-xml-xmlns-test:u' xmlns:k='urn:cl-xml-xmlns-test:k'/>" v)))
                        (same-pairs (second form)
                                    (list (cons (xmlns-key "u") "urn:cl-xml-xmlns-test:u")
                                          (cons (xmlns-key "k") "urn:cl-xml-xmlns-test:k")))))
             (funcall check "the declared namespace's own element and attribute: v's symbols, beside a's string and the declaration"
                      (let ((form (emitted (format nil "<d:item xmlns:d='~a' d:kind='x' a='1'/>" uri))))
                        (and (eq (first form) (find-symbol "item" v))
                             (same-pairs (second form)
                                         (list (cons (xmlns-key "d") uri)
                                               (cons (find-symbol "kind" v) "x") (cons "a" "1"))))))
             (funcall check "an undeclaration (xmlns=\"\"): the default's key with \"\""
                      (equal (emitted "<r xmlns='urn:cl-xml-xmlns-test:default'><c xmlns=''/></r>")
                             ;; r in the unregistered default: (URI . LOCAL)
                             ;; (plan-0153); c, undeclared, in none: a string
                             (list (cons "urn:cl-xml-xmlns-test:default" "r")
                                   (list (cons (xmlns-key "xmlns") "urn:cl-xml-xmlns-test:default"))
                                   (list "c" (list (cons (xmlns-key "xmlns") ""))))))
             (funcall check "an unregistered prefix's symbol is interned, not exported"
                      (and (emitted (format nil "<r xmlns:~a='urn:cl-xml-xmlns-test:fresh'/>" fresh))
                           (eq (nth-value 1 (find-symbol fresh "com.afluentlife.xmlns")) :internal)))
             (funcall check "build-dom of the result: declarations, in the xmlns namespace, and the attribute"
                      (let* ((dom (cl-xml-xmlns:build-dom
                                   (emitted "<r xmlns:u='urn:cl-xml-xmlns-test:u' xmlns='urn:cl-xml-xmlns-test:default' a='1'/>")))
                             (attrs (fxml.dom:attributes (fxml.dom:document-element dom))))
                        (alexandria:set-equal
                         (loop for i below (fxml.dom:length attrs)
                               for a = (fxml.dom:item attrs i)
                               collect (list (fxml.dom:node-name a) (fxml.dom:namespace-uri a)))
                         '(("xmlns:u" "http://www.w3.org/2000/xmlns/")
                           ("xmlns" "http://www.w3.org/2000/xmlns/")
                           ("a" nil))
                         :test #'equal)))
             (funcall check "emit-sexp of build-dom of an emit-sexp result: the same (pairs as sets)"
                      (let* ((form (emitted (format nil "<r xmlns:u='urn:cl-xml-xmlns-test:u' xmlns:~a='urn:cl-xml-xmlns-test:fresh' a='1'><c xmlns:u='urn:cl-xml-xmlns-test:u2'/></r>" fresh)))
                             (again (cl-xml-xmlns:emit-sexp (cl-xml-xmlns:build-dom form))))
                        (and (equal (first again) (first form))
                             (same-pairs (second again) (second form))
                             (declarations-first-p (second again))
                             (equal (cddr again) (cddr form)))))
             (funcall check "write-sexp's text reads back EQUAL, an unregistered prefix included"
                      (let ((form (emitted (format nil "<r xmlns='urn:cl-xml-xmlns-test:default' xmlns:~a='urn:cl-xml-xmlns-test:fresh'/>" fresh))))
                        (equal (let ((*readtable* (named-readtables:ensure-readtable :xml-preserve-case)))
                                 (read-from-string (cl-xml-xmlns:sexp-to-string form :pretty nil)))
                               form)))
             (funcall check "a declaration with no namespace URI (build-dom of a string key): told by its name, emitted as a declaration"
                      (let ((form (cl-xml-xmlns:emit-sexp
                                   (cl-xml-xmlns:build-dom
                                    '("r" (("xmlns:p" . "urn:cl-xml-xmlns-test:p")
                                           ("xmlns" . "urn:cl-xml-xmlns-test:d")
                                           ("a" . "1")))))))
                        (same-pairs (second form)
                                    (list (cons (xmlns-key "p") "urn:cl-xml-xmlns-test:p")
                                          (cons (xmlns-key "xmlns") "urn:cl-xml-xmlns-test:d")
                                          (cons "a" "1"))))))
        (forget-vocabulary full prefix)))))

(defun unregistered-name-checks (check)
  "EMIT-SEXP's name in an unregistered namespace and its readers here,
   each reported through CHECK (LABEL OK) (cl-xml-vocabularies plan-0153):
   the (URI . LOCAL) cons for an element and an attribute, a no-namespace
   name still a string; the empty attribute list NIL before a first child
   so named, which ATTRIBUTE-LIST-P reads as that; BUILD-DOM builds the
   cons in its namespace under the declared prefix, and EMIT-SEXP of the
   result is the same form; WRITE-SEXP's text reads back EQUAL."
  (let* ((u "urn:cl-xml-xmlns-test:unregistered-153")
         (doc (format nil "<r xmlns:h='~a'><m><h:c h:a='1' d='2'>t</h:c><n/></m><h:e/></r>" u))
         (form (emitted doc))
         (m (third form))
         (c (third m)))
    (funcall check "an unregistered prefixed element: (URI . LOCAL)"
             (equal (car c) (cons u "c")))
    (funcall check "an unregistered prefixed attribute: (URI . LOCAL); an unqualified one a string"
             (equal (sort (copy-list (second c)) #'string< :key (lambda (p) (princ-to-string (car p))))
                    (sort (list (cons (cons u "a") "1") (cons "d" "2")) #'string<
                          :key (lambda (p) (princ-to-string (car p))))))
    (funcall check "a no-namespace element: still a string" (equal (car m) "m"))
    (funcall check "the empty attribute list NIL before a first child so named"
             (and (null (second m)) (consp (third m)) (equal (car (third m)) (cons u "c"))))
    (funcall check "no NIL where the first child is not so named (h:e is not first)"
             (equal (car (fourth form)) (cons u "e")))
    (funcall check "ATTRIBUTE-LIST-P: NIL is the empty attribute list"
             (cl-xml-xmlns:attribute-list-p nil))
    (funcall check "ATTRIBUTE-LIST-P: still T for pairs, NIL for a child list"
             (and (cl-xml-xmlns:attribute-list-p '(("a" . "1")))
                  (not (cl-xml-xmlns:attribute-list-p '("t")))))
    (let* ((dom (cl-xml-xmlns:build-dom form))
           (hc (fxml.dom:first-child (fxml.dom:first-child (fxml.dom:document-element dom)))))
      (funcall check "BUILD-DOM: the cons element in its namespace, under the declared prefix"
               (and (equal (fxml.dom:namespace-uri hc) u) (equal (fxml.dom:local-name hc) "c")
                    (equal (fxml.dom:prefix hc) "h")))
      (funcall check "BUILD-DOM: the cons attribute in its namespace"
               (equal (fxml.dom:get-attribute-ns hc u "a") "1"))
      (funcall check "EMIT-SEXP of BUILD-DOM of the form: the same names and NIL cell"
               (let ((again (cl-xml-xmlns:emit-sexp dom)))
                 (and (equal (car (third (third again))) (cons u "c"))
                      (null (second (third again)))
                      (equal (car (fourth again)) (cons u "e"))))))
    (funcall check "WRITE-SEXP's text reads back EQUAL"
             (equal form (let ((*readtable* (named-readtables:ensure-readtable :xml-preserve-case)))
                           (read-from-string (cl-xml-xmlns:sexp-to-string form :pretty nil)))))))
