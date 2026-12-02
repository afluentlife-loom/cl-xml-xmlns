;;;; generic-dom-builder.lisp — S-expression list form → FXML DOM.
;;;;
;;;; Namespace-aware: when an element name is a symbol whose package
;;;; has a registered namespace URI, uses create-element-ns.

(in-package #:cl-xml-xmlns)

;;; ---------------------------------------------------------------
;;; PREDICATE
;;; ---------------------------------------------------------------

(defun attribute-list-p (form)
  "True if FORM is an attribute alist — a cons whose CAR is itself
   a cons (the first dotted pair).

   Distinguishes ((id . \"t1\") (class . \"info\")) from child elements.
   An attribute alist never appears bare — only as the second form
   of an element, immediately after the tag name. Children of an
   element are either strings (text nodes) or lists starting with
   a symbol (nested elements); neither can be a cons-of-cons, so
   the structural test is unambiguous without inspecting values.

   This was originally `(stringp (cdar form))` — that was
   defensive, assuming attribute values are always strings. With
   typed-atom values (URI symbols, numbers, dates), the value-type
   check would incorrectly reject valid attribute alists. The
   structural predicate is correct and more permissive.

   NIL is the EMPTY attribute list: emit-sexp writes it in the attribute
   place of an element with no attributes whose first child is named by a
   (URI . LOCAL) cons, a child that would otherwise read as an attribute
   list (cl-xml-vocabularies plan-0153). No child is NIL, so a NIL there
   can only be the attribute place."
  (or (null form)
      (and (consp form)
           (consp (car form)))))

(defun declaration-key-p (key)
  "True if KEY, an attribute key of the s-xml form, is a namespace
   declaration: a symbol in the xmlns package (com.afluentlife.xmlns) —
   xmlns for the default namespace, else the prefix's symbol. emit-sexp
   writes an element's declarations so (cl-xml-vocabularies plan-0139)."
  (and (symbolp key)
       (eq (symbol-package key) (find-package "com.afluentlife.xmlns"))))

;;; ---------------------------------------------------------------
;;; S-EXPRESSION → FXML DOM
;;; ---------------------------------------------------------------

(defun build-dom (sexp &optional document)
  "Build an FXML DOM tree from the s-expression list form.

   If DOCUMENT is NIL, creates a new document with the top-level
   element as document element. If DOCUMENT is provided, builds
   a subtree that can be inserted into that document.

   Returns the FXML DOM document (if created) or the root element."
  (if document
      (build-element sexp document)
      (let* ((doc (make-document))
             (root (build-element sexp doc)))
        (dom:append-child doc root)
        doc)))

(defun build-element (sexp document &optional scope)
  "Build a single FXML DOM element from an s-expression form.
   Returns the element node.

   A name in a namespace — a symbol whose package has a registered
   namespace URI, or a (URI . LOCAL) cons (emit-sexp's name in an
   unregistered namespace, cl-xml-vocabularies plan-0153) — is built with
   dom:create-element-ns / dom:set-attribute-ns, under the prefix the
   form's own declarations bind to its URI where it is used (NAME-PREFIX;
   SCOPE is the (PREFIX . URI) declarations of the ancestors, nearest
   first). Until plan-0153 every such name was built with no prefix, so a
   prefixed element came back in the default namespace's place."
  (let* ((tag (car sexp))
         (rest (cdr sexp))
         (attrs (when (attribute-list-p (car rest))
                  (pop rest)))
         (children rest)
         (scope (append (loop for (key . value) in attrs
                              when (declaration-key-p key)
                                collect (cons (if (string= (symbol-name key) "xmlns")
                                                  ""
                                                  (symbol-name key))
                                              value))
                        scope))
         (name (element-name tag))
         (ns-uri (name-namespace-uri tag))
         (element (if ns-uri
                      (dom:create-element-ns document ns-uri
                                             (prefixed-name name (name-prefix ns-uri scope t)))
                      (dom:create-element document name))))
    ;; Set attributes. A key in the xmlns package is a namespace
    ;; declaration (emit-sexp's shape, cl-xml-vocabularies plan-0139): the
    ;; symbol xmlns the default namespace, any other the prefix it names.
    (loop for (key . value) in attrs
          for attr-name = (element-name key)
          for attr-uri = (name-namespace-uri key)
          do (cond
               ((declaration-key-p key)
                (dom:set-attribute-ns element "http://www.w3.org/2000/xmlns/"
                                      (if (string= attr-name "xmlns")
                                          "xmlns"
                                          (concatenate 'string "xmlns:" attr-name))
                                      value))
               (attr-uri
                (dom:set-attribute-ns element attr-uri
                                      (prefixed-name attr-name (name-prefix attr-uri scope nil))
                                      value))
               (t
                (dom:set-attribute element attr-name value))))
    ;; Build children
    (dolist (child children)
      (dom:append-child element
                        (if (stringp child)
                            (dom:create-text-node document child)
                            (build-element child document scope))))
    element))

(defun element-name (name)
  "Coerce an element or attribute name to its local-name string.
   Symbols yield their symbol-name (already case-correct under
   the preserve-case readtable). Strings pass through. A (URI . LOCAL)
   cons, emit-sexp's name in an unregistered namespace, yields LOCAL
   (cl-xml-vocabularies plan-0153)."
  (etypecase name
    (symbol (symbol-name name))
    (string name)
    (cons (cdr name))))

(defun name-namespace-uri (name)
  "The namespace URI of an s-xml element or attribute NAME, or NIL: a
   symbol's package's registered URI, a (URI . LOCAL) cons's URI; a
   string is in no namespace (cl-xml-vocabularies plan-0153)."
  (cond ((symbolp name) (find-namespace-uri (symbol-package name)))
        ((consp name) (car name))
        (t nil)))

(defun name-prefix (uri scope element-p)
  "The prefix SCOPE binds to URI where its nearest declaration of that
   prefix is to URI (a prefix rebound nearer to another URI does not
   serve); the default namespace \"\" only for an element (ELEMENT-P); xml
   for the XML namespace; else NIL. SCOPE is a list of (PREFIX . URI),
   nearest first (cl-xml-vocabularies plan-0153)."
  (if (string= uri "http://www.w3.org/XML/1998/namespace")
      "xml"
      (loop for (prefix . bound) in scope
            when (and (string= bound uri)
                      (string= (cdr (assoc prefix scope :test #'string=)) uri)
                      (or element-p (plusp (length prefix))))
              return prefix)))

(defun prefixed-name (local prefix)
  "LOCAL qualified by PREFIX, or LOCAL alone for NIL or the default \"\"."
  (if (and prefix (plusp (length prefix)))
      (concatenate 'string prefix ":" local)
      local))
