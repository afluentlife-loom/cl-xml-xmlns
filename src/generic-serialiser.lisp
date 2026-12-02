;;;; generic-serialiser.lisp — FXML DOM → s-expression list form.
;;;;
;;;; Multi-package-aware: a namespaced element or attribute name resolves
;;;; to its namespace URI's registered vocabulary package; a name in an
;;;; unregistered namespace to the cons (URI . LOCAL); a name with no
;;;; namespace to the primary package's symbol when the primary has no
;;;; namespace URI, else a string. Primary
;;;; package symbols emit unqualified. Other packages emit with their
;;;; prefix (via the reading package's local-nicknames and CL's printer).

(in-package #:cl-xml-xmlns)

;;; ---------------------------------------------------------------
;;; FXML DOM → S-EXPRESSION
;;; ---------------------------------------------------------------

(defun emit-sexp (node &key primary-package)
  "Convert an FXML DOM node to the s-expression list form.

   PRIMARY-PACKAGE is the vocabulary package (a package) whose symbols
   emit unqualified; NIL when not given.

   A name in a registered namespace emits as a symbol of that namespace's
   package. A name with no namespace emits as PRIMARY-PACKAGE's external
   symbol of that name, else as a string (intern-name;
   cl-xml-vocabularies plan-0120), and only when PRIMARY-PACKAGE has no
   namespace URI, since its symbol is a name in that URI (plan-0183);
   without PRIMARY-PACKAGE always a string. A name in an unregistered namespace is the cons
   (URI . LOCAL), so it keeps its namespace (cl-xml-vocabularies
   plan-0153), whatever PRIMARY-PACKAGE exports (plan-0173); an element
   with no attributes whose first child is so named gets the empty
   attribute list NIL before it (intern-name/ns, emit-element).

   An element's namespace declarations (xmlns, xmlns:p) come first in its
   attribute list as xmlns-package keys, (xmlns . \"U\") for the default
   namespace and (xmlns::p . \"U\") for a prefix, so the namespaces it
   declares survive even when no name uses them (emit-attributes,
   declaration-key; cl-xml-vocabularies plan-0139; until then they were
   dropped, plan-0125)."
  (etypecase node
    (fxml.dom:document
     (emit-sexp (dom:document-element node)
                :primary-package primary-package))
    (fxml.dom:element
     (emit-element node primary-package))
    (fxml.dom:text
     (dom:data node))))

(defun emit-element (element primary-package)
  "Emit a single element as an s-expression form."
  (let* ((name (intern-name/ns (element-local-name element)
                               (dom:namespace-uri element)
                               primary-package))
         (attrs (emit-attributes element primary-package))
         (children (emit-children element primary-package)))
    (cond
      ((and attrs children) (list* name attrs children))
      (attrs (list name attrs))
      ;; A first child named by a (URI . LOCAL) cons has the shape of an
      ;; attribute list (its car is a cons), so the empty attribute list
      ;; NIL takes the attribute place before it; ATTRIBUTE-LIST-P reads
      ;; NIL as that (cl-xml-vocabularies plan-0153).
      ((and children (consp (first children)) (consp (car (first children))))
       (list* name nil children))
      (children (cons name children))
      (t (list name)))))

(defun element-local-name (element)
  "Get the local name of an element, falling back to tag-name."
  (or (dom:local-name element)
      (dom:tag-name element)))

(defun namespace-declaration-p (attr)
  "True if ATTR is a namespace declaration, xmlns=\"...\" or xmlns:p=\"...\".

   A namespace-aware DOM (FXML's, through make-sax-builder) puts both in
   the xmlns namespace, http://www.w3.org/2000/xmlns/, and gives xmlns:p
   the local name p, so it is the namespace URI that tells
   (cl-xml-vocabularies plan-0125); testing the local name for \"xmlns:\"
   never matched a prefixed declaration. An attribute with no namespace
   (a DOM built without namespace processing, or by build-dom from a
   string key) is a declaration when its qualified name is xmlns or
   begins xmlns:."
  (let ((ns (dom:namespace-uri attr)))
    (if (and ns (plusp (length ns)))
        (string= ns "http://www.w3.org/2000/xmlns/")
        (let ((qname (dom:node-name attr)))
          (or (string= qname "xmlns")
              (alexandria:starts-with-subseq "xmlns:" qname))))))

(defun declaration-key (attr)
  "The s-xml key of namespace declaration ATTR: for the default namespace
   (xmlns=\"...\") the xmlns package's own external symbol xmlns, the
   symbol every reading package imports; for xmlns:p=\"...\" the symbol
   named p in the xmlns package, interned there but not exported (a
   registered prefix's symbol is already external; an unregistered one
   prints xmlns::p, which reads in an image where nothing exported it).

   The prefix xmlns may never be declared (XML Namespaces 1.0 section 3),
   so no prefix's symbol is the default's key; the #X reader macro, and
   cl-xml-vocabularies' EXTRACT-XMLNS-BINDINGS and s-xml navigator, already
   read the symbol xmlns so (cl-xml-vocabularies plan-0139). The prefix is
   taken from the qualified name, so a DOM built with or without namespace
   processing gives the same key."
  (let ((qname (dom:node-name attr))
        (xmlns-pkg (find-package "com.afluentlife.xmlns")))
    (intern (if (string= qname "xmlns") "xmlns" (subseq qname 6))
            xmlns-pkg)))

(defun emit-attributes (element primary-package)
  "Collect element attributes as an alist, or NIL if none.

   The element's namespace declarations come FIRST, in document order, as
   (KEY . URI) pairs, KEY the xmlns package's symbol for the prefix, or its
   symbol xmlns for the default namespace (declaration-key); an
   undeclaration (xmlns=\"\") is the pair with \"\". Then its attributes.
   The declarations are kept so that a namespace used only inside an
   attribute value (exclude-result-prefixes, an XPath, as=\"xs:...\") or
   not at all, a default namespace and a redeclaration survive the s-xml
   form and come back as declarations (cl-xml-vocabularies plan-0139).
   Declarations are told by their namespace URI, not their local name
   (namespace-declaration-p; plan-0125)."
  (let ((attrs (dom:attributes element)))
    (when (and attrs (plusp (dom:length attrs)))
      (loop for i below (dom:length attrs)
            for attr = (dom:item attrs i)
            for attr-name = (or (dom:local-name attr) (dom:node-name attr))
            if (namespace-declaration-p attr)
              collect (cons (declaration-key attr) (dom:value attr))
                into declarations
            else
              collect (cons (let ((ns (dom:namespace-uri attr)))
                              ;; A prefixed attribute (xml:id, xsi:type) is
                              ;; resolved by its namespace; an UNqualified
                              ;; attribute has no namespace and stays a string
                              ;; (never name-scanned — that risked a spurious
                              ;; collision with some vocab's element name).
                              (if (and ns (plusp (length ns)))
                                  (intern-name/ns attr-name ns primary-package)
                                  attr-name))
                            (dom:value attr))
                into attributes
            finally (return (append declarations attributes))))))

(defun emit-children (element primary-package)
  "Collect element children as a list of s-expression forms."
  (let ((children (dom:child-nodes element))
        (result '()))
    (when children
      (loop for i below (dom:length children)
            for child = (dom:item children i)
            for child-type = (dom:node-type child)
            do (case child-type
                 (:element
                  (push (emit-element child primary-package) result))
                 (:text
                  (let ((data (dom:data child)))
                    (when (plusp (length data))
                      (push data result)))))))
    (nreverse result)))

;;; ---------------------------------------------------------------
;;; SYMBOL RESOLUTION — multi-package
;;; ---------------------------------------------------------------

(defun intern-name/ns (local-name namespace-uri primary-package)
  "Resolve LOCAL-NAME using its NAMESPACE-URI: the URI's registered
   vocabulary package decides identity, so a name that also exists in
   another vocabulary lands in the RIGHT one (xsl:sequence → the xsl
   package, not xs:sequence; xsl:for-each → xsl, not fn). A name in an
   UNREGISTERED namespace is the cons (NAMESPACE-URI . LOCAL-NAME), both
   strings, so that it keeps its namespace (a string is a name in no
   namespace); S-XML-TO-XML-STRING writes it under the prefix its
   declaration binds (cl-xml-vocabularies plan-0153). The URI wins there
   over PRIMARY-PACKAGE too: its external symbol of the same local name is
   a name in the PRIMARY's namespace (none for a vocabulary without a
   URI), so answering it moved the name out of its own
   (cl-xml-vocabularies plan-0173, decision 153; until then plan-0120's
   fallback answered it). A name with no namespace falls back to
   intern-name: the primary package's external symbol when the primary
   has no namespace URI, else a string (plan-0183)."
  (let* ((namespaced (and namespace-uri (plusp (length namespace-uri))))
         (pkg (and namespaced (find-namespace-package namespace-uri))))
    (cond (pkg (intern local-name pkg)) ; namespace is authoritative
          (namespaced (cons namespace-uri local-name))
          (t (intern-name local-name primary-package)))))

(defun intern-name (name primary-package)
  "Resolve NAME, which has no namespace, to PRIMARY-PACKAGE's external
   symbol of that name when PRIMARY-PACKAGE has NO namespace URI;
   otherwise return NAME, a string. With no PRIMARY-PACKAGE, always NAME.
   A name in an unregistered namespace is never asked here: it is
   (URI . LOCAL) whatever the primary exports (intern-name/ns;
   cl-xml-vocabularies plan-0173).

   Name-only fallback for intern-name/ns. Only the primary package is
   asked (cl-xml-vocabularies plan-0120): a name without a namespace URI
   has no claim on any other vocabulary, and scanning every registered
   package for one made the answer depend on registration order (a
   no-namespace title read as xlink:title, dita's or S1000D's by which
   loaded first) and widen with every vocabulary or schema walk that
   exported a name. Namespaced names go through intern-name/ns, where the
   URI picks the package.

   A primary WITH a namespace URI is not asked either: its symbol is a
   name in that URI (find-namespace-uri, which name-namespace-uri and
   every reader of the form ask), so answering it moved the name out of
   no namespace into the primary's — <r> came back from S-XML-TO-XML-STRING,
   BUILD-DOM and the s-xml navigator as Q{urn:...}r (cl-xml-vocabularies
   plan-0183, decision 206; plan-0173 finding 3). A URI-less primary's
   symbol is a name in no namespace, as cl-dita's are, so for it the
   answer loses nothing."
  (if (and primary-package
           (let ((uri (find-namespace-uri primary-package)))
             (or (null uri) (zerop (length uri)))))
      (multiple-value-bind (sym status)
          (find-symbol name primary-package)
        (if (eq status :external) sym name))
      name))

;;; ---------------------------------------------------------------
;;; PRINT SUPPORT
;;; ---------------------------------------------------------------

(defun write-sexp (sexp &optional (stream *standard-output*)
                   &key (pretty t) primary-package)
  "Write an s-expression form to STREAM, readable under the
   corresponding namespace context.

   PRIMARY-PACKAGE controls which symbols print unqualified.
   Symbols from other registered packages print with their prefix."
  (let* ((pkg (when primary-package
                (resolve-primary-package primary-package)))
         (*readtable* (named-readtables:ensure-readtable :xml-preserve-case))
         (*print-case* :downcase)
         (*print-pretty* pretty)
         (*print-right-margin* 80)
         (*package* (if pkg
                        (ensure-reading-package pkg)
                        *package*)))
    (prin1 sexp stream))
  (values))

(defun sexp-to-string (sexp &key (pretty t) primary-package)
  "Serialise an s-expression form to a string."
  (with-output-to-string (s)
    (write-sexp sexp s :pretty pretty :primary-package primary-package)))

(defun read-sexp-from-string (string &key primary-package)
  "Read an s-expression form from STRING using the appropriate
   namespace context."
  (if primary-package
      (with-namespace-context primary-package
        (read-from-string string))
      (read-from-string string)))

(defun dom-to-string (node &key (pretty t) primary-package)
  "Convenience: FXML DOM → s-expression string in one step."
  (sexp-to-string (emit-sexp node :primary-package
                              (when primary-package
                                (resolve-primary-package primary-package)))
                  :pretty pretty
                  :primary-package primary-package))
