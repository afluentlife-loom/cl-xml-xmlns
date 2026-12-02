;;;; reader-macro.lisp — #X reader dispatch macro for namespace-aware
;;;; XML element reading.
;;;;
;;;; #X(tag ((xmlns . "uri") ...) children...)
;;;;
;;;; The reader:
;;;; 1. Reads the tag name as a raw string (no interning)
;;;; 2. Peeks for an attribute alist
;;;; 3. If present, reads attribute pairs with string keys
;;;; 4. If the first pair is (xmlns . "uri"), resolves the namespace
;;;;    via the registry and binds *package* for the rest
;;;; 5. Processes xmlns:prefix declarations as local-nickname bindings
;;;; 6. Re-interns tag name and attribute keys into the resolved package
;;;; 7. Reads children under the new package binding
;;;;
;;;; Convention: xmlns declarations must be the first entries in the
;;;; attribute list. This is enforced — xmlns appearing after content
;;;; attributes signals an error.
;;;;
;;;; Usage:
;;;;   #X(svg ((xmlns . "http://www.w3.org/2000/svg")
;;;;           (viewBox . "0 0 100 100"))
;;;;       (circle ((cx . "50") (r . "40"))))

(in-package #:cl-xml-xmlns)

;;; ---------------------------------------------------------------
;;; RAW TOKEN READING
;;; ---------------------------------------------------------------

(defun read-raw-token (stream)
  "Read a token from STREAM as a string without interning.
   Handles the common cases: alphanumeric names, hyphenated names,
   camelCase. Stops at whitespace, parens, or dots."
  (let ((chars '()))
    ;; Skip leading whitespace
    (loop for ch = (peek-char t stream)
          while (member ch '(#\Space #\Tab #\Newline #\Return))
          do (read-char stream))
    ;; Read token characters
    (loop for ch = (peek-char nil stream nil nil)
          while (and ch
                     (not (member ch '(#\Space #\Tab #\Newline #\Return
                                       #\( #\) #\"))))
          do (push (read-char stream) chars))
    (coerce (nreverse chars) 'string)))

;;; ---------------------------------------------------------------
;;; ATTRIBUTE LIST READING
;;; ---------------------------------------------------------------

(defun peek-alist-p (stream)
  "Peek ahead to determine if the next form is an attribute alist.
   An alist starts with ((. Returns T and rewinds, or NIL."
  (let ((ch1 (peek-char t stream nil nil)))
    (when (eql ch1 #\()
      (read-char stream)
      (let ((ch2 (peek-char t stream nil nil)))
        (unread-char #\( stream)
        (eql ch2 #\()))))

(defun read-string-value (stream)
  "Read a double-quoted string value from STREAM."
  (read stream))

(defun read-raw-alist (stream)
  "Read an attribute alist with string keys and string values.
   Returns ((key-string . value-string) ...)."
  ;; Read opening (
  (let ((ch (peek-char t stream)))
    (assert (eql ch #\() () "Expected ( to start alist, got ~C" ch)
    (read-char stream))
  (let ((pairs '()))
    (loop
      (let ((ch (peek-char t stream)))
        (when (eql ch #\))
          (read-char stream)
          (return (nreverse pairs)))
        ;; Each pair is (key . value)
        (assert (eql ch #\() () "Expected ( to start pair, got ~C" ch)
        (read-char stream)
        (let* ((key (read-raw-token stream))
               (_dot (progn (peek-char t stream)
                            (let ((c (read-char stream)))
                              (assert (eql c #\.) ()
                                      "Expected dot in pair, got ~C" c))))
               (value (read-string-value stream))
               (_close (progn (peek-char t stream)
                              (let ((c (read-char stream)))
                                (assert (eql c #\)) ()
                                        "Expected ) to close pair, got ~C" c)))))
          (declare (ignore _dot _close))
          (push (cons key value) pairs))))))

;;; ---------------------------------------------------------------
;;; NAMESPACE RESOLUTION FROM ATTRIBUTES
;;; ---------------------------------------------------------------

(defun extract-namespace-declarations (raw-alist)
  "Separate namespace declarations from content attributes.
   Returns (VALUES default-uri prefix-bindings content-attrs).

   default-uri: string or NIL
   prefix-bindings: alist of (prefix-string . uri-string)
   content-attrs: remaining alist of (key-string . value-string)

   Namespace declarations must come first. An xmlns after a
   content attribute signals an error."
  (let ((default-uri nil)
        (prefix-bindings '())
        (content-attrs '())
        (past-declarations nil))
    (dolist (pair raw-alist)
      (let ((key (car pair))
            (value (cdr pair)))
        (cond
          ;; Default namespace: xmlns
          ((string= key "xmlns")
           (when past-declarations
             (error "xmlns declaration must precede content attributes"))
           (setf default-uri value))
          ;; Prefix binding: xmlns:PREFIX
          ((and (> (length key) 6)
                (string= key "xmlns:" :end1 6))
           (when past-declarations
             (error "xmlns:~A declaration must precede content attributes"
                    (subseq key 6)))
           (push (cons (subseq key 6) value) prefix-bindings))
          ;; Content attribute
          (t
           (setf past-declarations t)
           (push (cons key value) content-attrs)))))
    (values default-uri
            (nreverse prefix-bindings)
            (nreverse content-attrs))))

;;; ---------------------------------------------------------------
;;; QNAME RESOLUTION
;;; ---------------------------------------------------------------

(defun resolve-qname (raw-name element-package prefix-bindings)
  "Resolve a raw name string to a CL symbol, handling `prefix:local`
   forms. Resolution order for the prefix:
     1. Local PREFIX-BINDINGS — fresh xmlns:prefix decls on this
        very element's attribute list. Local decls shadow globals.
     2. Global prefix→package registry (`find-prefix-package`) —
        catches prefixes like `xs` / `xsd` that were registered at
        vocabulary-definition time and can appear anywhere.

   If the name has no colon, it interns into ELEMENT-PACKAGE as
   before. Signals a reader error when a prefixed name cannot be
   resolved — a bare `intern` producing a symbol with a colon in
   its name is almost always a silent bug, so fail loudly."
  (let ((colon (position #\: raw-name)))
    (cond
      ((null colon)
       (intern raw-name element-package))
      ((or (zerop colon) (= colon (1- (length raw-name))))
       (error "Malformed QName ~S (empty prefix or local part)" raw-name))
      (t
       (let* ((prefix (subseq raw-name 0 colon))
              (local  (subseq raw-name (1+ colon)))
              (local-uri (cdr (assoc prefix prefix-bindings :test #'string=)))
              (pkg (if local-uri
                       (find-namespace-package local-uri)
                       (find-prefix-package prefix))))
         (unless pkg
           (error "Unresolved XML prefix ~S in ~S — no local xmlns:~A ~
                   declaration and no registered namespace for that prefix"
                  prefix raw-name prefix))
         (intern local pkg))))))

;;; ---------------------------------------------------------------
;;; THE #X READER MACRO
;;; ---------------------------------------------------------------

(defun read-xml-element (stream subchar arg)
  "Reader dispatch function for #X.
   Reads a namespace-aware XML element."
  (declare (ignore subchar arg))
  ;; Read opening (
  (let ((ch (peek-char t stream)))
    (assert (eql ch #\() () "#X must be followed by (, got ~C" ch)
    (read-char stream))
  ;; Read tag name as raw string
  (let ((raw-tag (read-raw-token stream)))
    ;; Check for attribute alist
    (if (peek-alist-p stream)
        ;; Has attributes — read them raw, extract namespace decls
        (let ((raw-alist (read-raw-alist stream)))
          (multiple-value-bind (default-uri prefix-bindings content-attrs)
              (extract-namespace-declarations raw-alist)
            ;; Resolve the namespace context
            (let* ((ns-package (when default-uri
                                 (find-namespace-package default-uri)))
                   ;; Use resolved namespace or inherit current *package*
                   (element-package (or ns-package *package*)))
              ;; Apply prefix bindings as local-nicknames (for child
              ;; forms that get read via standard CL read)
              (let ((added-prefixes '()))
                (dolist (binding prefix-bindings)
                  (let* ((prefix (car binding))
                         (uri (cdr binding))
                         (pkg (find-namespace-package uri)))
                    (when pkg
                      (trivial-package-local-nicknames:add-package-local-nickname
                       prefix pkg element-package)
                      (push prefix added-prefixes))))
                (unwind-protect
                     (let ((*package* (ensure-reading-package element-package)))
                       ;; Resolve tag — splits prefix:local if present,
                       ;; consulting local prefix-bindings then globals.
                       (let* ((tag-sym (resolve-qname raw-tag
                                                      element-package
                                                      prefix-bindings))
                              ;; Same resolution for attribute keys.
                              (attrs (mapcar
                                      (lambda (pair)
                                        (cons (resolve-qname
                                                (car pair)
                                                element-package
                                                prefix-bindings)
                                              (cdr pair)))
                                      content-attrs))
                              ;; Reconstruct xmlns declarations with proper symbols
                              (xmlns-attrs
                                (append
                                 (when default-uri
                                   (list (cons (find-symbol "xmlns"
                                                (find-package "com.afluentlife.xmlns"))
                                              default-uri)))
                                 (mapcar
                                  (lambda (binding)
                                    (let ((prefix-sym
                                            (intern (car binding)
                                                    (find-package "com.afluentlife.xmlns"))))
                                      (cons prefix-sym (cdr binding))))
                                  prefix-bindings)))
                              ;; Full attribute list: xmlns decls first, then content
                              (full-attrs (append xmlns-attrs attrs))
                              ;; Read children
                              (children (read-children stream)))
                         (if full-attrs
                             (list* tag-sym full-attrs children)
                             (cons tag-sym children))))
                  ;; Clean up prefix bindings
                  (dolist (prefix added-prefixes)
                    (trivial-package-local-nicknames:remove-package-local-nickname
                     prefix element-package)))))))
        ;; No attributes — just tag and children. Still resolve prefix
        ;; against global registry so `#X(xsd:schema ...)` reads even
        ;; without a fresh xmlns:xsd declaration on this element.
        (let* ((tag-sym (resolve-qname raw-tag *package* nil))
               (children (read-children stream)))
          (cons tag-sym children)))))

(defun read-children (stream)
  "Read child forms until closing paren. Children are either
   strings (text nodes) or forms (element nodes)."
  (let ((children '()))
    (loop
      (let ((ch (peek-char t stream nil nil)))
        (when (or (null ch) (eql ch #\)))
          (when ch (read-char stream))
          (return (nreverse children)))
        ;; Read a child — standard READ handles strings, #X elements, etc.
        (push (read stream t nil t) children)))))

;;; ---------------------------------------------------------------
;;; READTABLE INSTALLATION
;;; ---------------------------------------------------------------

(defun install-xml-reader-macro (&optional (readtable *readtable*))
  "Install the #X dispatch macro on READTABLE."
  (set-dispatch-macro-character #\# #\X #'read-xml-element readtable)
  readtable)

;; Install on the :xml-preserve-case readtable
(install-xml-reader-macro
 (named-readtables:ensure-readtable :xml-preserve-case))
