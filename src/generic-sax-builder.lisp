;;;; generic-sax-builder.lisp — SAX handler that builds FXML DOM.
;;;;
;;;; Namespace-aware: uses the registry to resolve namespace URIs
;;;; from SAX events. Uses qname for create-element-ns.
;;;;
;;;; SAX/DOM accessed via local nicknames (:sax → fxml.sax,
;;;; :dom → fxml.dom). Change nicknames in package.lisp to swap.

(in-package #:cl-xml-xmlns)

;;; ---------------------------------------------------------------
;;; SAX BUILDER
;;; ---------------------------------------------------------------

(defclass sax-builder (sax:default-handler)
  ((document :accessor builder-document :initform nil)
   (stack    :accessor builder-stack    :initform '())
   (current  :accessor builder-current  :initform nil))
  (:documentation "SAX handler that builds an FXML DOM tree from SAX events.
Namespace-aware via the cl-xml-xmlns registry."))

(defun make-sax-builder ()
  "Create a SAX builder for use with fxml:parse.
   Returns an FXML DOM document node."
  (make-instance 'sax-builder))

(defmethod sax:start-document ((handler sax-builder))
  (let ((doc (make-document)))
    (setf (builder-document handler) doc)
    (setf (builder-current handler) doc)))

(defmethod sax:end-document ((handler sax-builder))
  (builder-document handler))

(defmethod sax:start-element ((handler sax-builder)
                               namespace-uri local-name qname attributes)
  (let* ((doc (builder-document handler))
         (element (if (and namespace-uri (string/= namespace-uri ""))
                      (dom:create-element-ns doc namespace-uri qname)
                      (dom:create-element doc local-name))))
    ;; Set attributes
    (loop for attr in attributes
          for attr-ns = (sax:attribute-namespace-uri attr)
          for attr-local = (sax:attribute-local-name attr)
          for attr-qname = (sax:attribute-qname attr)
          for attr-value = (sax:attribute-value attr)
          do (if (and attr-ns (string/= attr-ns ""))
                 (dom:set-attribute-ns element attr-ns attr-qname attr-value)
                 (dom:set-attribute element attr-local attr-value)))
    ;; Push current onto stack, make this element current
    (push (builder-current handler) (builder-stack handler))
    (setf (builder-current handler) element)))

(defmethod sax:end-element ((handler sax-builder)
                             namespace-uri local-name qname)
  (declare (ignore namespace-uri local-name qname))
  (let ((element (builder-current handler))
        (parent (pop (builder-stack handler))))
    (dom:append-child parent element)
    (setf (builder-current handler) parent)))

(defmethod sax:characters ((handler sax-builder) data)
  (dom:append-child (builder-current handler)
                    (dom:create-text-node (builder-document handler) data)))

(defmethod sax:processing-instruction ((handler sax-builder) target data)
  (dom:append-child (builder-current handler)
                    (dom:create-processing-instruction
                     (builder-document handler) target data)))

(defmethod sax:comment ((handler sax-builder) data)
  (dom:append-child (builder-current handler)
                    (dom:create-comment (builder-document handler) data)))
