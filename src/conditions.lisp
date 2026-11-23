(in-package #:html-markdown)

(define-condition html-markdown-error (error) ()
  (:documentation "Base of the errors html-markdown signals."))

(define-condition unknown-markdown-node (html-markdown-error)
  ((node :initarg :node :reader unknown-markdown-node-node))
  (:report (lambda (c s)
             (format s "Not a markdown-protocol block or inline: ~S"
                     (unknown-markdown-node-node c))))
  (:documentation "A block or inline the renderer does not know. Restarts:
CONTINUE (render nothing for it) and USE-VALUE (a node or list of
html-protocol nodes to use instead)."))
