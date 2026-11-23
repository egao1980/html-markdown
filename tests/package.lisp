(defpackage #:html-markdown/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:hm #:html-markdown)
                    (#:html #:html-protocol)))
(in-package #:html-markdown/tests)

(defun nl (&rest lines)
  "LINES joined with #\\Newline, each followed by one."
  (format nil "~{~A~%~}" lines))

(defun h (markdown &rest keys)
  "MARKDOWN (a string or blocks) rendered and serialized."
  (apply #'hm:markdown-html markdown keys))

(defun lf (&rest parts)
  "PARTS concatenated, ~% in each read as a newline: expected HTML."
  (format nil "~{~A~}" (mapcar (lambda (p) (format nil p)) parts)))
