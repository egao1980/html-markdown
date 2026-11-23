(in-package #:html-markdown)

;;; ------------------------------------------------------------------
;;; markdown-protocol AST → html-protocol nodes. The AST is markdown-
;;; protocol's (src/markdown.lisp there); org-markup emits the same one.
;;; Output follows the CommonMark reference renderer where it applies.
;;;
;;; BLOCKS (each top-level block is followed by a newline text node; so
;;; is each list item and table row):
;;;  (:paragraph x)            <p>x</p>
;;;  (:heading n x)            <hM>x</hM>, M = min(6, n + HEADING-OFFSET);
;;;                            with HEADING-IDS, id="SLUG" (HEADING-SLUG of
;;;                            the plain text; repeats get -1, -2, … in
;;;                            document order)
;;;  (:thematic-break)         <hr>
;;;  (:code-block lang lines)  <pre><code class="language-LANG">lines, each
;;;                            followed by a newline</code></pre>; no class
;;;                            when LANG is NIL
;;;  (:block-quote blocks)     <blockquote>blocks</blockquote>
;;;  (:bullet-list t items)    <ul><li>…</li></ul>
;;;  (:ordered-list s d t i)   <ol start="S"> (no start when S is 1)
;;;                            In a tight list an item's paragraphs are their
;;;                            bare inlines; a loose item's are <p>s.
;;;  (:table a header rows)    <table><thead><tr><th>…</th></tr></thead>
;;;                            <tbody><tr><td>…</td></tr></tbody></table>;
;;;                            align="left|right|center" on cells of an
;;;                            aligned column (an attribute, not style=,
;;;                            so strict CSP pages render it); no thead
;;;                            when HEADER is NIL, no tbody without rows.
;;; INLINES:
;;;  string        text (escaped by html-protocol's serializer)
;;;  (:emph x) <em>  (:strong x) <strong>  (:strike x) <del>  (:code s) <code>
;;;  (:link u x)   <a href="URL">x</a>
;;;  (:image u x)  <img src="URL" alt="PLAIN-TEXT of x">
;;;  (:soft-break) a newline text   (:hard-break) <br> and a newline text
;;;  URL is (funcall URL-FN u kind), KIND :link or :image (default
;;;  SAFE-URL). NIL drops the element: a link renders as its contents, an
;;;  image as its alt text.
;;; Anything else signals UNKNOWN-MARKDOWN-NODE with CONTINUE (render
;;; nothing) and USE-VALUE (nodes to render instead).

(defvar *heading-offset* 0)
(defvar *slugs* nil
  "NIL, or an EQUAL hash table of the heading ids used so far.")
(defvar *url-fn* 'safe-url)

;;; Helpers

(defun %text (string) (make-instance 'html:html-text :data string))
(defun %nl () (%text (string #\Newline)))
(defun %e (name attributes children)
  (html:make-html-element name :attributes attributes :children children))

(defun %unknown (node)
  "Signal UNKNOWN-MARKDOWN-NODE for NODE. → the nodes to render for it."
  (restart-case (error 'unknown-markdown-node :node node)
    (continue ()
      :report "Render nothing for this node."
      '())
    (use-value (nodes)
      :report "Render the given html-protocol node(s) instead."
      (if (listp nodes) nodes (list nodes)))))

(defun plain-text (inlines)
  "INLINES as plain text: markup dropped, code and alt text kept, breaks as
spaces. Unknown inlines contribute nothing."
  (with-output-to-string (out)
    (labels ((walk (xs)
               (dolist (x xs)
                 (cond ((stringp x) (write-string x out))
                       ((not (consp x)))
                       (t (case (first x)
                            ((:emph :strong :strike) (walk (second x)))
                            (:code (write-string (second x) out))
                            ((:link :image) (walk (third x)))
                            ((:soft-break :hard-break) (write-char #\Space out))))))))
      (walk inlines))))

(defun heading-slug (text)
  "TEXT as an id: lowercased; letters and digits kept; runs of whitespace,
-, _ and . become one -; other characters dropped; no leading or trailing
-. \"section\" when nothing is left."
  (check-type text string)
  (let ((out (make-string-output-stream))
        (dash nil)
        (any nil))
    (loop for ch across (string-downcase text)
          do (cond ((alphanumericp ch)
                    (when (and dash any) (write-char #\- out))
                    (setf dash nil any t)
                    (write-char ch out))
                   ((or (member ch '(#\Space #\Tab #\Newline #\- #\_ #\.))
                        (char= ch (code-char #xA0)))
                    (setf dash t))))
    (if any (get-output-stream-string out) "section")))

(defun %unique-slug (text)
  (let* ((base (heading-slug text))
         (slug base))
    (loop for n from 1
          while (gethash slug *slugs*)
          do (setf slug (format nil "~A-~D" base n)))
    (setf (gethash slug *slugs*) t)
    slug))

;;; URLs

(defun %strip-url (url)
  "URL as a browser reads it: ASCII tab, LF and CR removed, leading and
trailing C0 controls and spaces trimmed (WHATWG URL parsing)."
  (string-trim (loop for i from 0 to 32 collect (code-char i))
               (remove-if (lambda (ch) (member ch '(#\Tab #\Newline #\Return))) url)))

(defun %url-scheme (url)
  "URL's scheme, lowercased, or NIL when it has none."
  (let ((colon (position #\: url)))
    (when (and colon (plusp colon)
               (alpha-char-p (char url 0)) (< (char-code (char url 0)) 128)
               (every (lambda (ch)
                        (and (< (char-code ch) 128)
                             (or (alphanumericp ch) (find ch "+-."))))
                      (subseq url 0 colon)))
      (string-downcase (subseq url 0 colon)))))

(defun safe-url (url kind)
  "The default URL function: URL (stripped as a browser would) unless its
scheme is javascript:, vbscript: or file:, or data: other than data:image/
for an :image. → a string, or NIL to drop the link / image."
  (check-type url string)
  (let* ((clean (%strip-url url))
         (scheme (%url-scheme clean)))
    (cond ((null scheme) clean)
          ((member scheme '("javascript" "vbscript" "file") :test #'string=) nil)
          ((string= scheme "data")
           (and (eq kind :image)
                (let ((p "data:image/"))
                  (and (>= (length clean) (length p))
                       (string-equal p clean :end2 (length p))))
                clean))
          (t clean))))

;;; Inlines

(defun %inlines (inlines)
  (loop for x in inlines append (%inline x)))

(defun %inline (x)
  (cond
    ((stringp x) (list (%text x)))
    ((not (consp x)) (%unknown x))
    (t
     (case (first x)
       (:emph (list (%e "em" nil (%inlines (second x)))))
       (:strong (list (%e "strong" nil (%inlines (second x)))))
       (:strike (list (%e "del" nil (%inlines (second x)))))
       (:code (list (%e "code" nil (list (%text (second x))))))
       (:link
        (destructuring-bind (url inner) (rest x)
          (let ((u (funcall *url-fn* url :link)))
            (if u
                (list (%e "a" (list (cons "href" u)) (%inlines inner)))
                (%inlines inner)))))
       (:image
        (destructuring-bind (url alt) (rest x)
          (let ((u (funcall *url-fn* url :image))
                (text (plain-text alt)))
            (cond (u (list (%e "img" (list (cons "src" u) (cons "alt" text)) nil)))
                  ((plusp (length text)) (list (%text text)))
                  (t '())))))
       (:soft-break (list (%nl)))
       (:hard-break (list (%e "br" nil nil) (%nl)))
       (t (%unknown x))))))

;;; Blocks

(defun %blocks (blocks)
  "BLOCKS → nodes, each block that renders anything followed by a newline."
  (loop for b in blocks
        for nodes = (%block b)
        when nodes append (append nodes (list (%nl)))))

(defun %item (blocks tight)
  "A list item's children. Loose: a newline, then the blocks. Tight (as
CommonMark's renderer): a paragraph is its bare inlines; any other block
has a newline before it (unless one was just written) and after it."
  (if (not tight)
      (cons (%nl) (%blocks blocks))
      (let ((out '())
            (after-newline nil))
        (dolist (b blocks (nreverse out))
          (if (and (consp b) (eq (first b) :paragraph))
              (let ((nodes (%inlines (second b))))
                (when (and out (not after-newline)) (push (%nl) out))
                (dolist (n nodes) (push n out))
                (when nodes (setf after-newline nil)))
              (let ((nodes (%block b)))
                (when nodes
                  (unless after-newline (push (%nl) out))
                  (dolist (n nodes) (push n out))
                  (push (%nl) out)
                  (setf after-newline t))))))))

(defun %items (items tight)
  (cons (%nl)
        (loop for item in items
              append (list (%e "li" nil (%item item tight)) (%nl)))))

(defun %row (tag cells alignments)
  (%e "tr" nil
      (loop for cell in cells
            for i from 0
            for a = (nth i alignments)
            collect (%e tag
                        (when a (list (cons "align" (string-downcase (symbol-name a)))))
                        (%inlines cell)))))

(defun %table (alignments header rows)
  (%e "table" nil
      (append
       (list (%nl))
       (when header
         (list (%e "thead" nil (list (%nl) (%row "th" header alignments) (%nl)))
               (%nl)))
       (when rows
         (list (%e "tbody" nil
                   (cons (%nl)
                         (loop for r in rows
                               append (list (%row "td" r alignments) (%nl)))))
               (%nl))))))

(defun %block (b)
  "One block → a list of nodes."
  (if (not (consp b))
      (%unknown b)
      (case (first b)
        (:paragraph (list (%e "p" nil (%inlines (second b)))))
        (:heading
         (destructuring-bind (level inlines) (rest b)
           (list (%e (format nil "h~D" (min 6 (+ level *heading-offset*)))
                     (when *slugs*
                       (list (cons "id" (%unique-slug (plain-text inlines)))))
                     (%inlines inlines)))))
        (:thematic-break (list (%e "hr" nil nil)))
        (:code-block
         (destructuring-bind (language lines) (rest b)
           (list (%e "pre" nil
                     (list (%e "code"
                               (when language
                                 (list (cons "class" (format nil "language-~A" language))))
                               (list (%text (format nil "~{~A~%~}" lines)))))))))
        (:block-quote
         (list (%e "blockquote" nil (cons (%nl) (%blocks (second b))))))
        (:bullet-list
         (destructuring-bind (tight items) (rest b)
           (list (%e "ul" nil (%items items tight)))))
        (:ordered-list
         (destructuring-bind (start delimiter tight items) (rest b)
           (declare (ignore delimiter))
           (list (%e "ol"
                     (unless (eql start 1) (list (cons "start" (princ-to-string start))))
                     (%items items tight)))))
        (:table
         (destructuring-bind (alignments header rows) (rest b)
           (list (%table alignments header rows))))
        (t (%unknown b)))))

;;; API

(defun render-markdown (markdown &key (heading-offset 0) heading-ids (url #'safe-url))
  "MARKDOWN (a string, parsed with markdown-protocol, or a list of blocks
from it or from org-markup) → a list of html-protocol nodes.
HEADING-OFFSET (0–5) is added to every heading level, capped at 6.
HEADING-IDS gives each heading an id (HEADING-SLUG, made unique).
URL is called with each link / image url and :link or :image and returns
the url to use, or NIL to drop the element (default SAFE-URL)."
  (check-type markdown (or string list))
  (check-type heading-offset (integer 0 5))
  (let ((*heading-offset* heading-offset)
        (*slugs* (and heading-ids (make-hash-table :test 'equal)))
        (*url-fn* url))
    (%blocks (if (stringp markdown) (md:parse-markdown markdown) markdown))))

(defun render-inlines (inlines &key (url #'safe-url))
  "INLINES (markdown-protocol inlines) → a list of html-protocol nodes."
  (check-type inlines list)
  (let ((*url-fn* url))
    (%inlines inlines)))

(defun markdown-html (markdown &rest keys &key heading-offset heading-ids url)
  "RENDER-MARKDOWN's nodes serialized → a string."
  (declare (ignore heading-offset heading-ids url))
  (html:serialize
   (html:make-html-document :children (apply #'render-markdown markdown keys))))
