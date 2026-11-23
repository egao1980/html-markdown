(in-package #:html-markdown/tests)

(deftest render-inline-markup
  (ok (equal (lf "<p><strong>a</strong> <del>b</del> <code>c&lt;d</code></p>~%")
             (h "**a** ~~b~~ `c<d`")))
  (ok (equal (lf "<p><em><strong>a</strong></em></p>~%") (h "***a***")))
  (ok (equal (lf "<p>&lt;script&gt;alert(1)&lt;/script&gt; &amp; co</p>~%")
             (h "<script>alert(1)</script> & co"))
      "raw HTML is text, escaped"))

(deftest render-links-and-images
  (ok (equal (lf "<p><a href=\"https://x.y/?a=1&amp;b=2\">t</a></p>~%")
             (h "[t](https://x.y/?a=1&b=2)"))
      "href escaped")
  (ok (equal (lf "<p><a href=\"a&quot;b\">t</a></p>~%") (h "[t](a\"b)")) "quote in href")
  (ok (equal (lf "<p><a href=\"https://x.y\">https://x.y</a></p>~%") (h "<https://x.y>")) "autolink")
  (ok (equal (lf "<p><img src=\"i.png\" alt=\"a b\"></p>~%") (h "![a *b*](i.png)"))
      "alt is plain text")
  (ok (equal (lf "<p><a href=\"u\"><img src=\"b.svg\" alt=\"build\"></a></p>~%")
             (h "[![build](b.svg)](u)"))
      "an image in a link")
  (ok (equal (lf "<p><img src=\"i.png\" alt=\"\"></p>~%") (h "![](i.png)")) "empty alt"))

(deftest render-breaks
  (ok (equal (lf "<p>a~%b</p>~%") (h (nl "a" "b"))) "soft break: a newline")
  (ok (equal (lf "<p>a<br>~%b</p>~%") (h (nl "a  " "b"))) "hard break: br and a newline"))

(deftest render-inlines-api
  (ok (equal "<em>x</em> y"
             (html:serialize
              (html:make-html-document
               :children (hm:render-inlines '((:emph ("x")) " y"))))))
  (ok (signals (hm:render-inlines "x") 'type-error)))

(deftest plain-text-and-slugs
  (ok (equal "a bc de"
             (hm:plain-text '("a " (:emph ("b")) (:code "c") (:soft-break)
                              (:link "u" ("d")) (:image "i" ("e"))))))
  (ok (equal "x" (hm:plain-text '("x" (:frob "y")))) "unknown inlines contribute nothing")
  (ok (equal "hello-world" (hm:heading-slug "Hello, World!")))
  (ok (equal "a-b-c" (hm:heading-slug "  --a__b..c  ")) "separators collapse, ends trimmed")
  (ok (equal "c-lisp" (hm:heading-slug "C++ & Lisp")) "punctuation dropped")
  (ok (equal "привет-мир" (hm:heading-slug "Привет мир")) "non-ASCII letters kept")
  (ok (equal "section" (hm:heading-slug "!!!")) "nothing left")
  (ok (signals (hm:heading-slug 1) 'type-error)))
