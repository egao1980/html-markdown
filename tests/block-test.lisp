(in-package #:html-markdown/tests)

(deftest render-paragraphs
  (ok (equal (lf "<p>a <em>b</em></p>~%") (h "a *b*")))
  (ok (equal (lf "<p>a</p>~%<p>b</p>~%") (h (nl "a" "" "b"))) "one newline after each block")
  (ok (equal "" (h "")) "nothing in, nothing out"))

(deftest render-headings
  (ok (equal (lf "<h1>A</h1>~%") (h "# A")))
  (ok (equal (lf "<h3>A</h3>~%") (h "## A" :heading-offset 1)) "offset added")
  (ok (equal (lf "<h6>x</h6>~%") (h "##### x" :heading-offset 3)) "capped at 6")
  (ok (equal (lf "<h1 id=\"hello-world\">Hello, <em>World</em>!</h1>~%"
                 "<h2 id=\"hello-world-1\">Hello, World!</h2>~%"
                 "<h2 id=\"hello-world-2\">Hello world</h2>~%")
             (h (nl "# Hello, *World*!" "## Hello, World!" "## Hello world") :heading-ids t))
      "ids from the plain text, repeats numbered")
  (ok (equal (lf "<h1 id=\"a\">a</h1>~%") (h "# a" :heading-ids t))
      "ids are per call: a second call starts over")
  (ok (equal (lf "<h1></h1>~%") (h "#")) "empty heading"))

(deftest render-thematic-break-and-code
  (ok (equal (lf "<hr>~%") (h "---")))
  (ok (equal (lf "<pre><code class=\"language-lisp\">(+ 1 2)~%&lt;a&gt; &amp; b~%</code></pre>~%")
             (h (nl "```lisp" "(+ 1 2)" "<a> & b" "```")))
      "language class; each line ends in a newline; text escaped")
  (ok (equal (lf "<pre><code>x~%</code></pre>~%") (h (nl "```" "x" "```"))) "no language")
  (ok (equal (lf "<pre><code></code></pre>~%") (h (nl "```" "```"))) "empty block"))

(deftest render-block-quotes
  (ok (equal (lf "<blockquote>~%<p>a</p>~%</blockquote>~%") (h "> a")))
  (ok (equal (lf "<blockquote>~%<blockquote>~%<p>a</p>~%</blockquote>~%</blockquote>~%")
             (h "> > a"))
      "nested"))

(deftest render-lists
  (ok (equal (lf "<ul>~%<li>a</li>~%<li>b</li>~%</ul>~%") (h (nl "- a" "- b"))) "tight")
  (ok (equal (lf "<ul>~%<li>~%<p>a</p>~%</li>~%<li>~%<p>b</p>~%</li>~%</ul>~%")
             (h (nl "- a" "" "- b")))
      "loose: paragraphs")
  (ok (equal (lf "<ul>~%<li>a~%<ul>~%<li>b</li>~%</ul>~%</li>~%</ul>~%")
             (h (nl "- a" "  - b")))
      "tight, nested: newlines around the inner list (CommonMark)")
  (ok (equal (lf "<ul>~%<li>~%<pre><code>x~%</code></pre>~%</li>~%</ul>~%")
             (h (nl "- ```" "  x" "  ```")))
      "tight item starting with a block")
  (ok (equal (lf "<ul>~%<li></li>~%</ul>~%") (h "-")) "empty item")
  (ok (equal (lf "<ol start=\"3\">~%<li>a</li>~%<li>b</li>~%</ol>~%") (h (nl "3. a" "4. b")))
      "start attribute")
  (ok (equal (lf "<ol>~%<li>a</li>~%</ol>~%") (h "1) a")) "start 1: no attribute"))

(deftest render-tables
  (ok (equal (lf "<table>~%<thead>~%<tr><th align=\"left\">a</th><th align=\"right\">b</th>"
                 "<th>c</th></tr>~%</thead>~%<tbody>~%<tr><td align=\"left\">1</td>"
                 "<td align=\"right\"><em>2</em></td><td>3</td></tr>~%</tbody>~%</table>~%")
             (h (nl "| a | b | c |" "|:-|-:|--|" "| 1 | *2* | 3 |")))
      "alignment as an attribute; cells parsed inline")
  (ok (equal (lf "<table>~%<thead>~%<tr><th align=\"center\">a</th></tr>~%</thead>~%</table>~%")
             (h (nl "| a |" "|:-:|")))
      "no rows: no tbody")
  (ok (equal (lf "<table>~%<tbody>~%<tr><td>1</td><td>2</td></tr>~%</tbody>~%</table>~%")
             (h '((:table (nil nil) nil ((("1") ("2")))))))
      "header NIL (org-markup): no thead"))
