# html-markdown

Renders the [markdown-protocol](https://github.com/egao1980/markdown-protocol) block / inline AST as [html-protocol](https://github.com/egao1980/html-protocol) nodes: the HTML counterpart of [tui-markdown](https://github.com/egao1980/tui-markdown). [org-markup](https://github.com/egao1980/org-markup) emits the same AST, so Org documents render through it too. Output follows the CommonMark reference renderer where it applies.

```lisp
(asdf:load-system "html-markdown")

(html-markdown:markdown-html "# Hi
Some *emphasis*, a [link](https://example.com) and ![a logo](logo.png).")
;; → "<h1>Hi</h1>
;;    <p>Some <em>emphasis</em>, a <a href=\"https://example.com\">link</a> and <img src=\"logo.png\" alt=\"a logo\">.</p>
;;    "
```

## API

| Function | Result |
|----------|--------|
| `(render-markdown markdown &key heading-offset heading-ids url)` | list of html-protocol nodes; MARKDOWN is a string (parsed with markdown-protocol) or a list of blocks |
| `(markdown-html markdown &rest keys)` | the same, serialized to a string |
| `(render-inlines inlines &key url)` | nodes for a list of inlines |
| `(plain-text inlines)` | the inlines' text, markup dropped |
| `(heading-slug text)` | the id a heading gets |
| `(safe-url url kind)` | the default URL function |

- `:heading-offset` (0–5) is added to every heading level, capped at 6.
- `:heading-ids t` gives headings `id="slug"`, made unique per call.
- `:url` is called with each link / image url and `:link` or `:image`. It returns the url to use, or NIL to drop the element (a link becomes its text, an image its alt text). The default, `safe-url`, drops `javascript:`, `vbscript:` and `file:` URLs, and `data:` URLs except `data:image/` images. It reads URLs as a browser does (tabs and newlines removed, controls trimmed).

The mapping (tables use `align=` rather than `style=`, so strict-CSP pages render them) is in the header of [`src/render.lisp`](src/render.lisp). A node the renderer does not know signals `unknown-markdown-node`, with restarts `continue` (render nothing) and `use-value` (nodes to render instead).

## Tests

```sh
cl-repo test --system html-markdown
```

## License

MIT. See [LICENSE](LICENSE).
