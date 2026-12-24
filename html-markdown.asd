(defsystem "html-markdown"
  :version "0.1.0"
  :description "Render the markdown-protocol block / inline AST (markdown, or org via org-markup) as html-protocol nodes"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "markdown-protocol" "0.2.0")
               (:version "html-protocol" "0.1.1"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "render"))
  :in-order-to ((test-op (test-op "html-markdown/tests"))))

(defsystem "html-markdown/tests"
  :depends-on ("html-markdown" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "block-test")
               (:file "inline-test")
               (:file "option-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
