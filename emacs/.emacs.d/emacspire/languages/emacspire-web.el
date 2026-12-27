;;; emacspire-web.el --- JavaScript, TypeScript, HTML and CSS -*- lexical-binding: t; -*-

;;; Commentary:

;; The web languages are built into Emacs, with tree-sitter modes where their
;; grammars are installed.  The TypeScript language server serves JavaScript and
;; TypeScript, and the HTML and CSS language servers serve their own files.  Jest
;; runs the tests from the project's own node_modules, never a downloaded copy.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "javascript"
  :files '("\\.jsx?\\'" "\\.mjs\\'")
  :markers '("package.json")
  :modes '(js-mode js-ts-mode)
  :grammar 'javascript
  :servers '(("typescript-language-server" "--stdio"))
  :run "node %f"
  :repl '("node")
  :test '(:file "./node_modules/.bin/jest %f" :project "npm test"
                    :point "./node_modules/.bin/jest -t %s %f"))

(emacspire-lang-define "typescript"
  :files '("\\.tsx?\\'")
  :markers '("tsconfig.json")
  ;; typescript-mode is the classic fallback: without it, a missing grammar
  ;; leaves a buffer in a tree-sitter mode that cannot start.
  :modes '(typescript-mode typescript-ts-mode)
  :grammar 'typescript
  :packages '(typescript-mode)
  :servers '(("typescript-language-server" "--stdio"))
  :run "tsx %f"
  :repl '("node")
  :test '(:file "./node_modules/.bin/jest %f" :project "npm test"
                    :point "./node_modules/.bin/jest -t %s %f"))

(emacspire-lang-define "html"
  :files '("\\.html?\\'")
  :modes '(html-mode)
  :servers '(("vscode-html-language-server" "--stdio")))

(emacspire-lang-define "css"
  :files '("\\.css\\'")
  :modes '(css-mode css-ts-mode)
  :grammar 'css
  :servers '(("vscode-css-language-server" "--stdio")))

(provide 'emacspire-web)
;;; emacspire-web.el ends here
