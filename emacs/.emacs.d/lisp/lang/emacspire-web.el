;;; emacspire-web.el --- JavaScript, TypeScript, HTML and CSS -*- lexical-binding: t; -*-

;;; Commentary:

;; The web languages are built into Emacs, with tree-sitter modes where their
;; grammars are installed.  The TypeScript language server serves JavaScript and
;; TypeScript, and the HTML and CSS language servers serve their own files.  Jest
;; runs the tests, through npm or npx.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "javascript"
  :modes '(js-mode js-ts-mode)
  :grammar 'javascript
  :servers '(("typescript-language-server" "--stdio"))
  :run "node %f"
  :repl '("node")
  :test '(:file "npx jest %f" :project "npm test" :point "npx jest -t %s %f"))

(emacspire-lang-define "typescript"
  :modes '(typescript-ts-mode)
  :grammar 'typescript
  :servers '(("typescript-language-server" "--stdio"))
  :run "npx tsx %f"
  :repl '("node")
  :test '(:file "npx jest %f" :project "npm test" :point "npx jest -t %s %f"))

(emacspire-lang-define "html"
  :modes '(html-mode)
  :servers '(("vscode-html-language-server" "--stdio")))

(emacspire-lang-define "css"
  :modes '(css-mode css-ts-mode)
  :grammar 'css
  :servers '(("vscode-css-language-server" "--stdio")))

(provide 'emacspire-web)
;;; emacspire-web.el ends here
