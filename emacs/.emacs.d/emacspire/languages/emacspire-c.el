;;; emacspire-c.el --- C and C++: run, tests and the clangd server -*- lexical-binding: t; -*-

;;; Commentary:

;; C and C++ are built into Emacs (c-mode, c++-mode, and their tree-sitter
;; twins).  clangd serves the code, and ctest runs the tests of a CMake project.
;; A single file is compiled with the system compiler and run.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "c"
  :files '("\\.c\\'" "\\.h\\'")
  :markers '("Makefile" "CMakeLists.txt")
  :modes '(c-mode c-ts-mode)
  :grammar 'c
  :servers '(("clangd"))
  :run "cc -Wall %f -o %b && ./%b"
  :test '(:project "ctest --output-on-failure"))

(emacspire-lang-define "cpp"
  :files '("\\.cc\\'" "\\.cpp\\'" "\\.cxx\\'" "\\.hpp\\'" "\\.hh\\'")
  :modes '(c++-mode c++-ts-mode)
  :grammar 'cpp
  :servers '(("clangd"))
  :run "c++ -std=c++17 -Wall %f -o %b && ./%b"
  :test '(:project "ctest --output-on-failure"))

(provide 'emacspire-c)
;;; emacspire-c.el ends here
