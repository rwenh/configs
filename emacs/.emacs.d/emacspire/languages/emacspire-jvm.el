;;; emacspire-jvm.el --- Java, Kotlin, Scala and Groovy -*- lexical-binding: t; -*-

;;; Commentary:

;; The JVM languages.  Java is built into Emacs (and java-ts-mode on
;; tree-sitter); Kotlin, Scala and Groovy come from their own packages, which
;; install when a file of that language opens.  jdtls, kotlin-language-server
;; and metals serve the code.  Maven and Gradle run the tests.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "java"
  :files '("\\.java\\'")
  :markers '("pom.xml" "build.gradle")
  :modes '(java-mode java-ts-mode)
  :grammar 'java
  :servers '(("jdtls"))
  :run "java %f"
  :test '(:file "mvn -q test" :project "mvn test" :point "mvn test -Dtest=%s"))

(emacspire-lang-define "kotlin"
  :files '("\\.kts?\\'")
  :markers '("build.gradle.kts")
  :modes '(kotlin-mode)
  :packages '(kotlin-mode)
  :servers '(("kotlin-language-server"))
  :run "kotlinc %f -include-runtime -d %b.jar && java -jar %b.jar"
  :test '(:project "gradle test"))

(emacspire-lang-define "scala"
  :files '("\\.scala\\'" "\\.sbt\\'")
  :markers '("build.sbt")
  :modes '(scala-mode)
  :packages '(scala-mode)
  :servers '(("metals"))
  :run "scala %f"
  :test '(:project "sbt test"))

(emacspire-lang-define "groovy"
  :files '("\\.groovy\\'" "\\.gradle\\'")
  :modes '(groovy-mode)
  :packages '(groovy-mode)
  :run "groovy %f")

(provide 'emacspire-jvm)
;;; emacspire-jvm.el ends here
