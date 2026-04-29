;;;; lithe.asd

(asdf:defsystem #:lithe
  :description "Telnet server architecture in Common Lisp."
  :author "Andrew Sengul"
  :license  "BSD-3"
  :version "0.0.1"
  :serial t
  :depends-on ("usocket")
  :components ((:file "package")
               (:file "lithe")))
