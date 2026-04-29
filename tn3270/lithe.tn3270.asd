;;;; lithe.tn3270.asd

(asdf:defsystem #:lithe.tn3270
  :description "Describe lithe here"
  :author "Andrew Sengul"
  :license  ""
  :version "0.0.1"
  :serial t
  :depends-on ("lithe" "lithe.tn3270/lexicon" "specops/format.ebcdic")
  :components ((:file "package")
               (:file "server")))

(asdf:defsystem #:lithe.tn3270/lexicon
  :description "Describe lithe here"
  :author "Andrew Sengul"
  :license  ""
  :version "0.0.1"
  :serial t
  :components ((:file "lexicon")))
