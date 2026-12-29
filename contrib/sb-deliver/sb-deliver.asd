(error "Can't build contribs with ASDF")

(defsystem "sb-deliver"
  :description "Turns a program into an executable without the parts of SBCL it can't reach"
  :serial t
  :components ((:file "package")
               (:file "mark")
               (:file "parts")
               (:file "prune")
               (:file "deliver")))
