(asdf:defsystem "lorenz"
  :description "An interactive three-dimensional Lorenz attractor"
  :license "MIT"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton/graphics")
  :pathname "src/"
  :components ((:ct-file "main")))
