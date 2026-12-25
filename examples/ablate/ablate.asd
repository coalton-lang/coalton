(asdf:defsystem "ablate"
  :description "A paddle game with laser pulses and beam splitters"
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton/graphics")
  :pathname "src/"
  :components ((:ct-file "main"))
  :in-order-to ((asdf:test-op (asdf:test-op "ablate/tests"))))

(asdf:defsystem "ablate/tests"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("ablate")
  :components ((:ct-file "tests"))
  :perform (asdf:test-op (o s)
             (uiop:symbol-call '#:ablate '#:check-pulses)))
