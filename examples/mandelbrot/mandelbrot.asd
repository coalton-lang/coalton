(asdf:defsystem "mandelbrot"
  :description "Render the Mandelbrot set in the terminal with Unicode Braille"
  :license "MIT"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton")
  :pathname "src/"
  :components ((:ct-file "main")))
