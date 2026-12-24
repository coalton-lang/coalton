(asdf:defsystem "fractal"
  :description "An interactive Mandelbrot viewer with arbitrary-precision zoom"
  :author "Robert Smith <robert@stylewarning.com>"
  :license "MIT"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton/graphics" "coalton/xmath")
  :pathname "src/"
  :components ((:ct-file "main")))
