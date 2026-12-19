# Mandelbrot set in the terminal

The Mandelbrot set appears alongside a 50x zoom near -1.768 on the real
axis. Each Braille character represents two columns of four samples. A dot
lights up if its sample hasn't escaped after 64 iterations.

Use a terminal at least 80 columns wide with a font that supports Unicode
Braille. With ASDF set up to search this checkout recursively, run the
following in a Common Lisp REPL:

```lisp
(asdf:load-system "mandelbrot")
(mandelbrot:main)
```

In `mine`, open `mandelbrot.asd`, choose **F5:Project > Beam Project**, and
run `(mandelbrot:main)` in the REPL.
