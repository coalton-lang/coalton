# Mandelbrot viewer

In Mine, open [`fractal.asd`](fractal.asd), choose **F5:Project > Beam Project**,
and run `(fractal:main)` in the REPL. [Outside Mine](../../graphics/README.md#running-outside-mine),
run `(asdf:load-system "fractal")` first. With SBCL, you can also use `make run`.

Drag a rectangle with the left mouse button to zoom in. The picture
starts with large blocks and sharpens down to individual pixels. You can
zoom again before it finishes. Press **R** to reset or **Space** to redraw
the current view.

The viewer keeps the bounds as exact fractions. It samples with `F64`
for ordinary views and switches to `Big-Float` for deep zooms.

## Try a live edit

In **Development** mode, open [`src/main.ct`](src/main.ct). Change
`gfx:Black` to `gfx:Yellow` in `color` and press **Alt+c** inside the definition.
The viewer repaints the interior in yellow without losing your zoom.
If you edit the calculation instead, beam it and press **Space** in the
graphics window.
