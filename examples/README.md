# Coalton examples

This folder contains example Coalton projects to show off the features as well as provide a set of good real-world tests.

[Normal forms and lattices](normal-forms-and-lattices.lisp) is a standalone
example showing how to check Hermite, Smith, and LLL transformations and how
to distinguish an exact PSLQ relation from a numerical candidate.

## Projects

- `small-coalton-programs`: A collection of small, example programs in Coalton for educational or illustrative purposes.
- `quil-coalton`: A monadic parser for Quil written in Coalton.
- `thih`: An implementation of *Typing Haskell in Haskell* in Coalton.
- [`ablate`](ablate/): A paddle game with laser pulses and beam-splitting bricks.
- [`fractal`](fractal/): An interactive Mandelbrot viewer that uses `Big-Float` for deep zooms.
- [`lorenz`](lorenz/): A Lorenz attractor with luminous trails and a rotatable 3D view.
- [`mandelbrot`](mandelbrot/): The Mandelbrot set and a 50x zoom rendered side by side in the terminal using Unicode Braille.
- [`raytrace`](raytrace/): A deterministic path tracer and allocation benchmark using ordinary Coalton records.
- [`parallel-numerics`](parallel-numerics/): Electromagnetic, gravitational, Ising-model, and graded-index optics simulations, and the path tracer of `raytrace`, parallelized with `coalton/threads` (SBCL only).
