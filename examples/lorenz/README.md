# Lorenz attractor

In Mine, open [`lorenz.asd`](lorenz.asd), choose **F5:Project > Beam Project**,
and run `(lorenz:main)` in the REPL. [Outside Mine](../../graphics/README.md#running-outside-mine),
run `(asdf:load-system "lorenz")` first.

| Control | Action |
| --- | --- |
| Drag with the left mouse button or use the arrow keys | Rotate the view |
| W / S | Zoom in / out |
| Space | Freeze or resume the motion. You can still rotate while frozen. |
| R | Restore the initial view and automatic camera movement |
| H | Hide or show the controls and axes |

In **Development** mode, edit `draw` in [`src/main.ct`](src/main.ct)
and press **Alt+c** to update the display without resetting the trajectory.

The twelve lights follow one trajectory at different delays. The two
crosshairs mark the nonzero equilibria. A fourth-order Runge-Kutta
integrator advances the Lorenz system in fixed steps of $0.01$:

$$
\dot{x}=10(y-x),\qquad
\dot{y}=x(28-z)-y,\qquad
\dot{z}=xy-\tfrac{8}{3}z.
$$
