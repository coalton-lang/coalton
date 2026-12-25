# `coalton/graphics`

Coalton and Common Lisp draw on the same 2D canvas. For complete programs,
see [Ablate](../examples/ablate/), the
[Lorenz attractor](../examples/lorenz/), and the [Mandelbrot viewer](../examples/fractal/).

## Running in Mine

[Mine](../mine/README.md#graphics) includes `coalton/graphics`. Open the REPL
with **Ctrl+r** and enter these forms one at a time in either language:

```lisp
(coalton/graphics:screen! 640 480 :title "Plot")
(coalton/graphics:circle! 320 240 80 coalton/graphics:Yellow)
(coalton/graphics:line! 0 0 639 479 coalton/graphics:Red)
```

The drawing persists even if you switch languages. Mine displays changes
and polls input automatically. `show!` and `animate!` return immediately
to the REPL. Use `present!` only in standalone programs.

The `gfx:` prefix below is local to packages that declare
`(:local-nicknames (#:gfx #:coalton/graphics))`. Mine's graphics template
does this for you (using `graphics:` if the project is named `gfx`).
To use `gfx:` in `COALTON-USER` too, add this setting to [`.mine`](../mine/README.md#configuration):

```lisp
:repl-init (miser-ext:add-package-local-nickname "GFX" "COALTON/GRAPHICS" "COALTON-USER")
```

## Running outside Mine

Install the [raylib 6.2](https://github.com/raysan5/raylib/releases/tag/6.2)
shared library for your Lisp's architecture. You'll also need CFFI support
for passing structs by value:

- **SBCL:** Building `cffi-libffi` requires a C compiler and libffi
  development files (`libffi-dev` on Debian). The libffi shared library
  is required at run time.
- **Miser:** Use a build with shared library and libffi support and the
  [Miser port of CFFI](https://github.com/cffi/cffi/pull/447)
  [pinned by Mine](../mine/ci/fetch-deps.lisp).

On your Lisp's initial thread, run `(asdf:load-system "coalton/graphics")`,
try the drawing above, then call `(coalton/graphics:show!)` to keep the
window open. If CFFI can't find raylib, add its directory to
`cffi:*foreign-library-directories*` before the first window or image operation.

For a project, add `"coalton/graphics"` to the system's `:depends-on` list.
Open the window in `main`, not while loading the system. To run an example,
make its directory visible to ASDF and call its `main` on the initial thread.

## Animation

Pass `gfx:animate!` a function of type `F32 -> Void`. It receives the elapsed
seconds since the previous frame, or zero on the first frame. It draws on a
copy of the last frame, so use `gfx:clear!` to start fresh. Return promptly:
the window thread also handles input and drawing requests from other threads.

In Mine's **Development** mode, beam a new definition of a named callback
to change the running animation. To replace a closure, call `gfx:animate!`
again. Use `gfx:pause!`, `gfx:step!`, and `gfx:resume!` to inspect frames.
`gfx:stop!` leaves the last picture on screen.

If a callback fails, Mine pauses the animation and keeps the last complete
frame. Changes to variables and files still take effect. If a callback hangs
while the REPL is idle, choose **F4:REPL > Interrupt**. The interrupt takes
effect when Lisp regains control. Beam a correction and step again.

In a standalone program, `gfx:animate!` runs until you close the window or
call `gfx:stop!`, which also closes the window. In a manual loop, call
`(gfx:present!)` once per frame while `(gfx:screen-open?)` is true.

## Drawing and saving

`gfx:screen!` replaces the canvas. `gfx:set-title!` changes only the title.
Coordinates start at the top left. If the window scales down to fit the
desktop, drawing, mouse positions, and saved images still use the original
canvas coordinates. The pointer can be outside the canvas.

To draw a single frame, pass `gfx:draw!` a zero-argument function. The
canvas updates only if the function returns normally.

Shapes, text, and images blend over the canvas. `gfx:pixel!` and
`gfx:clear!` store the exact color, including alpha. `gfx:pixel-at` reads
it back. The window shows transparent pixels against black. PNGs retain the alpha channel.

Rectangles and circles are filled by default. For a one-pixel border, pass
`:outline True` in Coalton or `:outline t` in Common Lisp.

`gfx:load-image` reads an image into Lisp memory. Draw it with
`(gfx:blit! image x y)`, positioning its upper-left corner at `x`, `y`.
An image loaded into a top-level binding at build time can travel with
the executable. Distribute any files the program opens at run time.

`(gfx:save-screen! "plot.png")` saves the canvas, including work so far in
the current frame. `(gfx:save-image! image "copy.png")` needs no window.
Both replace an existing `.png` file.

## Keyboard and mouse

Read input in the frame callback or your `gfx:present!` loop. Repeated
reads in one frame give the same answer. A press and release between
polls can be missed.

| When to act | Keyboard | Mouse |
| --- | --- | --- |
| Once on press | `gfx:key-pressed?` | `gfx:mouse-pressed?` |
| Every frame while held | `gfx:key-down?` | `gfx:mouse-down?` |
| Once on release | `gfx:key-released?` | `gfx:mouse-released?` |

For example, place one dot per press rather than drawing a trail:

```lisp
(when (gfx:mouse-pressed? gfx:MouseLeft)
  (let (values x y) = (gfx:mouse-position))
  (gfx:circle! x y 4 gfx:Yellow))
```

The other buttons are `gfx:MouseMiddle` and `gfx:MouseRight`.
`(gfx:mouse-wheel)` returns signed movement this frame as an `F32`, or
zero when still. If both axes moved, it uses the larger absolute movement.

`(gfx:key #\A)` names a physical key, not text input. Use ASCII letters
(either case), digits, space, or unshifted US punctuation:
`` ' , - . / ; = [ \ ] ` ``. For example, use `(gfx:key #\=)` for the
key marked `=` and `+`. Named keys below use the `gfx:` prefix:

| Keys | Names |
| --- | --- |
| Arrows | `KeyLeft`, `KeyRight`, `KeyUp`, `KeyDown` |
| Editing | `KeySpace`, `KeyEscape`, `KeyEnter`, `KeyTab`, `KeyBackspace`, `KeyInsert`, `KeyDelete` |
| Navigation | `KeyHome`, `KeyEnd`, `KeyPageUp`, `KeyPageDown` |
| Function keys | `KeyF1` through `KeyF12` |
| Modifiers | `KeyLeftShift`, `KeyLeftControl`, `KeyLeftAlt`, `KeyLeftSuper`, and their `KeyRight` counterparts |

Escape and F12 have no default actions. Use the window's close button or
call `(gfx:close!)` between frames. If no window is open, operations that
require one signal `gfx:screen-closed`. Handle it with a
`((the gfx:screen-closed _) ...)` branch of `catch` in Coalton or a
`handler-case` clause in Common Lisp.
