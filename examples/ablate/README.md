# Ablate

Clear the wall by reflecting laser pulses with the paddle. Glass prisms
split a pulse in two. Fire without moving to hit one on your first shot.

In Mine, open [`ablate.asd`](ablate.asd), choose **F5:Project > Beam Project**,
and run `(ablate:main)` in the REPL. [Outside Mine](../../graphics/README.md#running-outside-mine),
run `(asdf:load-system "ablate")` first.

| Control | Action |
| --- | --- |
| Move the mouse or press the left and right arrows | Move the paddle |
| Left click or Space | Fire, pause, resume, or reset after a game ends |
| R | Reset the game |

Catch pulses near the ends of the paddle to send them off at wider angles.
Each brick scores 100 points per pulse in play. You lose a life only when
the last pulse falls past the paddle. You have three lives.

## Try a live edit

In **Development** mode, open [`src/main.ct`](src/main.ct). Change a
color in `brick-color` and press **Alt+c** inside the definition.
The remaining bricks change color without resetting your score.
To change the way the paddle steers, try editing `aim`.

## Testing

Run `(asdf:test-system "ablate")` to check the pulse mechanics without
opening a window.
