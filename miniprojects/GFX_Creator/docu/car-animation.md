# Car tutorial, part 2: Animate the car

[Manual](../Manual.md) | [Animation Editor](animation-editor.md) | [Previous: Draw the car](car-drawing.md)

Use your drawing from [part 1](car-drawing.md), or open the finished
[Car_Tutorial.gfx](../examples/Car_Tutorial.gfx) to inspect the complete setup.
The sheet will contain four directional loops of 32 frames each. The car
stays centered in each frame: the sprite moves through your game when the
game changes its position, not when the texture plays.

## 1. Define the four directions

Open **Tools > Animation Editor**. If starting with an unanimated drawing,
click **Clear all** to remove the sample rotation keys. Set **Frame count**
to `128` and **Sheet columns** to `32` so each direction occupies one row.
For the first key, click **Add** and open the target cell's `…` picker.
Choose **Document (all layers) > Rotation**, then **Select property**.
Enter the frame and value. For the other rotation keys in the table,
reuse the first **Target property** cell: click its text, press **Ctrl+A**
and **Ctrl+C**, then paste it into the new target cells with **Ctrl+V**.
You only need the picker once per target.

| Sheet row | Direction | Rotation keys (`frame : value`) | Wheel keys for **each** axle (`frame : value`) |
|---|---|---|---|
| 1 | Down | `1 : 0`, `32 : 0` | `1 : 0`, `32 : -100` |
| 2 | Right | `33 : 90`, `64 : 90` | `33 : 0`, `64 : -100` |
| 3 | Up | `65 : 180`, `96 : 180` | `65 : 0`, `96 : -100` |
| 4 | Left | `97 : 270`, `128 : 270` | `97 : 0`, `128 : -100` |

Positive rotation is counterclockwise. Holding the same angle at the start
and end of each row keeps the car pointing in that direction throughout.
The next direction begins on the very next frame, with no intermediate
turning frame.

## 2. Make the treads move

Add a key and open its `…` picker. Choose `Wheels` in **Document / layer**,
select **Segments**, and click the upper axle guide. Select
`StrokeGradientOffset` under **Property**, then click **Select property**.
Repeat for the lower axle by clicking its guide.

![Target picker with Wheels selected, the upper axle chosen, and the stroke-gradient property selected](animation-target.png)

The generated paths in the example are:

```text
Wheels.Segment 1.StrokeGradientOffset
Wheels.Segment 2.StrokeGradientOffset
```

Use the names returned by your picker if yours are different. Copy each
target cell into the other rows for that axle and enter the **Wheel keys**
from the table. From `0%` to
`-100%`, the gradient runs once across the stroke width and wraps back to
the initial pattern; the first and last frames of each directional loop
match. There are 24 keys in total: eight each for rotation and the two axles.

## 3. Fix a bad key

To see validation in action, temporarily change the second rotation key's
frame from `32` to `1`. Now `Rotation` has two keys at frame `1`.
The preview clears, the message under the grid identifies row 2, and
**Export sheet...** is disabled. Put `32` back to restore the preview.

![Duplicate rotation key at frame 1; row 2 is reported below the grid and export is disabled](animation-error.png)

If `StrokeGradientOffset` does not appear in the picker, make sure you
clicked an axle in **Segments** and gave that stroke an **Across stroke
width** gradient in the main editor. If a target is unknown, pick it
again instead of guessing its spelling. If a frame is rejected, check
the frame count and whether you meant an output frame or an end key.

## 4. Play and export

1. In **Single frame**, scrub to the first, middle, and last frame of each
   direction. The angle should stay fixed while the treads shift. In
   particular, check the frame pairs `32/33`, `64/65`, and `96/97`.
2. Set `100` ms, enable **Loop**, and press **Autoscroll**. The editor
   plays all 128 frames, so it switches directions every 32 frames. In
   a game, play just the row for the current direction.

   ![Autoscroll running on frame 42, showing the car facing right and the tread pattern in motion](animation-autoscroll.png)

3. Click **Stop**, switch to **Sprite sheet**, and check the four rows.
   Click **Export sheet...**. At 128 × 128 pixels per frame the full
   transparent PNG is **4096 × 512 pixels**.

   ![Sprite sheet preview with four rows of 32 frames](animation-sheet.png)

4. Close the Animation Editor and save the `.gfx` project as well. This
   keeps the layers and keys editable; the PNG keeps only the rendered frames.

Next: [Draw the sunset](sunset-scene.md) to try circles, curves, waves, and gradients.

[Back to the manual](../Manual.md) | [Back to the drawing tutorial](car-drawing.md)
