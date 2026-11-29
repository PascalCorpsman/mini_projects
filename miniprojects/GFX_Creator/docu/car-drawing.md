# Car tutorial, part 1: Draw the car

[Manual](../Manual.md) | [Main editor](main-editor.md) | [Next: Animate the car](car-animation.md) | [Sunset tutorial](sunset-scene.md)

Build a top-down, 128 × 128 car with four layers: **Wheels**, **Body**,
**Windows**, and **Lights**, from bottom to top. The nose points down in the
base drawing. The axles sit behind the body so only the two ends of each
stroke look like tires. In [part 2](car-animation.md) you will animate the
stripes in those strokes and turn the car to face four directions.

Open [Car_Tutorial.gfx](../examples/Car_Tutorial.gfx) to compare your result
at any point. Coordinates below reproduce its proportions; small differences
are fine if you prefer to work by eye. For precise placement, use the
inspector's **X** and **Y**. If an existing point is too close to the desired
position, place the new point a little farther away and then edit its values.

## 1. Generate and trim the body

1. Choose **File > New**, check that **Image size** is **128 × 128**, and
   save the empty project with **File > Save as**.
2. Use **Edit > Formula points...**. Leave **Connect consecutive points**
   off. Enter these settings and click **Create**:

   | Field | Value |
   |---|---|
   | X(t) | `0.25 * cos(t * 22.5)` |
   | Y(t) | `0.75 * 0.90 * sin(t * 22.5)` |
   | Last t (N) | `15` |

   Each sample advances `360 / 16 = 22.5°`. The cosine and sine sample a
   circle, with independent X and Y scales for a narrow body. The `0.75`
   factor reduces the Y extent from `0.90` before the canvas clamps it.
   The six clamped points are intentional: removing them makes the hood
   and rear ends flat.

   ![Formula points dialog reporting sixteen generated points, six clamped to the canvas](formula-points.png)

3. The generated points start selected. Right-click empty canvas to clear
   that selection. **Shift**-click the three points on the top canvas edge
   and the three on the bottom edge, then press **Delete**. The two
   shoulders just inside each edge stay. If you prefer a marquee, enclose
   just one row, choose **Point > All**, and add the other row with
   **Shift**-click.

   ![Only the six points on the outer edges are selected for deletion](body-trim.png)

4. Box-select all ten remaining points and choose **New Area...**. Check
   that the outline runs around the body without crossing. Click **Create**.
   Set **Fill** to solid blue (`#244DBDFF`, in `#RRGGBBAA` notation).
   Click **Rename Layer** and call it `Body`. Clear the selection to set
   the layer's **Antialiasing** to **4x4**.

   ![Marquee around the ten points left for the body outline](body-selection.png)

## 2. Make the wheels from two strokes

1. **Add Layer**, name it `Wheels`, and use **Move Layer Down** to put it
   below `Body`. In `Wheels` place the first axle's endpoints at
   `(0.36, 0.20)` and `(-0.36, 0.20)`. Select the right endpoint, add the
   left endpoint with **Shift**-click, then right-click a selected point
   and choose **Segment > New Line**. This creates `Segment 1`.
2. Set **Width (px)** to `24`, and set **Start cap** and **End cap** to
   **Flat**. Open **Stroke** with its `…` button and set **Stroke mode**
   to **Across stroke width**. Select a stop or handle and use
   **Stop color...** to set its color. Use **Add stop** and **Position (%)**
   for the interior stops. Alternate opaque light `#F8F8F8FF` and dark
   `#16181DFF` at `0, 12, 26, 45, 61, 82, 100%`, starting and ending light.
   Matching ends let the pattern wrap without a color discontinuity.

   ![Across-stroke gradient with alternating light and dark stops](wheel-gradient.png)

3. Use **Ctrl+A** to select both endpoints on `Wheels`, then **Ctrl+C**
   and **Ctrl+V** to duplicate the complete axle on the same layer.
   The copied endpoints start on top of the originals and are selected.
   Without clearing the selection, drag either endpoint straight down.
   Both copied points move together; the original axle stays put. Aim for
   `Y = -0.31` on both endpoints of the new `Segment 2` and keep
   `X = ±0.36`. Adjust the coordinates in the inspector if needed.

   ![The copied axle has been dragged down on Wheels while the original stays in place](axle-copy.png)

4. Toggle the eye next to `Body` to see the complete axle strokes. Turn it
   back on to see only the tread ends, then set **Antialiasing** on
   `Wheels` to **2x2**.

   ![Two axle strokes behind the body, with the rear axle's width, gradient, and cap settings visible](wheel-segment.png)

## 3. Mirror and fill the windows

1. Add a layer named `Windows` above `Body`. Place only the left-side
   points below. The values still refer to the unscaled drawing.

   | Outline | Left-side vertices, in contour order |
   |---|---|
   | Windshield, one wide area | `(-0.165, -0.305)`, `(-0.092, -0.155)` |
   | Rear window, one wide area | `(-0.165, 0.274)`, `(-0.089, 0.125)` |
   | Front side window, one per side | `(-0.182, -0.287)`, `(-0.106, -0.145)`, `(-0.117, -0.040)`, `(-0.202, -0.044)` |
   | Rear side window, one per side | `(-0.207, -0.019)`, `(-0.120, -0.015)`, `(-0.105, 0.113)`, `(-0.181, 0.242)` |

2. Place two helper points at `(0, -0.39)` and `(0, 0.39)`. Select only the
   twelve window points. For example, use **Ctrl+A** and then **Ctrl**-click
   each helper to remove it from the selection. Choose **Edit > Mirror
   Points...**, then click the two helpers in turn. They define an exact
   vertical axis. The new points have the same Y and the opposite X.
   Clear the selection and remove the two helpers after mirroring.

   ![The mirror tool asks for the second point on the centerline](mirror-axis.png)
   ![The window points mirrored across the centerline, before any areas are filled](mirrored-points.png)

3. For each window, drag a selection rectangle and choose **New Area...**.
   A box around the windshield or rear window may also catch nearby side
   window corners. Use **Remove Point** in the dialog to exclude extras
   from the outline without deleting them from the layer. Alternatively,
   choose **Point > All** and **Ctrl**-click an extra point to remove it
   from the selection, then right-click a remaining point and choose
   **Area > New Area...**.

   ![The radial menu offers New Area for the points enclosed by the window marquee](window-radial.png)
   ![The window outline crosses itself because extra corners are included](window-area.png)

4. Arrange the four corners around each outline with **Move Up** and
   **Move Down**. For the two wide windows, follow the two left points
   in the table, then the two mirrored right points in reverse order.
   Use one four-point area for each side window. Check the outline preview
   for crossed edges before clicking **Create**.

   ![The same outline after removing extra corners and ordering the four windshield vertices](window-area-ready.png)

5. Set the first window's **Fill** to solid `#77C8F2B8` (RGBA
   `119, 200, 242, 184`). Right-click that inspector value and choose
   **Copy color**. Select each other window and use **Paste as solid color**
   on its **Fill** value. If you still need to select a window after
   creating it, right-click one of its corners and choose it under **Area**.
   Set **Antialiasing** on `Windows` to **2x2**.

## 4. Make room for rotation and add lights

1. Show all the drawing layers, then right-click empty space. Open
   **Rotate** in the inspector, keep the angle at `0°`, and enable
   **Shrink drawing to fit at every rotation angle**. Click **Apply**.
   This scales the current drawing around its center without changing the
   base direction. In this example the dialog shows about `87.90%`.

   ![Rotate dialog with the fit checkbox enabled and a scale of 87.90 percent](fit-rotation.png)

2. Add `Lights` above `Windows`. Use the same four-point areas, mirroring,
   and color copy as for the windows. The following coordinates are for
   the **already scaled** drawing; mirror each set across `X = 0`.

   | Left light | Vertices | Solid fill |
   |---|---|---|
   | Headlight at the nose | `(-0.144, -0.412)`, `(-0.126, -0.449)`, `(-0.063, -0.451)`, `(-0.074, -0.414)` | `#FFF6CFFF` |
   | Taillight | `(-0.127, 0.400)`, `(-0.121, 0.427)`, `(-0.063, 0.427)`, `(-0.067, 0.399)` | `#F44535FF` |

   Set **Antialiasing** on `Lights` to **2x2**. If you change the lights or
   move geometry farther out, recheck the fit after all layers are visible.
3. Toggle **Show control points** off to inspect the clean drawing and save.

   ![Finished car with lights and four English-named layers](main-editor.png)

Next: [Animate the car and export the sprite sheet](car-animation.md).
