# Animation Editor

[Manual](../Manual.md) | [Main editor](main-editor.md) | [Animate the car](car-animation.md)

Open **Tools > Animation Editor** with the drawing you want to animate. The
left side holds the animation settings, keyframe table, and export controls.
The right side shows the selected frame or the entire sheet. The slider at the
bottom selects an output frame. Its label also shows the exported sprite
sheet's width and height in pixels.

![Animation Editor showing the keyframe table, a single-frame preview, and the frame slider](animation-editor.png)

## Start an animation

1. Set **Frame count** (1–256) and **Sheet columns**. Use `0` columns for
   automatic layout. A project with no animation draft opens with example
   rotation keys; use **Clear all** if you want to start fresh.
2. Click **Add**. The frame defaults to the current slider position. Click
   the **Target property** cell and its `…` button. Use the picker to select
   what the key controls:

   | Target | How to select it | Example property |
   |---|---|---|
   | Whole drawing | **Document (all layers)** | `Rotation` |
   | One layer | Choose the layer, then **Layer** | `Visible` |
   | One point | Choose the layer and **Points**, then click a marker | `X` or `Y` |
   | One stroke | Choose the layer and **Segments**, then click the stroke guide | `StrokeWidth` |
   | One area | Choose the layer and **Areas**, then click the area | `Fill` |

   Pick a property from the list and click **Select property**. The available
   properties depend on the target. For example, `StrokeGradientOffset`
   requires a gradient stroke configured in the main editor.
3. Enter **Frame** and **Value**. Put another key on the same target and
   property at a different frame. Numeric values interpolate between keys;
   some properties, such as visibility, change in steps. Before the first
   key, the drawing's value applies; after the last, its value is held.
   Frame `N+1` can be used as an end key for `N` output frames but is not
   itself exported.

For point `X` and `Y`, the picker fills **Value** with `model` when you choose
a new target or the value is empty. You can also type `model` into an existing
key to return to the point's coordinate in the source drawing. The value is
read again when the animation is rebuilt, and interpolates like a numeric key.

To reuse a cell's contents, click inside its text editor and press **Ctrl+A**
then **Ctrl+C**. Click inside the destination cell, select its text with
**Ctrl+A**, and press **Ctrl+V**. This works for **Target property**, **Frame**,
and **Value**. For several keys on one target, use the picker once and paste
the target into the other rows, then set a different frame for each key.

## Check, save, and export

- Use **Single frame** and the slider to inspect particular frames. Use
  **Autoscroll** to replay from frame 1. Set a positive delay in milliseconds;
  **Loop** repeats the entire animation, and **Stop** pauses it at the
  current frame.
- A red message below the table identifies the problem and, for invalid
  keys, the affected row. Check the target, frame, and value in that row.
  Two keys cannot control the same target property on the same frame.
  Fix errors before exporting; **Export sheet...** is disabled while
  the animation is invalid.
- When a layer or object is deleted, its keys keep the last target name and
  report **Missing animation target**, even if another object has that name.
  Undo the deletion in the main editor, or use `…` on each affected target
  cell to select a replacement. Renaming or reordering layers does not break
  existing keys.
- **Sprite sheet** lets you check the output arrangement. **Export sheet...**
  writes a transparent PNG in frame order, left to right and then down.
  The playback delay is a preview setting, not part of the PNG.
- Edits are applied to the document as the preview refreshes. Use
  **Save As...** to create a `.gfx` file with the animation, or close
  the Animation Editor and use **File > Save** in the main editor.
  Exporting the sheet does not save the keyframes.
- An MCP client can update the draft with or without the Animation Editor
  open. If you open it to watch, its keyframe grid and preview update live.

Next: [Animate the tutorial car](car-animation.md), including exact keyframes and a worked validation error.
