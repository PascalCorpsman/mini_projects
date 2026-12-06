# Main editor

[Manual](../Manual.md) | [Animation Editor](animation-editor.md) | [Draw the car](car-drawing.md)

![Canvas, property inspector, and layer controls in the main editor](main-editor.png)

## Find your way around

- **Left: property inspector.** Click a **Value** cell to edit it or reveal its
  `…` button. The help below the inspector describes the selected property.
  Edit **Name** to rename the selected point, segment, or area; animation
  targets that use the old name follow the rename.
  With nothing selected, the inspector shows **Image size**, layer
  **Antialiasing**, and the global **Scale** and **Rotate** tools.
- **Center: canvas.** The checkerboard shows transparency. The center is
  `(0, 0)`; X increases rightward and Y upward. Both range from `-0.5` to `0.5`.
  Stroke widths are in pixels, not in these coordinate units.
- **Right: layers and preview controls.** `*` in the **A** column marks the
  active layer. Click a visible layer's name to edit it. Click its eye in
  **Visible** to hide or show it; this also affects rendering and export.
  Layers higher in the list draw over those below. The background choice and
  **Show control points** affect the preview only. Turn control points back on
  when you want to edit geometry.

## Make a line and an area

1. Choose **File > New**. With **Show control points** on, click empty canvas
   space to place two points. To position a point precisely, select it and edit
   its **X** and **Y** in the inspector.
2. Drag a rectangle from empty space around just the two points. Choose
   **New Segment** from the radial menu to create a line. Alternatively,
   select two points with **Shift**-click, right-click one of them, and choose
   **Segment > New Line**. Adjust **Width (px)**, **Stroke**, and the end caps
   in the inspector. Use **Type** to switch to an arc, circle, or Bézier.
3. Add a third point off the line. Box-select the three points and choose
   **New Area...**. In the dialog, order the points around the outline, not
   across it, and click **Create**. Set **Fill** in the inspector. Points can
   be shared: moving one also moves every segment or area that uses it.

## Cut holes or notches in an area

Select the base area and open **Cutouts** in the Object Inspector.
Check or uncheck other areas or circles on the same layer. The preview updates
immediately, showing the remaining base in gray and the cutouts in white.
Click **OK** to apply or **Cancel** to keep the original cutouts. Uncheck
everything to remove all cutouts.
A cutout stays editable through its points or related-geometry menu. Moving its
points changes the base area immediately.

Cutouts can overlap or extend past the base area. They hide their own fill,
not any independent segment stroke, and reveal whatever was drawn underneath.
The base area's edge-distance gradient follows the new visible boundary,
including the hole or notch. An area used as a cutout cannot have cutouts of
its own.

## Select, edit, and save

| Gesture or command | Result |
|---|---|
| Left-click a point | Select that point. Drag it to move it. |
| Right-click a point | Find that point and its related geometry in the radial menu. |
| Right-click empty space | Clear the selection without adding a point. |
| Drag from empty space | Box-select points or find the geometry they define. Use **Point > All** if the menu appears and you want all the enclosed points. |
| **Shift**-click a point / **Ctrl**-click a point | Add / toggle a point in the selection. |
| **Shift**-drag a rectangle | Add all enclosed points to the selection without opening the menu. The drag may start on a point, which is added as well. Repeat to keep extending the selection. |
| **Ctrl+A** | Select all points on the active layer when not editing a text field. |
| **Ctrl+C** / **Ctrl+V** | Copy/paste selected points and any complete segments and areas they define. Paste keeps the original coordinates and selects the copies. Drag one selected point to move the copies together, even if they still overlap the originals. |
| **Delete** | Delete selected geometry or points. Check the warning before deleting points used by other objects. |
| **Ctrl+Z** / **Ctrl+Y** | Undo / redo. |

Use **Edit > Formula points...** to generate points from expressions,
**Edit > Mirror Points...** to copy them across an axis, or **Edit > Rotate
Copies 180 Degrees...** to copy them around a center. These point-copy tools
do not copy the segments or areas that use those points.

Use **File > Save** to keep the project editable. Use **File > Export** for a
static image; choose PNG to preserve transparency. To animate the drawing, open
**Tools > Animation Editor**.

Next: [Animation Editor](animation-editor.md), [draw the tutorial car](car-drawing.md),
or [draw the sunset](sunset-scene.md) to try the segment types, waves, and gradients.
