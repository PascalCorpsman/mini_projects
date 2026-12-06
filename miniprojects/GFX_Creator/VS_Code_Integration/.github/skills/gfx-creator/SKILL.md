---
name: gfx-creator
description: Use GFX Creator through its MCP server to inspect or edit drawings, manage layers and points, animate and export sprite sheets, or open and save editable .gfx documents on the client.
---

# GFX Creator

Use the connected GFX Creator MCP server for editor operations. Check which tools are available in this session before editing. If the server or a tool is missing, ask the user to start the application with `-mcp`, reconnect the server in VS Code, and open a fresh chat if necessary. Do not modify project source files to work around missing editor tools.

## Inspect and edit

- Call `get_document` to inspect the current drawing and resolve layer names and object IDs. Layers are listed from bottom to top. Coordinates are normalized from `-0.5` to `0.5`, centered at `(0, 0)`, with X increasing rightward and Y upward.
- When the user refers to selected objects, call `get_selection` with `{}` just before editing. Use the returned `layer` and the IDs in `points`, `segments`, and `areas` to target the edit. If the selection is empty or does not match the requested edit, ask the user to select the intended objects instead of guessing. If the tool is unavailable, tell the user rather than inferring selection from the document or image.
- The user authorizes removing the unchanged built-in yellow startup arrow without asking. When a blank canvas is needed, use `new_document` without `discard_unsaved_changes` if the current document is confirmed to be that untouched demo. A layer name of `Arrow` alone is not proof. If the tool reports unsaved changes, or if the current artwork cannot be confirmed as the untouched demo, follow the normal replacement safeguards below.
- Use the discovered schemas for layer and point edits. Batch related operations when the tool accepts a list, and check the result before relying on returned names or IDs. Do not delete layers or dependent geometry beyond what the user authorized.
- Use `update_layers` to set layer antialiasing to `none`, `2x2`, `4x4`, or `8x8`. Use `move_layer` with a layer name and its final zero-based index (`0` is the bottom). Moving a layer keeps the current active layer.
- Use `set_image_size` with a whole-number `size` between 8 and 512. It changes the pixel dimensions of the square image, not the normalized coordinates.
- Use `get_image` with `{}` to inspect the rendered drawing without editor overlays. Describe visual details only if the client exposes the actual image. To save a PNG, decode the image block's Base64 `data` and write the bytes to the user-selected client path.

## Generate points from formulas

- If you can evaluate the formulas reliably, compute the coordinates on the client and submit all points in one `add_points` call. This creates points only; it does not connect them.
- If the formulas are too complex to evaluate reliably, do not guess coordinates. Ask the user to select the intended layer and use **Edit > Formula points...**. Provide separate copy-and-paste expressions for **X(t)** and **Y(t)** in the editor's syntax, plus the value for **Last t (N)** and whether to enable **Connect consecutive points**. The dialog samples `t` from 0 through N, inclusive, and uses degrees for trigonometry. Tell the user to click **Create**, then inspect the result with `get_document` before continuing.

## Edit segments

- Use `add_segments` with existing point IDs on one layer. A circle uses a center and a point on the circumference; an arc uses an intermediate point on the curve. A Bezier needs both handles.
- Use `update_segments` with existing segment IDs. A `geometry` update replaces the whole geometry and can detach linked area edges. Changing away from a circle clears its fill. Style updates can change individual fields without replacing geometry.
- Use pixels for stroke `width_px` and wave `amplitude_px`, degrees for wave `phase`, and `#RRGGBBAA` colors. A stroke gradient uses increasing stops from 0 to 100 percent; use `gradient: []` to restore the solid color.
- When adding or updating a circle, omit `stroke.start_cap`, `stroke.end_cap`, `wave.hard_start`, and `wave.hard_end` entirely. The server rejects the wave-end fields even when they are `false`. A wavy circle can use `wave: {"amplitude_px":5,"cycles":14}`.

## Edit areas and fills

- Use `add_areas` with ordered `point_ids` on one layer; do not repeat the first ID. Set `link_segments: true` only when you want uniquely matching edges to follow existing segments. For a region between two segments with shared endpoints, pass both `segment_ids` instead.
- Use `update_areas` to rename or edit a contour in order. Point insertion and removal need a straight contour with distinct points. Replacing a contour point can detach linked edges.
- Use `set_fills` on areas or circle segments. Solid fills take `#RRGGBBAA`; gradients take increasing stops from 0 to 100 percent. Linear and radial fills need existing `start_point` and `end_point` IDs on the same layer. Edge-distance fills take `edge_width_px` at the current image size. To shift an existing gradient without replacing it, send only the object `id` and `gradient_offset`.

## Transform the whole drawing

- Use `scale_drawing` with a positive `factor`, or `rotate_drawing` with `degrees` (positive is counterclockwise). Both act on all layers around the canvas center and leave the image size unchanged. Points outside the canvas are clamped.
- For rotation room, call `rotate_drawing` with `{"degrees":0,"fit_all_angles":true}`. This shrinks the whole drawing if the visible artwork needs more room, without rotating it. Check `changed` and `scale_factor` before reporting the result.

## Animate and export

- Use `set_animation` to replace the draft with `frame_count` from 1 to 256, `sheet_columns` from 0 to 256 (0 for automatic layout), and the complete `keyframes` list. Each key takes an Animation Editor `target`, an integer `frame`, and an editor-formatted `value` string. Frame `frame_count + 1` can be an end key but is not exported. Use `keyframes: []` for a draft without keys.
- The Animation Editor is optional for MCP. If the user wants to watch or edit alongside you, mention **Tools > Animation Editor** so they can open it themselves. Never open or close it on their behalf.
- `set_animation` does not change the base drawing. It updates the grid and preview if the Animation Editor is open. The user's edits are shared after the editor refreshes its preview. Use `get_document` before editing an existing draft and preserve unrelated settings and keys when replacing it. If a call reports pending editor edits, wait for the preview and read the draft again before retrying.
- Call `export_sprite_sheet` with `{}` for the transparent animation PNG. Save the image block on the client as for `get_image`; exporting does not save the draft. Use `save_document` separately to keep the animation editable.

## Work with `.gfx` files

- **Open:** Read the user-selected `.gfx` file on the client as UTF-8. Call `open_document` with its complete text in `contents`. Do not send a path in place of the contents. Successful opening replaces the editor document and clears its undo history.
- **Save:** Call `save_document` with `{}`. Write the returned text block verbatim as UTF-8 to the user-selected client `.gfx` path, not the MCP response envelope. Confirm before overwriting unless the user already authorized it. Report the path only after the write succeeds. This does not change the editor's file path or clear its unsaved indicator.
- **Replace safely:** Never pass `discard_unsaved_changes: true` to `open_document` or `new_document` unless the user explicitly confirms that the current unsaved changes may be lost.
- If local file access or a complete tool result is unavailable, say so. Do not claim that a file was read or written, or reconstruct a truncated `.gfx` result.
