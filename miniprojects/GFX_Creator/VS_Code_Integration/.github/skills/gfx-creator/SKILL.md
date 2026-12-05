---
name: gfx-creator
description: Use GFX Creator through its MCP server to inspect or edit drawings, manage layers and points, render PNG previews, or open and save editable .gfx documents on the client.
---

# GFX Creator

Use the connected GFX Creator MCP server for editor operations. Check which tools are available in this session before editing. If the server or a tool is missing, ask the user to start the application with `-mcp`, reconnect the server in VS Code, and open a fresh chat if necessary. Do not modify project source files to work around missing editor tools.

## Inspect and edit

- Call `get_document` to inspect the current drawing and resolve layer names and object IDs. Layers are listed from bottom to top. Coordinates are normalized from `-0.5` to `0.5`, centered at `(0, 0)`, with X increasing rightward and Y upward.
- Use the discovered schemas for layer and point edits. Batch related operations when the tool accepts a list, and check the result before relying on returned names or IDs. Do not delete layers or dependent geometry beyond what the user authorized.
- Use `update_layers` to set layer antialiasing to `none`, `2x2`, `4x4`, or `8x8`. Use `move_layer` with a layer name and its final zero-based index (`0` is the bottom). Moving a layer keeps the current active layer.
- Use `set_image_size` with a whole-number `size` between 8 and 512. It changes the pixel dimensions of the square image, not the normalized coordinates.
- Use `get_image` with `{}` to inspect the rendered drawing without editor overlays. Describe visual details only if the client exposes the actual image. To save a PNG, decode the image block's Base64 `data` and write the bytes to the user-selected client path.

## Generate points from formulas

- If you can evaluate the formulas reliably, compute the coordinates on the client and submit all points in one `add_points` call. This creates points only; it does not connect them.
- If the formulas are too complex to evaluate reliably, do not guess coordinates. Ask the user to select the intended layer and use **Edit > Formula points...**. Provide separate copy-and-paste expressions for **X(t)** and **Y(t)** in the editor's syntax, plus the value for **Last t (N)** and whether to enable **Connect consecutive points**. The dialog samples `t` from 0 through N, inclusive, and uses degrees for trigonometry. Tell the user to click **Create**, then inspect the result with `get_document` before continuing.

## Work with `.gfx` files

- **Open:** Read the user-selected `.gfx` file on the client as UTF-8. Call `open_document` with its complete text in `contents`. Do not send a path in place of the contents. Successful opening replaces the editor document and clears its undo history.
- **Save:** Call `save_document` with `{}`. Write the returned text block verbatim as UTF-8 to the user-selected client `.gfx` path, not the MCP response envelope. Confirm before overwriting unless the user already authorized it. Report the path only after the write succeeds. This does not change the editor's file path or clear its unsaved indicator.
- **Replace safely:** Never pass `discard_unsaved_changes: true` to `open_document` or `new_document` unless the user explicitly confirms that the current unsaved changes may be lost.
- If local file access or a complete tool result is unavailable, say so. Do not claim that a file was read or written, or reconstruct a truncated `.gfx` result.
