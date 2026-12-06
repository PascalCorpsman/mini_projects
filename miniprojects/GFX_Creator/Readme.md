# GFX Creator

GFX Creator is a parametric 2D editor for making game textures and sprites.
Instead of painting individual pixels, you build an image from editable
geometry and render it at the size you need.

I started it because I kept writing one-off graphics generators for
[Config TD](https://github.com/PascalCorpsman/ConfigTD).
[PixelEditor](../PixelEditor/Readme.md) is handy for pixel art, but when I want
to move a curve, change a gradient, or render the same shape at a different
size, I'd rather edit the geometry than redraw the pixels.

The exported textures can then be turned into full animations with the
[Animation Editor](https://github.com/PascalCorpsman/Examples/tree/master/OpenGL/Animation_Editor).

![GFX Creator editor preview](preview.png)

## What you can do

- Build layered images from lines, arcs, circles, and Bezier curves. Move a
  shared control point to update all the geometry that uses it.
- Right-click a control point to find its segments and areas in a radial menu.
  Edit their properties in the inspector and see the result in the preview.
- Style strokes and filled areas with colors, transparency, and gradients.
  Add waves to strokes or generate control points from formulas.
- Scale or rotate the geometry around the image center, toggle layer
  visibility, and experiment with undo and redo.

## Save and export

Save your editable project as a `.gfx` file (JSON). Use **File > Export** to
render a PNG or BMP. PNG preserves partial transparency; BMP uses magenta
(`#FF00FF`) as a transparency key and does not support partial transparency.

## Animation

**Tools > Animation Editor** opens an early prototype. It can save keyframe
drafts in the project, preview a full rotation, and export that rotation as a
PNG sprite sheet. The keyframe values do not drive the rendered frames yet.

## Control from VS Code (MCP)

Start GFX Creator with `-mcp` (`./gfx_creator -mcp` on Linux,
`gfx_creator.exe -mcp` on Windows) to run an MCP server at
`http://127.0.0.1:8000/mcp`. It accepts connections only from the same
computer. Copilot in VS Code can then inspect the open drawing, render it as a
PNG, change the image size, undo and redo, and open or save `.gfx` files. It
can also add, update, reorder, and delete layers, and add, move, copy, mirror,
and delete points. The MCP server is still a work in progress, and more
functionality will be added over time.

[VS_Code_Integration](VS_Code_Integration/README.md) contains the MCP
configuration, a Copilot agent skill, and step-by-step setup instructions.

## Manual

The [manual](Manual.md) walks you through the main editor and the Animation
Editor, and includes a two-part tutorial that draws and animates a car. The
finished tutorial project is
[examples/Car_Tutorial.gfx](examples/Car_Tutorial.gfx).

## Why so many controls?

Is it overengineered for drawing a circle? Absolutely. It started as an
experiment to see how far I could take an editor with an AI coding assistant.
The extra controls are also the point: I want to be able to drag a point for
a quick tweak or dial in a precise value when the design calls for it.

## Build from source

Use Lazarus with Free Pascal and the Lazarus Component Library (LCL). From
this directory, run:

```sh
lazbuild gfx_creator.lpi
```