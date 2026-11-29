# GFX Creator

GFX Creator is a parametric 2D editor for making game textures and sprites.
Instead of painting individual pixels, you build an image from editable
geometry and render it at the size you need.

I started it because I kept writing one-off graphics generators for
[Config TD](https://github.com/PascalCorpsman/ConfigTD).
[PixelEditor](../PixelEditor/Readme.md) is handy for pixel art, but when I want
to move a curve, change a gradient, or render the same shape at a different
size, I'd rather edit the geometry than redraw the pixels.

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

## Animation and automation

**Tools > Animation Editor** opens an early prototype. It can save keyframe
drafts in the project, preview a full rotation, and export that rotation as a
PNG sprite sheet. The keyframe values do not drive the rendered frames yet.
MCP control is planned but not implemented.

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