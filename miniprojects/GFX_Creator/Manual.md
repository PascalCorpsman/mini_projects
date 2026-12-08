# GFX Creator Manual

GFX Creator builds small raster graphics from editable points, strokes, and filled
areas. Draw on layers in the main editor, then use the Animation Editor to vary
properties over time and export a sprite sheet. Save the editable project as a
`.gfx` file; export an image when you need pixels for another application.

By default, GFX Creator opens with the Arrow demo. To start with one empty
layer instead, run `./gfx_creator -clear` on Linux or `gfx_creator.exe -clear`
on Windows.

![Main editor showing the tutorial car, with the inspector on the left, the canvas in the center, and layers on the right](docu/main-editor.png)

## Chapters

| Chapter | What you will learn |
|---|---|
| [Main editor](docu/main-editor.md) | Find your way around, make your first line and area, and save or export a drawing. |
| [Animation Editor](docu/animation-editor.md) | Find targets, enter keyframes, preview playback, and export a sheet. |
| [Car tutorial, part 1: Draw the car](docu/car-drawing.md) | Generate and trim the body, duplicate the axles, mirror the windows, and add lights. |
| [Car tutorial, part 2: Animate the car](docu/car-animation.md) | Make four directional loops with moving treads and check the result. |
| [Sunset tutorial](docu/sunset-scene.md) | Use circles, arcs, Bézier curves, waves, caps, and linear, radial, and edge-distance gradients. |
| [VS Code integration](VS_Code_Integration/README.md) | Connect Copilot to GFX Creator using MCP and the bundled agent skill. |

Open the finished [Car_Tutorial.gfx](examples/Car_Tutorial.gfx) or
[Sunset_Tutorial.gfx](examples/Sunset_Tutorial.gfx) with **File >
Load**, or drop the file onto the main window. The application opens one project
at a time and asks before discarding unsaved changes. Use **File > Save as** to
experiment without overwriting an example.
