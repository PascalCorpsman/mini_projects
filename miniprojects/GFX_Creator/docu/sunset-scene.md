# Sunset tutorial: segment types, waves, and gradients

[Manual](../Manual.md) | [Main editor](main-editor.md) | [Car tutorial](car-drawing.md)

Draw a 256 × 256 sunset over the sea. The car tutorial concentrates on
areas, mirroring, and animation; this scene uses the remaining drawing
tools instead:

| Feature | Where it appears |
|---|---|
| Linear gradient and its two axis points | Sky, sea, sail |
| Circle segments with a radial fill | Glow and sun disc |
| Wave on a circle, gradient across the stroke width | Corona |
| Waves on lines, **Fade** and **Hard** ends, phase | Horizon, swell, glitter |
| Arc segment, area between two segments, edge-distance gradient | Clouds, hull |
| Bézier segment as an area edge and as a free curve | Sail, birds |
| **Flat** and **Triangle** caps | Mast, flag |
| Object names, layer order, per-layer antialiasing | Throughout |

![Finished sunset scene with control points hidden](sunset-final.png)

Open [Sunset_Tutorial.gfx](../examples/Sunset_Tutorial.gfx) to compare your
result at any point. To place a point exactly, click empty canvas and then
edit its **X** and **Y** in the inspector. If an existing point is closer
than a few pixels, the click selects that point instead; place the new
point farther away and correct its coordinates afterwards. Colors are
written as `#RRGGBBAA`.

Two selection gestures are used again and again:

- **Segment between two points:** click the first point, **Shift**-click
  the second, right-click one of them, and choose **Segment > New Line**.
  The first point becomes **Start**, the second **End**.
- **Area from several points:** select them with **Ctrl+A** or
  **Shift**-click, right-click one of them, and choose
  **Area > New Area...**.

## 1. Sky: a linear gradient

1. Choose **File > New**. Open **Image size** with its `…` button and
   enter `256`. Click **Rename Layer** and call the layer `Sky`. Save the
   project with **File > Save as**.
2. Place four points at `(-0.5, 0.5)`, `(0.5, 0.5)`, `(0.5, -0.12)`, and
   `(-0.5, -0.12)`. The sky reaches slightly below the horizon at
   `Y = -0.10` so that the wavy waterline never leaves a gap.
3. Press **Ctrl+A**, right-click one of the points, and choose
   **Area > New Area...**. Check that the outline does not cross and click
   **Create**.
4. Open **Fill** with its `…` button and set **Fill mode** to
   **Linear gradient**. Select a stop in the list and use **Stop color...**
   to change it. Use **Add stop** and **Position (%)** for the two inner
   stops. Click **OK**.

   | Position | Color |
   |---|---|
   | 0% | `#1B1F5CFF` |
   | 45% | `#7A3B8FFF` |
   | 78% | `#F2704EFF` |
   | 100% | `#FFD27AFF` |

   ![Fill dialog with the four color stops of the sky](sunset-sky-gradient.png)

5. A new linear gradient runs from left to right. Its axis is defined by
   two extra points, listed as **Fill start** (0%) and **Fill end** (100%).
   Click the left one and set it to `(0, 0.5)`, then set the right one to
   `(0, -0.12)`. The gradient now runs from the top edge to the horizon.
   Dragging the two points works as well.

   ![The new gradient still runs left to right between its two axis points](sunset-sky-axis.png)

## 2. Sun: circles, radial fills, and a circular wave

A circle is a segment type. Its first point is the **Center** and its second
the **Radius point**. Circles are the only segments with a **Fill**.

1. Click **Add Layer** and rename the new layer to `Sun`. Place the points
   `(0, -0.07)` and `(0, 0.33)`.
2. Drag a rectangle around both points and choose **New Segment**. Open
   **Type** with its `…` button and choose **Circle**. Enter `Glow` as
   **Name** and set **Width (px)** to `0` to hide the outline.
3. Open **Fill** and choose **Radial gradient** with `#FFE9A0B0` at 0% and
   `#FFE9A000` at 100%. The gradient starts at the center and reaches its
   last color at the radius point. Fading to an alpha of `00` blends the
   glow into the sky.
4. Place a point at `(0.17, -0.07)`. Click the center, **Shift**-click the
   new point, and create a line between them. Change it to a **Circle**,
   name it `Disc`, set **Width (px)** to `0`, and fill it with a radial
   gradient:

   | Position | Color |
   |---|---|
   | 0% | `#FFFBE0FF` |
   | 60% | `#FFE066FF` |
   | 100% | `#FF9A3CFF` |

   Within a layer, circle fills are drawn in the order of creation.
   Create `Glow` before `Disc` so that the disc stays on top.

   ![Sun disc with its radial gradient; the inspector lists the fill center and radius point](sunset-disc.png)

5. Place a point at `(0, 0.2)` and create a third circle from the center
   to this point. Name it `Corona` and set **Width (px)** to `7`,
   **Wave (px)** to `5`, and **Wave cycles** to `14`. The wave runs once
   around the circle and starts at the radius point.
6. Open **Stroke** and set **Stroke mode** to **Across stroke width**. For
   a circle, 0% is the outside and 100% the inside of the stroke. Use
   `#FFC04000` at 0% and `#FFE27AE0` at 100% for a ring that fades outward.
   Leave the corona's **Fill** transparent.
7. Right-click empty canvas to clear the selection and set the layer's
   **Antialiasing** to **4x4**.

   ![Wavy corona circle with a gradient across its stroke](sunset-corona.png)

## 3. Sea: waves on lines

1. Add a layer named `Sea`. Place the points `(-0.5, -0.1)`,
   `(0.5, -0.1)`, `(0.5, -0.5)`, and `(-0.5, -0.5)`.
2. Create a line between the two upper points and name it `Horizon`. Set
   **Width (px)** to `0`, **Wave (px)** to `1.5`, and **Wave cycles** to
   `9`. Switch **Wave start** and **Wave end** to **Hard** with their `…`
   buttons.
3. Press **Ctrl+A** and create an area from the four points. Its upper
   edge is linked to `Horizon` and follows the wave, even though the
   segment itself is invisible. Give the area a linear gradient and move
   **Fill start** to `(0, -0.1)` and **Fill end** to `(0, -0.5)`:

   | Position | Color |
   |---|---|
   | 0% | `#F5A85AFF` |
   | 30% | `#B5527AFF` |
   | 100% | `#1A1F4EFF` |

4. Add six wavy lines. For each one, place its two endpoints, create the
   line, and enter the values below. The translucent stroke colors let the
   sea gradient show through.

   | Line | Endpoints | Width (px) | Stroke | Wave (px) | Cycles | Phase (deg) | Wave start / end |
   |---|---|---|---|---|---|---|---|
   | Swell | `(±0.5, -0.20)` | `1.5` | `#FFE7B070` | `2` | `8` | `0` | Hard |
   | Swell | `(±0.5, -0.31)` | `2` | `#E8C8E060` | `3.5` | `6` | `90` | Hard |
   | Swell | `(±0.5, -0.43)` | `3` | `#A8A0FF60` | `6` | `4` | `200` | Hard |
   | Glitter | `(±0.09, -0.15)` | `2` | `#FFF0A0D0` | `1.5` | `3` | `0` | Fade |
   | Glitter | `(±0.07, -0.255)` | `3` | `#FFF0A0D0` | `2.5` | `2` | `0` | Fade |
   | Glitter | `(±0.11, -0.37)` | `4` | `#FFF0A0D0` | `3.5` | `3` | `0` | Fade |

   **Fade** lets the wave grow from and return to the endpoints, which
   suits the short reflections. **Hard** keeps the full amplitude up to
   the endpoint, so the swell continues to the image edge. **Phase (deg)**
   shifts crests and troughs; different phases keep the three swell lines
   from looking stacked.
5. Clear the selection and set **Antialiasing** to **2x2**.

   ![Sea with a wavy horizon and three swell lines; the selected line uses hard wave ends](sunset-waves.png)

## 4. Clouds: an arc, two edges, and an edge-distance gradient

Two segments that share both endpoints can enclose an area if at least
one of them is curved.

1. Add a layer named `Clouds`. Place the points `(-0.44, 0.25)` and
   `(-0.12, 0.25)`, create a line between them, and set its
   **Width (px)** to `0`. This is the flat underside.
2. Select the two points again and choose **Segment > New Line** once
   more. Set the width of this second segment to `0`, open **Type**, and
   choose **Arc**. Click empty canvas above the middle of the line to
   place the control point. The arc passes through it.
3. With the arc still selected, set **Wave (px)** to `5`,
   **Wave cycles** to `4`, and **Phase (deg)** to `90`. The waves on the
   arc form the puffs of the cloud. Then click the control point and set
   it to `(-0.28, 0.33)`.
4. Select the two endpoints, right-click one of them, and choose
   **Area > New Area...**. The dialog offers the two segments as
   **First edge** and **Return edge**. Click **Create**.

   ![New Area dialog listing the line and the arc as the two edges](sunset-cloud-edges.png)

5. Open **Fill** and choose **Edge-distance gradient** with `#F0808AB0`
   at 0% and `#FFF3E6F0` at 100%. The first color lies on the outline.
   **Edge width (px)** is the distance from the outline at which the last
   color is reached; set it to `10`.

   ![Cloud filled with an edge-distance gradient and an edge width of ten pixels](sunset-cloud.png)

6. Build the second cloud the same way from `(0.16, 0.34)` to
   `(0.42, 0.34)` with the control point at `(0.29, 0.40)`. Use
   **Wave (px)** `4`, **Wave cycles** `3`, and **Phase (deg)** `90`. To
   reuse the colors, click **Copy gradient** in the first cloud's fill
   dialog and **Paste gradient** in the second one.
7. Clear the selection and set **Antialiasing** to **4x4**.

## 5. Boat and birds: caps and Bézier curves

1. Add a layer named `Details`.
2. **Hull:** build it like a cloud. Use a line from `(0.17, -0.245)` to
   `(0.35, -0.245)` and an arc between the same points with its control
   point at `(0.26, -0.29)`, both with a width of `0`. Create the area
   from the two edges and set its **Fill** to solid `#3A2038FF`.
3. **Mast:** place `(0.25, -0.245)` and `(0.25, -0.03)` and create a line
   from the lower to the upper point. Name it `Mast`, set
   **Width (px)** to `2` and **Stroke** to `#2A1830FF`. Set **Start cap**
   to **Flat** so that the foot ends exactly on the deck instead of
   extending by half the stroke width.
4. **Sail edge:** place `(0.262, -0.05)` and `(0.345, -0.225)` and create
   a line from the upper to the lower point. Open **Type** and choose
   **Bézier**, then click twice to place the two control points: first
   near `(0.32, -0.08)`, then near `(0.36, -0.16)`. **Control 1** sets the
   direction in which the curve leaves the start, **Control 2** the
   direction in which it reaches the end. Name the segment `Leech`, set
   **Width (px)** to `1` and **Stroke** to `#FFF6E0FF`.

   ![Bézier sail edge with its two control points and guide lines](sunset-bezier.png)

5. **Sail:** place a point at `(0.262, -0.225)`. Select the three sail
   corners and create an area. The edge between the upper and the outer
   corner is linked to `Leech`, so the sail bulges with the curve. Fill it
   with a linear gradient from `#FFF6E0FF` to `#F6B37AFF`; the default
   left-to-right axis fits.
6. **Flag:** place a point at `(0.21, -0.022)` and create a line from the
   mast top to it. Name it `Flag`, set **Width (px)** to `5` and
   **Stroke** to `#E8413AFF`. Set **Start cap** to **Flat** and
   **End cap** to **Triangle**: the wide stroke becomes a pennant.

   ![Flag made from one wide line with a flat start cap and a triangular end cap](sunset-flag.png)

7. **Birds:** a Bézier curve whose control points are crossed forms a `V`.
   Create a line, convert it to a **Bézier**, and place **Control 1**
   below the end and **Control 2** below the start. Set **Width (px)** to
   `1.5` and **Stroke** to `#2A1830FF`.

   | Segment | Start | End | Control 1 | Control 2 |
   |---|---|---|---|---|
   | `Bird 1` | `(-0.325, 0.12)` | `(-0.235, 0.12)` | `(-0.258, 0.06)` | `(-0.304, 0.06)` |
   | `Bird 2` | `(-0.21, 0.17)` | `(-0.15, 0.17)` | `(-0.166, 0.13)` | `(-0.195, 0.13)` |

8. Clear the selection and set **Antialiasing** to **4x4**. Turn
   **Show control points** off to inspect the result, then save. Use
   **File > Export** to write the image as a PNG.

## Things to try

- Change **Gradient offset (%)** of a cloud: `50` reverses the gradient,
  `100` shows the original again. The same row exists for every gradient
  fill, and **Stroke gradient offset (%)** does the same for the corona.
- Drag the radius point of `Corona`. Its distance from the center sets
  the radius, and its direction sets where the wave starts.
- Select the sky and drag **Fill end** to tilt the gradient.
- Open **Tools > Animation Editor** and animate `Sea.Horizon.WavePhase`
  or `Sun.Corona.StrokeGradientOffset`. Named objects give readable
  targets like these, and the targets follow a later rename. The
  [car tutorial](car-animation.md) shows the animation workflow.
