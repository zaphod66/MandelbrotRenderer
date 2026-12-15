# Mandelbrot Explorer

Scala 3 / Cats Effect 3 desktop application. Uses the JDK's Swing toolkit directly;
no native GUI dependencies. Requires JDK 17+ and sbt. Developed with JDK 21.

```bash
cd .../Mandelbrot
sbt run
```

- The Mandelbrot window starts at real [-2.5, 1] and imaginary [-1.5, 1.5], with 100 iterations.
- Hover over its image to update the separate Julia window with the selected complex parameter.
- The Mandelbrot status bar shows the coordinates under the pointer on every mouse move,
  including while dragging. The readout clears outside the image.
- Drag with the left mouse button to zoom. The rectangle retains the viewport's aspect ratio.
- **Zoom Out (2×)** doubles both coordinate spans around the current center, keeping the iteration count.
- **Back** restores the previous bounds and iteration count, up to five changes back. Zooming,
  a completed pan, edited settings, and Reset each save one entry; unchanged settings save none.
  The button is disabled when there is no previous view. Returning and then navigating starts a new history branch.
- Enable **Pan**, then hold the left mouse button and drag to move the image. A preview follows the pointer;
  the bounds update during the drag, and the new view renders when you release. Disable **Pan** to return to rectangle zoom.
- Edit bounds and iterations, then press Enter or **Render**. Valid iteration counts: 1–1,000,000.
- Coordinates are formatted to fit their text boxes, using scientific notation when needed.
  Hover over a field for its full precision value. Unedited fields retain full internal precision.
- Julia coordinates use a monospaced, 12-character format padded with trailing zeros,
  with scientific notation when needed and full precision available in the status tooltip.
- The iteration count applies to **both Mandelbrot and Julia**, including when restored with Back.
- **Reset** restores initial Mandelbrot bounds and 100 iterations.
- **Show Julia** reopens the Julia window if hidden. Closing the Mandelbrot window exits the application.
- Resize either window to render at its new resolution. Letterboxing keeps both axes at equal scale.

The fractal recurrence and pixel sampling share a `Real[A]` arithmetic interface.
Rendering defaults to `Double`. When either pixel step becomes smaller than an eight-ULP
safety margin (with a unit-scale floor), rendering automatically switches to `BigDecimal`
instead of stopping the zoom. `navigationNotice` identifies BigDecimal mode and its number
of significant digits, including while rendering. Precision starts at 50 digits and grows
with zoom depth, viewport resolution, and iteration count. Zooming out, Back, and Reset
automatically return to Double when its resolution is sufficient again.

Bounds, navigation, history, text input, and Julia parameters retain decimal values throughout;
they do not pass through Double during deep zooms. Julia inherits the Mandelbrot view's
precision, so its parameter is not rounded back to Double. Display formatting and tooltips
continue to work with decimal coordinates. Screen aspect ratios alone use Double.

BigDecimal rendering is slower. The adaptive precision includes guard digits; it is not an
interval-arithmetic proof against rounding errors in long orbits near the fractal boundary.
Black pixels mean no escape was observed within the iteration budget, rather than a proof
of set membership.

Cats Effect manages parallel CPU rendering, cancellation, and application resources.
Rendering parallelism and the shared compute pool use `max(1, availableProcessors - 2)`.
Mandelbrot and Julia share this pool, so concurrent rendering uses the same CPU budget.
Each window has its own rendering worker. CPU work yields between pixels and at most every
128 fractal iterations within a pixel, allowing timers, new requests, and cancellation to run
without waiting for a full row. Coordinate setup and image assembly also yield in small batches.
Render preparation is deferred to the worker rather than performed on Swing's event thread.
Superseded jobs are cancelled at these yield points;
generation checks prevent stale images from being displayed. Swing state and painting
remain confined to the event dispatch thread. Pointer requests are sampled every 120 ms;
resize requests are debounced by 180 ms.

```bash
sbt test
```
