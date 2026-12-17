# Task: add base-color / color-mode support to the horogram renderer

You are working in the ERV library repo on branch `meru-explorations` (current
checkout referenced from this prompt: `919c318`). `erv-web` is the main
ClojureScript consumer of `erv.horogram.v1.core`.

## Context

The Meru catalog in `erv-web` is adding two horogram color modes:

1. A default mode where interval colors follow a caller-supplied ordered MOS
   L/s pattern per ring. The actual interval sizes of the displayed scales may
   change, but each interval position should keep the color associated with its
   L/s role.
2. An optional "fun colors" mode that keeps the existing interval-size-based
   coloring.

The app also has transient per-cell highlighting for active MIDI notes. That
highlighting uses custom cell colors and clears them when notes stop. The
highlight must be an overlay: removing it must restore the base color, not the
library's default size-based color.

## Current limitations in `erv.horogram.v1.core`

Relevant file: `src/erv/horogram/v1/core.cljc`.

- The default `add-interval-colors` assigns palette colors by distinct interval
  size, and the palette is private.
- `draw-horogram` does not expose a way to provide initial/base colors. The
  returned state supports `:cell-colors`, and the public `set-cell-color`
  can set one cell at a time.
- The app currently works around this by writing base colors into internal
  `:rings`/`:intervals-data` state. This is fragile:
  - `draw-horogram` updates reset internal state, so base colors must be
    reapplied.
  - MIDI note highlighting uses `set-cell-color` to set an override and then
    passes `nil` to clear it. If the base scheme is stored in that same override
    channel, clearing the highlight erases the base colors.
  - Setting many cells one by one triggers many redraws.

## Requested change

Design and implement a public, consumer-facing way to supply base/custom colors
that composes correctly with transient per-cell highlights.

Requirements:

- The caller can provide a base color scheme for all cells (a complete map or a
  callback) when calling `draw-horogram`.
- Clearing a per-cell highlight restores the base color.
- Existing default interval-size coloring remains the default, and existing
  consumers keep working.
- Provide a bulk way to apply initial/base colors so consumers do not need one
  redraw per cell.
- Expose any palette or color-assignment helper consumers need to construct a
  base scheme with the same colors as the default.
- Define behavior when an existing sketch is updated with new scales and/or new
  base colors.
- Document precedence between base colors, default interval-size colors, and
  transient per-cell highlight overrides.

Possible API shapes (not prescriptive; choose what fits the library):

- an option on `draw-horogram`, for example `:base-cell-colors` or
  `:color-scheme`;
- per-scale/per-interval color data;
- a public bulk `set-cell-colors` in addition to `set-cell-color`.

Add tests covering initial base colors, highlight overlay/clear behavior,
changing scales, and the existing default interval-size mode.

## Deliverable

Return the proposed API, implementation changes, and tests in the ERV repo.
Do not modify `erv-web`; the app will integrate after the library API is
available.

The app-side workaround currently lives in
`erv-web/src/wilson_tunings/meru_catalog/core.cljs` in
`apply-ls-pattern-colors!` and `draw-horogram-canvas!`.
