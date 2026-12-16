# Changelog for mitchell-gravity-set

## 0.2.2.3 – 2026-12-16

- Preparations for Flathub release

## 0.2.2.2 – 2026-12-08

- An app icon: a slice through the tetrahedral set, coloured by closest star (`packaging/icons/`, 16 to 512 pixels, rendered by `packaging/icons/RenderIcon.hs`). The desktop entry uses it, the AUR package and `make install` (new `make install-desktop`) install it with the menu entry, and every window sets it as its own icon.

## 0.2.2.0 – 2026-12-08

- Save and load the whole state as YAML (Save state / Load state in the config window, Ctrl+S / Ctrl+O, or `mgs FILE`): stars, field, settings, both windows' cameras, and the MGS window's zoom regions, zoom box, colours and 2D slice. New library module `MGS.State`; the config window now sends the MGS window `ToRenderer` messages (jobs, and requests to save or take on a view). New dependencies: aeson, bytestring, text and yaml in the library, time in mgs.
- The saved state includes the slice window's own zoom, pan and colouring (`slice-window` in the YAML). The slice window keeps them in a small file in the temporary folder for the MGS window to read when saving, and a loaded state sends them back with the slice.

## 0.2.1.0 – 2026-12-07

- Turn and size the zoom box and the 2D slice: Ctrl with the mouse turns, Ctrl with the wheel or a middle drag sizes (add Shift for the slice). Turned zoom regions are computed by turning the stars into the region's frame, so the field stays an axis-aligned grid; surfaces and volumes are drawn turned back. New library module `MGS.Rotation`.
- Deep zoom in the MGS window, in Volume and Surfaces mode: left-click the set to place a zoom box, Z to recompute the field inside it at full detail; zooms stack (X out, R back to the whole set), with x2 to x16 per step. Geometry is drawn relative to the zoom region, the clipping planes follow the camera, and fields too fine for single precision are computed on the CPU in double precision.
- 2D slices (P): a plane at any angle, facing the camera, computed at full pixel resolution from the gravity in a third window (`mgs --slice`), which zooms and pans on its own. Computed on the GPU (the field shader's physics, shared) while single precision holds, else on the CPU in double. New library module `MGS.Slice`.

## 0.2.0.0 – 2026-12-05

First public release, on the AUR.

- The set itself, in its own window that follows the config window live: a glowing volume (the default) or nested iso-surfaces (marching tetrahedra), with progressive refinement up to 512 cells per side (surfaces up to 256).
- The escape field is computed on the GPU (a fragment shader per z-slice band), with a CPU fallback; fractional escape times; closest-star basins, after Jason Rampe's Visions of Chaos renders.
- Colour by escape time (default) or by closest star; an editable, saved escape-time colour ramp with live preview; brightness with tone mapping; Gaussian smoothing; toggles for the reference cube and the stars.
- The star view: lit, glowing stars coloured by mass (negative masses allowed), speed-coloured arrows with depth fade, a sky that turns with the camera, click to select a star, logarithmic sliders.
- Memory and responsiveness work: packed, streamed surfaces and slices, a float accumulation buffer, no thunk build-up.

## Earlier

- Port the compute core and the interactive star-field view from the C++/Qt version; h-raylib and raygui replace Qt.
- Switch from Stack (lts-16.14 with gi-gtk) to a plain cabal file.
