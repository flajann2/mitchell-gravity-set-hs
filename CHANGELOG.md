# Changelog for mitchell-gravity-set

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
