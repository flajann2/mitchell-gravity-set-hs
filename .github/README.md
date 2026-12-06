# mitchell-gravity-set

## Introduction

The Mitchell Gravity Set, 5th Generation. This has a long history:

| Generation | When (approx) | Description                                | Remarks                                                               |
|------------|---------------|--------------------------------------------|-----------------------------------------------------------------------|
| First      | 1989          | 2D, Amiga, C                               | It produced "Fractal Gravity Critters".                               |
| Second     | 1992          | 2D, MFC on Windows NT, C++                 | MFC revved its framework and broke all the hard work I did on the UI. |
| Third      | 2001          | 2D, Qt Trolltech on Fedora Linux, C++      | Trolltech also revved its framework and broke the UI                  |
| Fourth     | 2015          | 3D, Qt with Data Visualization, Linux, C++ | Qt yanked its Data Visualization out of Open Source.                  |
| Fifth      | 2026          | 3D, Raylib, Haskell                        | Like Babylon 5, this one should stick. Fingers crossed!               |

- First – Created it for the first time, inspired by a fellow colleague Chris Green, graphics engineer.

- Second – Commodore had closed its doors and so I jumped on to Windows NT, which came out around the same time. MFC's later releases broke the GUI work I had already done.

- Third – in 2000, I jumped onto Linux, Fedora at the time, and had fun compiling the kernels from kernel.org. Gave me a nostalgic feel from when I wrote an OS myself for the Nova 4X machine from Data General. Anyway, I got it working, then the next rev of Trolltech's Qt broke my GUI.

  Starting to notice a pattern here?

- Fourth – In Germany at the time, and decided to do it again, especially since Qt had a Data Visualization library which I relied upon. And that helped me land a job at Luxoft / Daimler.

  Alas, Qt yanked Data Visualization from Open Source the next year, leaving my projected pinned to that version of Qt. The pattern continues.

- Fifth – Ported the work I did on the fourth from C++ to Haskell, and am relying on the RayLib framework. Still in progress as of this writing.

The parallels between this and Babylon 5 is too striking. Babylons 1-3 met with mishaps, and Babylon 4 vanished. Just like that Data Visualization library!

## Status (December 2026)

The C++ version (flajann2/mitchell-gravity-set) has been ported to Haskell, with h-raylib replacing Qt 5 DataVisualization for the 3D view and raygui replacing the Qt widgets for the config panel.

- Compute core (pure Haskell, tested): vectors, Newtonian acceleration, Eulerian integration, escape iterations, the field grid and its index/coordinate mapping, star arrangements on the five Platonic solids, and the marching-tetrahedra cube dicer.

- `renderField` finishes what the C++ `render_with_callback` started: it computes the whole 3D field of escape iterations, one z-slice per spark, in parallel.

- The viewer (`app/`) shows the stars, the centre of mass and the cube of free point masses as arrows along their velocity, with the same controls as the Qt GUI: star configurations, star selection, mass and position, FPM cube size and reset, the overall field parameters, and the simulation/centre/arrows toggles.

- The view is shaded for depth: stars are lit spheres with a soft glow, coloured by mass (red-orange when light, blue-white when heavy); arrows are coloured by speed (blue slow, red fast) and fade into the distance; and the background is a sky gradient with nebulae and faint stars that turns with the camera.

- Star masses can be negative, for one star or all of them (slider from -50000 to 50000, plus a `+/-` button to flip the sign). A negative mass repels and is drawn lavender to magenta. The centre of mass is weighted by the size of each mass, so cancelling masses can't throw it outside the stars.

- The set itself: a second window shows nested iso-surfaces of the escape-iteration field, built by marching tetrahedra (the C++ `MakeMesh` step that was never written). The innermost, solid surface wraps the points that never escape; the see-through shells outside it mark fewer and fewer iterations. Escape counts are fractional (`escapeTime`): the step in which a point crosses the escape radius is interpolated, so the surfaces come out smooth instead of terraced. The field is computed out past the escape radius around the centre of mass, where everything escapes at once, so the surfaces close on their own and are never cut off by the reference cube.

- Two ways to draw it, switched in the config window's "MGS Window" group: `Volume` (the default), a glowing see-through cloud built up from stacks of textured slices; and `Surfaces`, the nested iso-surfaces. The volume is coloured either by which star each point came closest to on its way (`By star`; it glows where the basins of different stars meet, as Jason Rampe rendered the set in Visions of Chaos) or by escape time (`By
   escape`, the default; glowing where it changes fastest).

- The escape-time colour ramp (used by Surfaces, and by Volume when colouring by escape) is editable: "Colours…" in the MGS window opens a dialogue with a live strip of the ramp, a swatch per stop and a colour picker; add or remove stops (2 to 10), and reset to the defaults. A volume shows edits live, as you pick: its slices hold escape-time data and a shader applies the ramp when drawing. Apply saves the ramp, and re-colours surfaces (their colours are in the triangles; the field is cached, so only that is redone). Applied ramps are saved to `~/.config/mitchell-gravity-set/escape-ramp.txt` and loaded at start.

- The field is computed on the graphics card by default (the "GPU" switch; "CPU" uses the Haskell code). A fragment shader runs each grid cell's trajectory, a z-slice per pass, a few slices a frame; it mirrors `escapeAndClosest` in single precision, and agreed with a double-precision reference on 99.8% of cells in testing (the rest are chaotic points where precision tips the outcome). Detail goes up to 512 per side. At 512, expect about 1.7 GB of RAM in the surface window while it prepares the volume, and about 1.6 GB of graphics memory for Volume mode's three slice stacks. A "Smoothing" slider blurs the field first (Gaussian, in grid cells), which rounds off the grid-hugging facets and specks. It follows the config window live: every change to the stars or field parameters recomputes it, drawing a coarse grid at once and refining up to the chosen detail. The "MGS Window" group sets the number of surfaces and the detail, and reopens the window if it was closed.

## Layout

| Module             | From the C++                                   |
|--------------------|------------------------------------------------|
| `MGS.Vec`          | `mgs::Vector`, `rotateToVector`                |
| `MGS.Physics`      | `compute_acceleration`, `render_single_cell`   |
| `MGS.Field`        | `Field`, `StarField`, `coords2index`           |
| `MGS.March`        | `marching_tetrahedra.h`                        |
| `MGS.Arrangements` | the `sl_make_*` Platonic-solid slots           |
| `MGS.Simulation`   | the pure half of `StarFieldGUI`                |
| `MGS.Config`       | the constants in `mgs.h`                       |
| `app/Gfx.hs`       | the only module that touches h-raylib          |
| `app/Main.hs`      | `StarConfig` and the drawing in `StarFieldGUI` |

## Building

Requires GHC 9.4 or later and cabal. h-raylib bundles raylib and raygui, but needs the X11 and OpenGL development libraries. On Arch:

``` fish
aura -S ghc cabal-install mesa libx11 libxrandr libxi libxcursor libxinerama
cabal update
cabal build
cabal test
cabal run mgs
```

`cabal run mgs` opens both windows: the config window and the MGS surface window (the same program, started as `mgs --render`).

Right-drag orbits the camera; the mouse wheel zooms. Left-click a star to select it in the Stars panel.

The library and tests were built and run with GHC 9.4.7. The viewer was written against the h-raylib 5.5.3 API but could not be compiled in the environment where it was ported, so expect the odd fix on the first `cabal build`. All h-raylib calls are confined to `app/Gfx.hs`.

## Installing

On Arch Linux, from the AUR:

``` fish
aura -A mitchell-gravity-set
```

Then run `mgs`. It opens two windows: the config window and the MGS window. On a hybrid-graphics laptop, run it on the discrete GPU with `prime-run mgs`.

From source (GHC and cabal-install):

``` fish
make          # build
make run      # build and run
make test     # tests
make install  # to ~/.local/bin
```

`make help` lists the rest, including the release and AUR targets.

## Acknowledgements

Thanks to Jason Rampe of Australia, author of [Visions of Chaos](https://softology.pro/voc.htm), who added 2D and 3D Mitchell Gravity Set fractals to it ([his 2019 post](https://softologyblog.wordpress.com/2019/02/09/mitchell-gravity-set-fractals/)). Colouring the 3D set by closest star, and showing only the edges where those basins meet, follows his rendering.
