# Mitchell Gravity Set, 5th Generation

[![](https://github.com/flajann2/mitchell-gravity-set-hs/actions/workflows/ci.yml/badge.svg)](https://github.com/flajann2/mitchell-gravity-set-hs/actions/workflows/ci.yml) [![](https://img.shields.io/hackage/v/mitchell-gravity-set.svg)](https://hackage.haskell.org/package/mitchell-gravity-set) [![](https://img.shields.io/aur/version/mitchell-gravity-set.svg)](https://aur.archlinux.org/packages/mitchell-gravity-set) [![](https://img.shields.io/badge/license-MIT-blue.svg)](https://github.com/flajann2/mitchell-gravity-set-hs/blob/master/LICENSE)

## What does this do?

![](/docs/images/mgs-01.png) ![](/docs/images/mgs-02.png) ![](/docs/images/mgs-03.png)

## Introduction

The Mitchell Gravity Set, 5th Generation. This has a long history:

| Generation | When (approx) | Description | Remarks |
|----|----|----|----|
| First | 1989 | 2D, Amiga, C | It produced "Fractal Gravity Critters". |
| Second | 1992 | 2D, MFC on Windows NT, C++ | MFC revved its framework and broke all the hard work I did on the UI. |
| Third | 2001 | 2D, Qt Trolltech on Fedora Linux, C++ | Trolltech also revved its framework and broke the UI |
| Fourth | 2015 | 3D, Qt with Data Visualization, Linux, C++ | Qt yanked its Data Visualization out of Open Source. |
| Fifth | 2026 | 3D, Raylib, Haskell | Like Babylon 5, this one should stick. Fingers crossed! |

- Zeroth – did a Gravity Well Simulator back when I was 15 On the Apple II A long time ago, after having mastered Calculus 2 years before, and also having re-invented Euler Integration, as well as the vector math. Doing vectors and numerical methods on the Apple II in AppleSoft BASIC? Yes, I was insane! No fractals back then.

  I think Mandelbrot around that time or a little later was still developing the understanding of Fractals amidst crude raster printer printouts on paper. He later published an article in 1980. And it had nothing to do with gravitation.

- First – Created it for the first time, inspired by a fellow colleague Chris Green, graphics engineer at Commodore Amiga.

- Second – Commodore had closed its doors and so I jumped on to Windows NT, which came out around the same time. MFC's later releases broke the GUI work I had already done.

- Third – in 2000, I jumped onto Linux, Fedora at the time, and had fun compiling the kernels from kernel.org. Gave me a nostalgic feel from when I wrote an OS myself for the Nova 4X machine from Data General. Anyway, I got it working, then the next rev of Trolltech's Qt broke my GUI.

  Starting to notice a pattern here?

- Fourth – In Germany at the time, and decided to do it again, especially since Qt had a Data Visualization library which I relied upon. And that helped me land a job at Luxoft / Daimler.

  Alas, Qt yanked Data Visualization from Open Source the next year, leaving my projected pinned to that version of Qt. The pattern continues.

- Fifth – Ported the work I did on the fourth from C++ to Haskell, and am relying on the RayLib framework. Still in progress as of this writing.

The parallels between this and Babylon 5 is too striking. Babylons 1-3 met with mishaps, and Babylon 4 vanished. Just like that Data Visualization library!

## What it is

Put a few stars in space. Release a particle at rest at some point near them and let Newtonian gravity move it, one small time step after another. Most particles fall in, sling around the stars, and either stay bound or are flung out past an *escape radius*. Count how many steps each one takes to escape, for every starting point in a 3D grid: that field of escape times is the Mitchell Gravity Set. Its boundaries are fractal, as chaotic as the slingshots that make them.

Each step is the semi-implicit Euler method. For a particle at position $`\mathbf{p}`$ with velocity $`\mathbf{v}`$, among stars of mass $`m_i`$ at $`\mathbf{s}_i`$:

``` math
\mathbf{a} = \sum_i \frac{-G\, m_i\, (\mathbf{p} - \mathbf{s}_i)}{|\mathbf{p} - \mathbf{s}_i|^3}, \qquad
     \mathbf{v} \leftarrow \mathbf{v} + \Delta t\, \mathbf{a}, \qquad
     \mathbf{p} \leftarrow \mathbf{p} + \Delta t\, \mathbf{v}
```

The cube in the denominator is not a mistake: the numerator is a vector of length $`r`$, so one power of $`r`$ only turns it into a unit vector, and what is left falls off as the inverse square.

Two more things are recorded for each starting point:

- *Fractional escape time.* When the particle crosses the escape radius during step $`n`$, the code interpolates where in that step it crossed, from its distance before and after, giving a value between $`n - 1`$ and $`n`$. Neighbouring points then get neighbouring values, and the set's shapes come out smooth instead of terraced. Points that never escape score the iteration limit; points that start outside the radius score 0.
- *Closest star.* Which star the particle passed closest to on its way. That splits space into one basin per star, and the borders between basins are as fractal as the escape times.

Stars can have negative mass, which repels.

## Installing

On Arch Linux, from the AUR:

```
aura -A mitchell-gravity-set
```

Then run `mgs`. It opens two windows: the config window and the MGS window.

On a laptop with hybrid graphics (an Intel chip plus an NVIDIA card), programs run on the Intel chip unless told otherwise. The set is computed on the graphics card, so run it on the NVIDIA one:

```
aura -S nvidia-prime
prime-run mgs
```

The terminal shows raylib's `INFO: GL: Renderer:` line at start-up, naming the card in use.

On any Linux, from [Hackage](https://hackage.haskell.org/package/mitchell-gravity-set), with GHC and cabal-install and the X11 and OpenGL development libraries (listed under Building from source):

```
cabal update
cabal install mitchell-gravity-set
```

This puts `mgs` in `~/.cabal/bin` (or `~/.local/bin`, depending on your cabal setup); make sure that is on your `PATH`. h-raylib caps template-haskell below the version GHC 9.14 ships with, so on GHC 9.14 or later add `--allow-newer=h-raylib:template-haskell`. From a clone of this repository, `make install-hackage` does all this.

The library alone (the pure compute core, the `MGS.*` modules) can be used from your own Haskell code: add `mitchell-gravity-set` to your `build-depends`.

## Building from source

GHC 9.4 or later and cabal-install. h-raylib bundles raylib and raygui, but needs the X11 and OpenGL development libraries. On Arch:

```
aura -S ghc cabal-install mesa libx11 libxrandr libxi libxcursor libxinerama libxext
cabal update
make          # build
make test     # run the tests
make run      # build and run (make run-gpu: the same under prime-run)
make install  # copy mgs to ~/.local/bin, with a menu entry and icon
```

`make install` also puts the menu entry and the icon (eight sizes, 16 to 512 pixels) under `~/.local/share`, so app launchers list Mitchell Gravity Set; `make install-desktop` does just that part, and `make uninstall` takes all of it away again. The AUR package installs the same under `/usr/share`. The windows show the icon too, for taskbars and window switchers that use the window's own icon.

`make help` lists every target, including the release and AUR ones.

## Using it

### The windows

The **config window** holds the controls and a live 3D view of the stars, with a cube of free point masses (FPMs) drawn as arrows that move under the stars' gravity. The **MGS window** draws the set itself, recomputed whenever the stars or field parameters change. It is the same program, started as `mgs --render`; it closes when the config window closes, and "Open MGS Window" brings it back. A third window, the **slice window** (`mgs --slice`), opens when you take a 2D slice in the MGS window.

In both 3D views, **right-drag** orbits the camera and the **mouse wheel** zooms.

### The config window

- **Star Configs**: put stars on the vertices of one of the five Platonic solids (Tetrahedron 4, Octahedron 6, Cube 8, Dodecahedron 20, Icosahedron 12).

- **Stars**: `<` and `>` step through "All stars" and each star in turn; or **left-click a star** in the 3D view to select it. **Mass** runs from -50000 to 50000 (negative repels); `+/-` flips the sign exactly. With one star selected, **X/Y/Z pos** move it within the

  +-100 world cube. With "All stars", the mass applies to every star.

- **Free Point Mass**: the size of the FPM cube (4 to 16 per side) and a button to put the arrows back where they started.

- **Overall**: the field parameters, shared by the arrows and the set.

  - *Grav Const* (0.0005 to 0.1, logarithmic slider).
  - *delta T*, the time step (0.005 to 10, logarithmic). Larger steps make the integration coarser, and that coarseness is where much of the set's structure comes from; see *Getting good pictures*.
  - *Iter Limit* (10 to 2000): steps before a point counts as never escaping.
  - *Escape Radius* (10 to 1000), measured from the centre of mass.
  - *Simulation Speed*: arrow steps per frame (1 to 20).

- **Simulation**, **Center**, **Arrows**: pause or run the arrows, and show or hide the centre of mass (green) and the arrows.

- **MGS Window**:

  - *Volume* or *Surfaces*: how the set is drawn (below).
  - *By escape* or *By star*: what colours the volume.
  - *GPU* or *CPU*: where the field is computed.
  - *Surfaces* (1 to 8): how many nested shells, in Surfaces mode only.
  - *Detail* (16 to 512 cells per side): the final grid. Surfaces mode stops at 256.
  - *Smoothing* (0 to 3 cells): blurs the field before drawing. It rounds off grid-aligned facets and lone specks, at the cost of detail finer than the blur.

In the 3D view, stars are coloured by mass: red-orange when light, through white, to blue-white when heavy; negative masses are lavender to magenta; the selected star is gold. Arrows are coloured by speed, blue when slow to red when fast, and fade with distance.

### The MGS window

- **Volume** (the default) draws the set as a glowing, see-through cloud. It glows where the field changes fastest, so the set's boundaries show as luminous sheets you can see through.
  - *By escape* (the default): coloured by escape time, through the escape-time ramp, from quick escapes to never escaping.
  - *By star*: coloured by which star each point came closest to, glowing where the basins of different stars meet. This is how Jason Rampe rendered the set in Visions of Chaos. Each star is drawn in its basin's colour.
- **Surfaces** draws nested shells at several escape times: the innermost, solid shell wraps the points that never escape (the set itself), and see-through shells outside it mark quicker and quicker escapes, coloured from the ramp.

Every change starts with a quick coarse version and sharpens up to the chosen detail. The status line, top left, shows the grid, what is being drawn and whether it is still refining; the third line shows the frame time and what the window is busy with.

Buttons, top right:

- **Hide box** (key `C`): the +-100 reference cube, or when zoomed in, the outline of the region being computed. The set itself reaches out to the escape radius, past the cube.
- **Hide stars** (key `S`): the stars and their glow, for the set alone on black.
- **Colours…**: the escape-time colour ramp (below).
- **Brightness** (x0.25 to x8): instant. In Volume mode it sets the exposure, easing bright areas towards white rather than clipping; in Surfaces mode it scales the surface colours, with a soft roll-off.

### Zooming into the set

Zooming recomputes the field inside a smaller region at the full detail, so each zoom shows finer structure than the last, as with the Mandelbrot set. This works in Volume and Surfaces mode alike. (The mouse wheel only moves the camera closer; it shows no new detail.)

- **Left-click the set** to place the zoom box (yellow) where the mouse ray meets it: on the solid shell in Surfaces mode, on the brightest boundary along the ray in Volume mode (the first basin boundary when colouring by star). Click again to move it. It needs the finished final pass of the current region; while that is still computing, the status area says so.
- **Zoom in** (key `Z`) computes the region inside the box and glides the camera in. With no box placed, it zooms on the centre of the current region.
- **Smaller** / **Larger** (keys `[` and `]`) halve or double the box size, and so the magnification of the next zoom (x4 to start).
- **Ctrl + mouse movement** turns the zoom box: moving across the screen turns it about the camera's up direction, up and down about its right, as if dragging its near side. The zoom then goes into the turned region, so you can line a cut up with the structure. Ticks from the box's centre show its axes.
- **Ctrl + wheel** or **Ctrl + middle-drag** sizes the box smoothly (wheel up or dragging up makes it bigger). The camera stays still while Ctrl is held.
- **Zoom out** (key `X`) goes back one zoom; **Whole set** (key `R`) goes back to the start.

Zooms stack, and the status line shows the total magnification. Changing the stars or field parameters keeps the zoom, so you can raise the iteration limit while zoomed in, which deep zooms often need (as with the Mandelbrot set).

The graphics card computes in single precision, which can no longer tell neighbouring grid points apart once a cell is smaller than about 1/250,000 of the distance from the origin (a few thousand times magnification near the stars). Beyond that, the field is computed on the CPU in double precision; the status line says so. It is correct but much slower, so a lower detail helps there.

### 2D slices

**2D slice** (key `P`) takes a flat cut through the set and shows it in the slice window. The plane faces the camera, so orbit to the angle you want first. It passes through the zoom box if one is placed (and is the box's size), or else through the centre of the current region (and is that region's size). The MGS window outlines the last slice in cyan. Press `P` again to take another; the slice window shows the new one.

**Ctrl + Shift** with the mouse turns the slice, and with the wheel or a middle drag sizes it, the same way as the zoom box; the slice window follows as you go. With no zoom box placed, Ctrl alone does it.

The slice is computed straight from the gravity at the slice window's own pixel resolution, not sampled from the 3D grid, so it is as sharp as the window and can be explored on its own. It is computed on the graphics card while single precision can tell its pixels apart, and deeper than that on the CPU in double precision; the second line of the window says which.

- **Mouse wheel**: zoom in or out about the mouse.
- **Left-drag**: pan.
- `=` / `-`: zoom in or out about the centre.
- `R`: back to the slice as it was taken.
- `M`: colour by escape time (the same ramp as the volume) or by closest star.

It too starts coarse and sharpens: at 1/4 and then full resolution on the graphics card, at 1/8, 1/4, 1/2 and full on the CPU. When the stars, field parameters or colours change, an open slice is recomputed with them, keeping any zoom made in the slice window.

### The colour ramp

"Colours…" opens a dialogue for the escape-time ramp: a strip showing it from quick escape (left) to never escapes (right), a swatch per colour stop, and a colour picker for the selected stop.

- Click a swatch to select it, then pick its colour.
- *Add stop* inserts one after the selected stop, halfway in colour to the next; *Remove stop* deletes the selected one (2 to 10 stops).
- *Reset* puts the default ramp back in the dialogue.
- *Apply* keeps the ramp, saves it, and in Surfaces mode re-colours the surfaces. The X closes the dialogue; closing without Apply goes back to the ramp you had.

In Volume mode, By escape, edits show on the volume as you make them. The ramp is saved to `~/.config/mitchell-gravity-set/escape-ramp.txt` and loaded at start; delete that file to go back to the defaults.

### Saving and loading the state

**Save state** (top left of the config window, or `Ctrl+S` there) saves everything to a YAML file: the stars and field, the simulation and render settings, the config window's camera, and, when the MGS window is open, its camera, zoom regions (with their turns), zoom box, brightness, toggles, colour ramp and 2D slice, and, when the slice window is open, where you have zoomed and panned to in it and its colouring. **Load state** (`Ctrl+O`) brings it all back, opening the MGS window (and the slice window) if need be, and recomputes the zoomed field.

The dialogue lists the states in `~/.local/share/mitchell-gravity-set/states/`; click one to fill in its name. A bare name is saved there (`.yaml` is added if it has no extension); a name with a slash is a path, with `~` for your home. Click the name box to type in it, and again (or Enter) to stop.

To start from a saved state:

```
mgs ~/.local/share/mitchell-gravity-set/states/my-favourite.yaml
```

The files are meant to be read and edited by hand: vectors are `[x, y, z]`, angles are in radians, colours are red, green and blue from 0 to 1, and a zoom region's `axes` are where its x, y and z axes point (they are squared up again when loaded). Anything left out of `mgs-window` takes its default. A note at the bottom of the 3D view says whether a save or load worked, and why not if not.

### Getting good pictures

- The defaults (delta T 1.0, 300 iterations, escape radius 200) show the set straight away. At small time steps (0.1 and below) almost nothing released at rest ever escapes, and there is little to see.
- Start at a detail of 64 to 128 while exploring, then raise it for a final look.
- Volume, By star, is the most striking view; By escape shows the layering of escape times.
- Hide the stars and the cube (`S`, `C`) for the set alone on black.
- Try negative masses, and moving single stars off their solid.

### Performance and memory

- The field is computed on the graphics card, which takes seconds where the CPU took about a minute at 256 per side. If the shader won't compile on your driver, the MGS window says so in the terminal and falls back to the CPU.
- Detail costs grow with the cube of the grid. At 512 per side (134 million cells), expect about 1.6 GB of graphics memory in Volume mode and a couple of GB of RAM while a pass is prepared. On a 4 GB graphics card, 384 is comfortable and 512 tight.
- Many surfaces at a high detail can mean tens of millions of triangles; fewer surfaces, or Volume mode, cost far less.
- While you drag the camera, the volume draws every few slices and background work pauses, so dragging stays smooth.

## How it works

- The compute core is pure Haskell (`src/`), with tests: vectors, Newtonian acceleration, the Euler step, escape times and closest stars, the field grid, Gaussian smoothing, star arrangements, and marching tetrahedra.
- The field can also be computed by a fragment shader (`app/GpuField.hs`) that mirrors `escapeAndClosest` in single precision: each pixel of a render texture is one grid cell of a z-slice, computed in bands of rows a few at a time per frame and read back. It agreed with a double-precision reference on 99.8% of cells in testing; the rest are chaotic points where the precision tips the outcome.
- The MGS window runs three threads: a reader taking jobs from the config window's pipe (newest wins), a worker that builds each pass (coarse to fine, killed and restarted when a newer job comes), and the drawing thread, which also runs the GPU work and uploads results a few milliseconds' worth per frame.
- Volume mode draws three stacks of textured slices, one across each axis, using the stack most nearly facing the camera. Slices are added up in a half-float buffer (an 8-bit screen would round away the faint glow of fine grids) and put on screen with exposure and tone mapping. Escape-time slices hold data, not colours, and a shader applies the ramp as they are drawn, so palette changes need no recomputation.
- Surfaces are packed per grid layer straight into the GPU's vertex format, and handed over one surface at a time to keep memory down.

| Module | What it does |
|----|----|
| `MGS.Vec` | 3D vectors, ray-sphere intersection |
| `MGS.Physics` | stars, gravity, the Euler step, escape time, closest star |
| `MGS.Field` | the field grid, `renderField`, `smoothField` |
| `MGS.March` | marching tetrahedra, iso-surfaces |
| `MGS.Surface` | render jobs, surface levels, refinement passes |
| `MGS.Arrangements` | stars on the Platonic solids |
| `MGS.Simulation` | the star view's state, the arrows, star picking |
| `MGS.Rotation` | rotations for the turned zoom box and slice |
| `MGS.Slice` | 2D slices through the set |
| `MGS.State` | saving and loading the whole state as YAML |
| `MGS.Config` | constants |
| `app/Main.hs` | the config window |
| `app/SurfaceView.hs` | the MGS window |
| `app/GpuField.hs` | the field on the GPU |
| `app/Gfx.hs` | everything that touches h-raylib |
| `app/Palette.hs` | colours and ramps |
| `app/SliceView.hs` | the slice window |

See `ChangeLog.org` for what changed in each release.

## Acknowledgements

Thanks to Jason Rampe of Australia, author of [Visions of Chaos](https://softology.pro/voc.htm), who added 2D and 3D Mitchell Gravity Set fractals to it ([his 2019 post](https://softologyblog.wordpress.com/2019/02/09/mitchell-gravity-set-fractals/)). Colouring the 3D set by closest star, and showing only the edges where those basins meet, follows his rendering.
