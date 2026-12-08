-- | The MGS surface window: the Mitchell Gravity Set itself, drawn as
-- nested iso-surfaces of the escape-iteration field.
--
-- It runs as a second process (@mgs --render@), because raylib allows
-- one window per process. The config window writes a 'RenderJob' line
-- to our stdin whenever the stars or field parameters change. Three
-- threads share the work:
--
--   * a reader keeps only the newest job;
--   * a worker computes the field and surfaces for it, coarse grids
--     first, and is killed and restarted the moment a newer job comes;
--   * the main (GL) thread uploads each surface as it comes, swaps a
--     pass onto the screen once all its surfaces are up, and draws.
--
-- Zooming: a left click on the set places a zoom box where the mouse
-- ray meets it; Z recomputes the field inside that box alone, at the
-- full grid detail, so each zoom shows finer structure, as with the
-- Mandelbrot set. Zooms stack (X backs out one, R goes back to the
-- whole set). Geometry is stored relative to the centre of the box it
-- was computed for, and the camera orbits a centre in the world, so
-- single-precision floats on the GPU keep their detail deep in.
--
-- Holding Ctrl turns the zoom box as the mouse moves, and Ctrl with the
-- wheel (or a middle drag) sizes it; with Shift as well, the same go to
-- the 2D slice. A turned region is computed by turning the stars the
-- other way about its centre (gravity doesn't care which way is up),
-- so the field is still an axis-aligned grid, and its geometry is drawn
-- turned back.
--
-- P takes a 2D slice: the plane facing the camera, through the zoom box
-- (or the centre), computed at full pixel resolution in a third window
-- ('SliceView', @mgs --slice@), which can be zoomed further on its own.
--
-- When the config window closes, our stdin closes and we exit too. A
-- watchdog thread backs that up: if the config process goes away (our
-- parent changes) or a normal exit stalls, it ends the process outright.
module SurfaceView (surfaceMain) where

import Control.Concurrent
  ( MVar
  , ThreadId
  , forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , threadDelay
  , takeMVar
  , tryPutMVar
  , tryTakeMVar
  )
import Control.DeepSeq (force)
import Control.Exception (IOException, catch, evaluate, try)
import Control.Parallel.Strategies (parList, rseq, withStrategy)
import Control.Monad (forM_, void, when)
import Data.IORef
import Data.List (maximumBy, sortOn)
import Data.Ord (comparing)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Bits (shiftL, (.|.))
import Data.Word (Word32)
import GHC.Clock (getMonotonicTime)
import GHC.Float (castFloatToWord32)
import System.Directory (XdgDirectory (XdgConfig), createDirectoryIfMissing, getTemporaryDirectory, getXdgDirectory, removeFile, renameFile)
import System.Exit (ExitCode (ExitSuccess), exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.Environment (getExecutablePath)
import System.IO (BufferMode (LineBuffering), Handle, hClose, hFlush, hIsEOF, hPutStrLn, hSetBuffering, stdin)
import System.Process (CreateProcess (close_fds, std_in), StdStream (CreatePipe), createProcess, proc, waitForProcess)
import System.Posix.Process (exitImmediately, getParentProcessID, getProcessID)
import Text.Read (readMaybe)
import Text.Printf (printf)

import Gfx
import GpuField
import MGS.Config
import MGS.Field
import MGS.March
import MGS.Physics
import MGS.Rotation
import MGS.Slice
import MGS.State
import MGS.Surface
import MGS.Vec
import Palette

-- | One surface of one pass, handed from the worker to the GL thread.
-- Surfaces go over one at a time, so only one surface's packed
-- vertices sit in RAM at once, not a whole pass's worth.
data Chunk = Chunk
  { chJob :: !Int
  , chDetail :: !Int
  , chLastPass :: !Bool
  -- ^ is this pass the final refinement?
  , chIndex :: !Int
  -- ^ which surface, 0 = innermost
  , chCount :: !Int
  -- ^ how many surfaces this pass has
  , chSolid :: !Bool
  , chRegion :: !Region
  -- ^ the region it was computed for; vertices are relative to its
  -- centre, in its turned frame
  , chPieces :: [VS.Vector Word32]
  -- ^ its vertices packed for the GPU as in 'uploadSurface', in pieces
  }

-- | One axis's stack of slices of a volume-mode pass, handed from the
-- worker to the GL thread: n slices of n x n RGBA pixels, slice after
-- slice, rows of the slice's first axis (see 'volumeStack').
data VolChunk = VolChunk
  { vcJob :: !Int
  , vcDetail :: !Int
  , vcLastPass :: !Bool
  , vcAxis :: !Int
  -- ^ 0, 1, 2 for slices across x, y, z
  , vcBox :: !Bounds
  -- ^ in the region's turned frame
  , vcRegion :: !Region
  , vcEscape :: !Bool
  -- ^ escape-time data for the ramp shader, rather than baked colours
  , vcPixels :: !(VS.Vector Word32)
  }

data Handoff = HSurface Chunk | HVolume VolChunk

-- | Slice stacks of a volume pass uploaded so far, by axis.
data VolStaging = VolStaging
  { vsKey :: !(Int, Int)
  , vsStacks :: [(Int, [Integer])]
  , vsPending :: Maybe (VolChunk, Int, [Integer])
  -- ^ a stack being uploaded a few slices a frame: the chunk, the next
  -- slice, and the texture ids so far (newest first)
  }

-- | Surfaces of a pass uploaded so far, waiting until the pass is
-- complete to replace what is on screen (so it never shows half a pass).
data Staging = Staging
  { stKey :: !(Int, Int)
  -- ^ job and grid size
  , stRegion :: !Region
  , stTris :: !Int
  , stSurfaces :: [(Int, Bool, Maybe Surface)]
  }

-- | Fields already computed, by stars, parameters and grid size, so a
-- change to the number of surfaces (or a return to an earlier detail)
-- reuses them instead of re-running the gravity. Only the final-detail
-- field of the newest job is kept (67 MB at 256 per side); coarse ones
-- are cheap to recompute and are skipped anyway when the final one is
-- cached.
type FieldCache = IORef [(([Star], FieldParms, Int, Bounds), Field)]

data Shared = Shared
  { latestJob :: IORef (Maybe (Int, RenderJob))
  , inputClosed :: IORef Bool
  , handoff :: MVar Handoff
  -- ^ the worker blocks here until the GL thread takes each surface
  -- (or each slice stack, in volume mode)
  , fieldCache :: FieldCache
  , gpuRequests :: MVar FieldRequest
  -- ^ fields the worker wants computed on the graphics card; the GL
  -- thread takes them one at a time (see 'GpuField')
  , viewRequests :: IORef [FilePath]
  -- ^ files the config window wants this window's view written to
  -- (for saving the whole state)
  , pendingView :: IORef (Maybe WindowView)
  -- ^ a loaded view to take on
  }

data View = View
  { vCam :: !OrbitCam
  , vMat :: SurfaceMaterial
  , vJobId :: !Int
  , vJob :: Maybe RenderJob
  , vWorker :: Maybe ThreadId
  , vSurfaces :: [(Bool, Surface)]
  , vShown :: Maybe (Int, Int)
  -- ^ grid and triangle count on screen
  , vBusy :: !Bool
  , vStaging :: Maybe Staging
  , vVolume :: Maybe Slices
  , vVolStaging :: Maybe VolStaging
  , vGpu :: GpuField
  , vRun :: Maybe GpuRun
  -- ^ a field being computed on the graphics card
  , vShowCube :: !Bool
  -- ^ draw the +-100 reference cube (or, zoomed in, the zoom region)?
  , vZoom :: [Region]
  -- ^ the zoom regions entered, newest first; empty for the whole set
  , vFocus :: Maybe V3
  -- ^ where the zoom box sits (placed by a left click on the set)
  , vFocusRot :: !Rot
  -- ^ how the zoom box is turned (Ctrl and the mouse)
  , vZoomFactor :: !Double
  -- ^ how much the next zoom magnifies (the box is the region's size
  -- divided by this): [ ] halve and double it, Ctrl and the wheel or a
  -- middle drag change it smoothly
  , vSliceDirty :: !Bool
  -- ^ the slice has been turned or sized but not yet sent
  , vSliceSentAt :: !Double
  , vShownBox :: Maybe Region
  -- ^ the region of the geometry on screen (its coordinates are
  -- relative to this region's centre)
  , vCentre :: !V3
  -- ^ the world point the camera orbits
  , vGoal :: Maybe (V3, Float)
  -- ^ where the camera is gliding to after a zoom: centre and distance
  , vNote :: Maybe (String, Double)
  -- ^ a short message for the status area, and when it expires
  , vSlice :: Maybe SlicePlane
  -- ^ the last 2D slice taken, outlined in the scene
  , vSliceOut :: Maybe Handle
  -- ^ pipe to the slice window, while it is open
  , vSliceSent :: Maybe SliceJob
  , vShowStars :: !Bool
  -- ^ draw the stars?
  , vDragging :: !Bool
  -- ^ is the camera being dragged this frame?
  , vAccum :: Maybe Accum
  -- ^ where volume slices are added up before going on screen
  , vAccumKey :: Maybe ((OrbitCam, V3), Int, Int, Bool, [Integer], [RGB])
  -- ^ what the buffer last added up: camera, window size, quick or
  -- full, and which volume (its first slice's texture). The same key
  -- means the same picture, so it is not drawn again
  , vRamp :: [RGB]
  -- ^ the escape-time colour ramp in use
  , vVolShader :: VolumeShader
  -- ^ colours escape-time volumes with the ramp, at draw time
  , vShaderRamp :: [RGB]
  -- ^ the ramp last given to that shader
  , vComp :: CompositeShader
  -- ^ puts the volume's float buffer on screen with exposure
  , vBrightness :: !Float
  -- ^ the Brightness slider: a factor on top of the automatic exposure
  , vEdit :: Maybe RampEdit
  -- ^ the colour dialogue, while open
  , vFrameT :: !Double
  -- ^ when the last frame started (seconds, monotonic)
  , vFrameMs :: !Double
  -- ^ frame time, smoothed, for the status line
  , vRedrew :: !Bool
  -- ^ was the volume re-added this frame?
  , vSeenJob :: !Int
  -- ^ the newest job from the config window that we have started on
  , vRuns :: !Int
  -- ^ workers started so far; each gets the next number as its run id
  -- ('vJobId'), so a re-render of the same job (new colours) is told
  -- apart from the run before it
  }

surfaceMain :: IO ()
surfaceMain = do
  st <-
    Shared <$> newIORef Nothing <*> newIORef False <*> newEmptyMVar <*> newIORef [] <*> newEmptyMVar
      <*> newIORef [] <*> newIORef Nothing
  void (forkIO (reader st))
  void (forkIO (watchdog st))
  runWindow 1100 850 "Mitchell Gravity Set" (initial st) (stepView st)
  where
    initial _ _ = do
      mat <- loadSurfaceMaterial
      gpu <- loadGpuField
      volShader <- loadVolumeShader
      comp <- loadCompositeShader
      stops <- loadRamp
      pure
        View
          { -- further back than the star view: the set reaches out to
            -- the escape radius (210 across at the default 200)
            vCam = defaultOrbit {orbitDist = 650}
          , vMat = mat
          , vJobId = 0
          , vJob = Nothing
          , vWorker = Nothing
          , vSurfaces = []
          , vShown = Nothing
          , vBusy = False
          , vStaging = Nothing
          , vVolume = Nothing
          , vVolStaging = Nothing
          , vGpu = gpu
          , vRun = Nothing
          , vShowCube = True
          , vZoom = []
          , vFocus = Nothing
          , vFocusRot = identityRot
          , vZoomFactor = 4
          , vSliceDirty = False
          , vSliceSentAt = 0
          , vShownBox = Nothing
          , vCentre = zeroV
          , vGoal = Nothing
          , vNote = Nothing
          , vSlice = Nothing
          , vSliceOut = Nothing
          , vSliceSent = Nothing
          , vShowStars = True
          , vDragging = False
          , vAccum = Nothing
          , vAccumKey = Nothing
          , vRamp = stops
          , vVolShader = volShader
          , vShaderRamp = []
          , vComp = comp
          , vBrightness = 1
          , vEdit = Nothing
          , vFrameT = 0
          , vFrameMs = 0
          , vRedrew = False
          , vSeenJob = 0
          , vRuns = 0
          }

-- | Where the edited escape ramp is kept between runs.
rampFile :: IO FilePath
rampFile = do
  dir <- getXdgDirectory XdgConfig "mitchell-gravity-set"
  pure (dir </> "escape-ramp.txt")

-- | The saved ramp, or the default if there is none (or it won't read).
loadRamp :: IO [RGB]
loadRamp = do
  path <- rampFile
  saved <- try (readFile path) :: IO (Either IOException String)
  pure $ case saved of
    Right txt | Just cs <- readRamp (takeWhile (/= '\n') txt) -> cs
    _ -> defaultEscapeRamp

saveRamp :: [RGB] -> IO ()
saveRamp cs = do
  path <- rampFile
  r <- try (createDirectoryIfMissing True (takeDirectory path) >> writeFile path (showRamp cs ++ "\n"))
  case r of
    Left (e :: IOException) -> putStrLn ("MGS: could not save the colour ramp: " ++ show e)
    Right () -> pure ()

-- | Read message lines until stdin closes: render jobs (keeping only
-- the newest), and requests to save or take on a view.
reader :: Shared -> IO ()
reader st = loop `catch` \(_ :: IOException) -> writeIORef (inputClosed st) True
  where
    loop = do
      eof <- hIsEOF stdin
      if eof
        then writeIORef (inputClosed st) True
        else do
          line <- getLine
          forM_ (decodeToRenderer line) $ \msg -> case msg of
            RJob job ->
              atomicModifyIORef' (latestJob st) $ \old ->
                (Just (maybe 1 ((+ 1) . fst) old, job), ())
            RSaveView path -> atomicModifyIORef' (viewRequests st) (\ps -> (ps ++ [path], ()))
            RLoadView wv -> writeIORef (pendingView st) (Just wv)
          loop

-- | End the whole process if the config window's process has gone (we
-- were re-parented), or if stdin closed and the normal exit through the
-- frame loop has not happened within a couple of seconds. Exiting from
-- here does not depend on the GL thread being responsive.
watchdog :: Shared -> IO ()
watchdog st = do
  parent <- getParentProcessID
  let loop closedTicks = do
        threadDelay 500000
        now <- getParentProcessID
        closed <- readIORef (inputClosed st)
        let ticks = if closed then closedTicks + 1 else 0 :: Int
        if now /= parent || ticks >= 4
          then exitImmediately ExitSuccess
          else loop ticks
  loop 0

-- | Compute every refinement of a job in turn, handing each surface
-- over as soon as it is packed and waiting for the GL thread to take it
-- before packing the next. A stale worker still winding down may hand
-- over a surface or two; the GL thread drops them by job number.
worker :: MVar Handoff -> FieldCache -> MVar FieldRequest -> Bool -> [RGB] -> Int -> Region -> RenderJob -> IO ()
worker out cache gpuQ useGpu stops jid region worldJob = do
  -- everything here is in the region's own (turned) frame: the stars are
  -- turned into it, and the box is axis-aligned there
  let job = localJob region worldJob
      box = regionBox region
  -- with the final field cached (the surfaces, colours or mode changed,
  -- say), skip most coarse passes, but still show one quick one first,
  -- so something appears at once even when the final pass is slow
  final <- lookup (cacheKey job box finalDetail) <$> readIORef cache
  let full = refinements (effectiveDetail job)
      steps = case final of
        Nothing -> full
        Just _ -> filter (\d -> d == 64 || d == finalDetail) full
  forM_ (zip [1 :: Int ..] steps) $ \(i, d) -> do
    raw <- cachedField cache (computeField gpuQ useGpu jid box job) job box d (d == finalDetail)
    -- the blur is given in cells of the final grid; scale it to this
    -- pass's grid so every pass is blurred by the same distance
    let sigma = jobSmoothing job * fromIntegral d / fromIntegral finalDetail
    field <- evaluate (smoothField sigma raw)
    let lastPass = i == length steps
    case jobMode job of
      Surfaces -> do
        -- each surface is built on demand from its index, so nothing
        -- holds on to one after it is handed over (a shared list of
        -- surfaces would keep every packed one alive until the pass ends)
        let (count, surfaceAt) = computeLayers stops job (rgCentre region) field
        forM_ [0 .. count - 1] $ \si -> do
          let (solid, lazyPieces) = surfaceAt si
          pieces <- evaluate (force lazyPieces)
          putMVar out (HSurface (Chunk jid d lastPass si count solid region pieces))
      Volume -> do
        voxels <- evaluate (volumeVoxels job field)
        forM_ [2, 0, 1] $ \axis -> do
          pixels <- evaluate (volumeStack axis d voxels)
          putMVar out (HVolume (VolChunk jid d lastPass axis (fieldBounds field) region (jobColouring job == ByEscape) pixels))
  where
    finalDetail = last (refinements (effectiveDetail worldJob))

-- | Surfaces mode goes no finer than this: marching 134 million cells
-- (512 per side) for several surfaces can make tens of millions of
-- triangles, minutes of work and more than a laptop GPU's memory.
surfacesMaxDetail :: Int
surfacesMaxDetail = 256

-- | The grid a job is actually drawn at: its detail, capped in
-- Surfaces mode.
effectiveDetail :: RenderJob -> Int
effectiveDetail job = case jobMode job of
  Surfaces -> min surfacesMaxDetail (jobDetail job)
  Volume -> jobDetail job

cacheKey :: RenderJob -> Bounds -> Int -> ([Star], FieldParms, Int, Bounds)
cacheKey job box d = (jobStars job, jobParms job, d, box)

-- | The field for a job at grid size d, from the cache if we have it.
-- The cache only keeps fields for the newest stars, parameters and
-- zoom region.
cachedField :: FieldCache -> (Int -> IO Field) -> RenderJob -> Bounds -> Int -> Bool -> IO Field
cachedField cache compute job box d keep = do
  let key = cacheKey job box d
  hit <- lookup key <$> readIORef cache
  case hit of
    Just f -> pure f
    Nothing -> do
      f <- compute d
      -- replace the cache outright (a one-element list, so nothing old
      -- can linger in an unevaluated tail)
      when keep $ atomicWriteIORef cache [(key, f)]
      pure f

-- | Compute a field at grid size d: on the graphics card when asked
-- for and available (by asking the GL thread and waiting for its
-- answer), otherwise here on the CPU.
computeField :: MVar FieldRequest -> Bool -> Int -> Bounds -> RenderJob -> Int -> IO Field
computeField gpuQ useGpu jid box job d
  | useGpu && jobGpu job && gpuPrecise box d = do
      reply <- newEmptyMVar
      putMVar gpuQ (FieldRequest jid (jobParms job) (jobStars job) box d reply)
      takeMVar reply
  | otherwise =
      -- WHNF of a Field forces its strict, unboxed vectors
      evaluate (renderField (jobParms job) (jobStars job) box d)

-- | Can the graphics card's single-precision floats tell this grid's
-- starting points apart? A float has about 7 significant digits, so
-- near coordinate 100 neighbouring points closer than about 0.0004
-- start out at the same place, and a deep zoom would come out as
-- blocks. Below that, the field is computed on the CPU in double
-- precision (slower, but right).
gpuPrecise :: Bounds -> Int -> Bool
gpuPrecise box@(Bounds lo hi) n = cell > 32 * 1.2e-7 * reach
  where
    cell = 2 * boxHalf box / fromIntegral (max 1 (n - 1))
    reach = maximum (map abs (comps lo ++ comps hi))
    comps (V3 x y z) = [x, y, z]

boxCentre :: Bounds -> V3
boxCentre (Bounds lo hi) = 0.5 *^ (lo ^+^ hi)

-- | Half the side of a (cubic) region.
boxHalf :: Bounds -> Double
boxHalf (Bounds (V3 x0 _ _) (V3 x1 _ _)) = (x1 - x0) / 2

-- | The cube of half-side h around a point.
boxAround :: V3 -> Double -> Bounds
boxAround c h = Bounds (c ^-^ V3 h h h) (c ^+^ V3 h h h)

-- | A cubic region of space at any orientation: centre, half the side,
-- and how it is turned (its axes in the world).
data Region = Region
  { rgCentre :: !V3
  , rgHalf :: !Double
  , rgRot :: !Rot
  }
  deriving (Eq, Show)

-- | The region's box in its own frame (axis-aligned there).
regionBox :: Region -> Bounds
regionBox r = boxAround (rgCentre r) (rgHalf r)

-- | From the world into the region's frame, and back. Both turn about
-- the region's centre, which stays put.
toLocal, toWorld :: Region -> V3 -> V3
toLocal r p = rgCentre r ^+^ unrotate (rgRot r) (p ^-^ rgCentre r)
toWorld r q = rgCentre r ^+^ rotate (rgRot r) (q ^-^ rgCentre r)

-- | The job as seen from the region's frame: its stars turned into it.
-- Gravity has no preferred direction, so the field of the turned stars
-- over the axis-aligned box is the field over the turned region.
localJob :: Region -> RenderJob -> RenderJob
localJob r job
  | rgRot r == identityRot = job
  | otherwise = job {jobStars = [Star m (toLocal r p) | Star m p <- jobStars job]}

wholeRegion :: RenderJob -> Region
wholeRegion job = let b = fieldBox job in Region (boxCentre b) (boxHalf b) identityRot

-- | The region being computed: the newest zoom, or the whole set.
currentRegion :: View -> RenderJob -> Region
currentRegion v job = fromMaybe (wholeRegion job) (listToMaybe (vZoom v))

-- | How far in we are, as a magnification of the whole set.
zoomLevel :: View -> RenderJob -> Double
zoomLevel v job = rgHalf (wholeRegion job) / rgHalf (currentRegion v job)

-- | The zoom box: where the next zoom goes.
focusRegion :: View -> RenderJob -> Maybe Region
focusRegion v job = do
  p <- vFocus v
  pure (Region p (rgHalf (currentRegion v job) / vZoomFactor v) (vFocusRot v))

-- | Where to compute the field: a cube around the centre of mass that
-- reaches just past the escape radius on every side. Everything outside
-- that radius escapes at once (value 0, below every surface level), so
-- the cube's faces lie in empty space and every shell closes on its
-- own instead of being cut off. Nothing exists further out to draw.
fieldBox :: RenderJob -> Bounds
fieldBox job = Bounds (com ^-^ V3 h h h) (com ^+^ V3 h h h)
  where
    com = centerOfMass (jobStars job)
    h = max worldRange (escapeRadius (jobParms job) * 1.05)

-- | The surfaces of a field, inner first. The innermost wraps the
-- points that never escape (the set itself) and is solid; the outer
-- shells are see-through, fainter and cooler the further out. Each is
-- packed straight into the GPU's vertex format, layer by layer
-- ('isoSurfaceWith'), so no boxed list of the whole surface is built.
--
-- Returns how many surfaces there are and a function from index (0 =
-- innermost) to that surface, so each is computed only when asked for.
--
-- Vertex positions are relative to @origin@ (the region's centre),
-- taken off in double precision, so a deep zoom far from the world's
-- origin still has distinct vertices as floats.
computeLayers :: [RGB] -> RenderJob -> V3 -> Field -> (Int, Int -> (Bool, [VS.Vector Word32]))
computeLayers stops job origin field = (k, \si -> layer (k - 1 - si) (levels !! (k - 1 - si)))
  where
    fp = jobParms job
    levels = isoLevels fp (max 1 (min maxSurfaces (jobSurfaces job)))
    k = length levels
    layer :: Int -> Double -> (Bool, [VS.Vector Word32])
    layer i lvl =
      let t = if k == 1 then 1 else fromIntegral i / fromIntegral (k - 1)
          inner = i == k - 1
          base = ramp stops t
          alpha = byte (if inner then 1 else 0.10 + 0.30 * t)
       in (inner, isoSurfacePieces (encode base alpha) field lvl)
    -- each vertex: x, y, z as float bits, then r g b a in one word
    encode base alpha (Tri p0 n0 p1 n1 p2 n2) =
      vertex base alpha p0 n0 ++ vertex base alpha p1 n1 ++ vertex base alpha p2 n2
    vertex base alpha p nv =
      let RGB r g b = shade base nv
          V3 x y z = p ^-^ origin
       in [float x, float y, float z, packRGBA (byte r) (byte g) (byte b) alpha]
    float = castFloatToWord32 . realToFrac

-- | Packed words per vertex and per triangle (see 'uploadSurface').
wordsPerVertex, wordsPerTri :: Int
wordsPerVertex = 4
wordsPerTri = 3 * wordsPerVertex

-- * Volume mode -------------------------------------------------------

-- | Each grid point's colour and glow for volume rendering, packed RGBA,
-- x fastest then y then z. Drawn additively (see 'drawVolume'), so a
-- pixel's brightness is the sum of the glow along its line of sight.
-- Points near the escape radius are left dark: the jump there is the
-- edge of the computed region, not part of the set.
volumeVoxels :: RenderJob -> Field -> VS.Vector Word32
volumeVoxels job f = case jobColouring job of
  ByEscape -> volumeByEscape job f
  ByStar -> volumeByStar job f

-- | Volume colouring by basin, after Jason Rampe: each point coloured
-- by the star it came closest to, glowing only where its basin meets
-- another (any of its six neighbours belongs to a different star), plus
-- the faintest haze so the basins themselves read. Drawing every point
-- just gives a white blob. Brightness tuned against a Python preview
-- of the default system.
volumeByStar :: RenderJob -> Field -> VS.Vector Word32
volumeByStar job f =
  VS.concat (withStrategy (parList rseq) [VS.generate (n * n) (voxel k) | k <- [0 .. n - 1]])
  where
    fp = jobParms job
    n = fieldCube f
    basins = fieldBasins f
    com = centerOfMass (jobStars job)
    cutoff = escapeRadius fp * 0.95
    -- stored at a fixed scale; drawVolume divides by the slice count
    perSlice = volumeGlowScale
    basin i j k = basins VU.! linearIndex n (clampI i, clampI j, clampI k)
    clampI = max 0 . min (n - 1)
    voxel k o =
      let (j, i) = o `divMod` n
          b = basin i j k
          edge =
            any
              (/= b)
              [basin (i + 1) j k, basin (i - 1) j k, basin i (j + 1) k, basin i (j - 1) k, basin i j (k + 1), basin i j (k - 1)]
          inside = norm (index2coord (fieldBounds f) n (i, j, k) ^-^ com) < cutoff
          glowAmt
            | not inside = 0
            | edge = 0.010 * perSlice
            | otherwise = 0.0006 * perSlice
          RGB r g bl = basinColour (fromIntegral b)
       in packRGBA (byte r) (byte g) (byte bl) (byte glowAmt)

-- | Volume colouring by escape time. Glow comes mostly from where the
-- escape time changes fast (the boundaries between regions), so the
-- structure shows as glowing sheets you can see through, with a faint
-- haze inside the set. The colour runs from blue for quick escapes to
-- gold-white for none.
volumeByEscape :: RenderJob -> Field -> VS.Vector Word32
volumeByEscape job f =
  VS.concat (withStrategy (parList rseq) [VS.generate (n * n) (voxel k) | k <- [0 .. n - 1]])
  where
    fp = jobParms job
    n = fieldCube f
    vals = fieldIters f
    lim = fromIntegral (iterLimit fp) :: Float
    com = centerOfMass (jobStars job)
    cutoff = escapeRadius fp * 0.95
    gRef = lim / 6
    val i j k = vals VU.! linearIndex n (clampI i, clampI j, clampI k)
    clampI = max 0 . min (n - 1)
    -- Data, not colours: red is t (escape time, log scale, 0..1) and
    -- green the edge strength (edge^1.5). The escape-volume shader
    -- ('drawVolume') turns them into ramp colours and glow when drawing,
    -- so a new palette shows at once, with nothing re-baked. Both are 0
    -- outside the cutoff, which leaves those points dark.
    voxel k o =
      let (j, i) = o `divMod` n
          v = val i j k
          gx = val (i + 1) j k - val (i - 1) j k
          gy = val i (j + 1) k - val i (j - 1) k
          gz = val i j (k + 1) - val i j (k - 1)
          g = sqrt (gx * gx + gy * gy + gz * gz) / 2
          t = log (1 + max 0 v) / log (1 + lim)
          edge = clamp01 (g / gRef)
          inside = norm (index2coord (fieldBounds f) n (i, j, k) ^-^ com) < cutoff
       in if inside then packRGBA (byte t) (byte (edge ** 1.5)) 0 255 else 0

-- | One axis's stack of slices from the voxels: for axis 2 (z) the
-- voxels as they are (slice k, rows y, columns x); for axis 0 (x) slice
-- i with rows z and columns y; for axis 1 (y) slice j with rows z and
-- columns x. 'drawVolume' maps each slice onto a quad the same way.
volumeStack :: Int -> Int -> VS.Vector Word32 -> VS.Vector Word32
volumeStack axis n voxels = case axis of
  2 -> voxels
  0 -> VS.generate (n * n * n) $ \ix ->
    let (i, rest) = ix `divMod` (n * n); (k, j) = rest `divMod` n in at i j k
  _ -> VS.generate (n * n * n) $ \ix ->
    let (j, rest) = ix `divMod` (n * n); (k, i) = rest `divMod` n in at i j k
  where
    at i j k = voxels VS.! (i + n * (j + n * k))

packRGBA :: Word32 -> Word32 -> Word32 -> Word32 -> Word32
packRGBA r g b a = r .|. (g `shiftL` 8) .|. (b `shiftL` 16) .|. (a `shiftL` 24)

byte :: Float -> Word32
byte x = fromIntegral (round (255 * clamp01 x) :: Int)

-- | Light baked into the vertex colours: a key light from above and a
-- dim fill from below, fixed in the world so the shape reads as you
-- orbit. Two-sided, since we see shells from inside and out.
shade :: RGB -> V3 -> RGB
shade c n = scale (realToFrac lit) c
  where
    key = normalize (V3 0.45 0.8 0.4)
    fill = normalize (V3 (-0.6) (-0.3) (-0.5))
    lit = min 1.3 (0.22 + 0.75 * abs (dot n key) + 0.25 * abs (dot n fill))

stepView :: Shared -> Window -> View -> IO View
stepView st window v00 = do
  -- frame timing for the status line
  now <- getMonotonicTime
  let dtMs = (now - vFrameT v00) * 1000
      v0 =
        v00
          { vFrameT = now
          , vFrameMs = if vFrameT v00 == 0 || dtMs > 5000 then 0 else 0.9 * vFrameMs v00 + 0.1 * dtMs
          , vNote = case vNote v00 of
              Just (_, expiry) | expiry < now -> Nothing
              n -> n
          }
  closed <- readIORef (inputClosed st)
  when closed exitSuccess
  -- the wheel's range follows the zoom (and never snaps the camera)
  let half = realToFrac (maybe 210 (rgHalf . currentRegion v0) (vJob v0)) :: Float
      d0 = orbitDist (vCam v0)
  -- with Ctrl held, the mouse and wheel turn and size the zoom box or
  -- slice instead, and the camera stays put
  ctrl <- ctrlDown
  camIn <-
    if ctrl
      then pure (vCam v0)
      else updateOrbitWithin (min d0 (0.25 * half)) (max d0 (25 * half)) (vCam v0)
  -- glide towards a new zoom region: centre and distance close in
  -- together, a fifth of the way each frame
  let (cam, centre, goal) = case vGoal v0 of
        Nothing -> (camIn, vCentre v0, Nothing)
        Just (gc, gd) ->
          let c' = vCentre v0 ^+^ 0.2 *^ (gc ^-^ vCentre v0)
              d = orbitDist camIn
              d' = d * (gd / d) ** 0.2
              arrived = norm (gc ^-^ c') < 1e-3 * realToFrac gd && abs (log (gd / d')) < 0.01
           in if arrived
                then (camIn {orbitDist = gd}, gc, Nothing)
                else (camIn {orbitDist = d'}, c', Just (gc, gd))

  -- a newer job: drop the old work and start on the new one (and keep
  -- an open slice window up to date with it)
  latest <- readIORef (latestJob st)
  v1a <- case latest of
    Just (jid, job)
      | jid /= vSeenJob v0 -> restart st v0 {vSeenJob = jid, vJob = Just job} >>= resendSlice
    _ -> pure v0

  -- graphics-card field work for the worker, a time budget per frame,
  -- paused while the camera is dragged so dragging stays smooth
  dragNow <- orbitDragging
  -- the config window saving the whole state: write this window's part
  -- for it (a loaded view is taken on at the end of the frame)
  saveTo <- atomicModifyIORef' (viewRequests st) (\ps -> ([], ps))
  mapM_ (writeView v1a) saveTo
  let v1 = v1a

  v1g <- if dragNow then pure v1 else serveGpu st window v1

  -- finish uploading a slice stack before taking the next thing from
  -- the worker (a surface, or a volume's next stack); a complete pass
  -- replaces what is on screen
  v1u <- continueVolume v1g
  chunk <- if uploading v1u then pure Nothing else tryTakeMVar (handoff st)
  v2 <- case chunk of
    Nothing -> pure v1u
    Just (HSurface c) -> receive v1u c
    Just (HVolume c) -> receiveVolume v1u c

  (sw, sh) <- screenSize
  acc <- case vVolume v2 of
    Just _ -> ensureAccum (vAccum v2) (round sw) (round sh)
    Nothing -> pure (vAccum v2)
  -- add the volume up in the float buffer first (see 'Accum'), but only
  -- when the picture would differ: a still camera reuses the last one,
  -- so idle frames (dialogue open, say) cost next to nothing
  -- the ramp the volume shader should use: the dialogue's, live, while
  -- it is open (closing without Apply goes back to the applied one)
  let liveStops = maybe (vRamp v2) reStops (vEdit v2)
  -- the Brightness slider also scales the surfaces
  setSurfaceBrightness window (vMat v2) (vBrightness v2)
  when (liveStops /= vShaderRamp v2) $ setVolumeRamp window (vVolShader v2) liveStops
  key <- case (vVolume v2, acc) of
    (Just vol, Just a) -> do
      let k = ((cam, centre), round sw, round sh, dragNow, take 1 (slZ vol), liveStops)
      when (Just k /= vAccumKey v2) $
        accumulate a cam (drawVolume (vVolShader v2) dragNow (camPos cam) centre (maybe identityRot rgRot (vShownBox v2)) vol)
      pure (Just k)
    _ -> pure Nothing
  let v3' =
        v2
          { vCam = cam
          , vCentre = centre
          , vGoal = goal
          , vDragging = dragNow
          , vAccum = acc
          , vAccumKey = key
          , vRedrew = key /= vAccumKey v2
          , vShaderRamp = liveStops
          }
  -- a left click on the scene (not on the buttons or the dialogue)
  -- places the zoom box where the mouse ray meets the set
  click <- clickedAt
  let onUi (mx, my) =
        (mx >= sw - 140 && my <= 330)
          || (isJust (vEdit v3') && mx >= 20 && mx <= 360 && my >= 80 && my <= 520)
  v3c <- case click of
    Just m | not (onUi m) -> placeFocus st (pickRay cam (sw, sh) m) v3'
    _ -> pure v3'
  v3 <- if ctrl then manipulate v3c else pure v3c

  -- plain black behind the set: no sky gradient, nebulae or
  -- background stars here, so nothing competes with the glow
  cubeKey <- cubeKeyPressed
  starsKey <- starsKeyPressed
  zK <- keyPressed 'z'
  xK <- keyPressed 'x'
  rK <- keyPressed 'r'
  lbK <- keyPressed '['
  rbK <- keyPressed ']'
  pK <- keyPressed 'p'
  (buttons, dialog, bright) <- frame background $ do
    scene3D cam (drawView v3)
    -- then add the volume's buffer over the scene, with exposure: the
    -- glowing sheets are a voxel or two thick at any grid, and each
    -- slice is scaled by 128/n, so finer grids come out darker in
    -- proportion; the exposure makes up for that, times the slider
    case (vVolume v3, vAccum v3) of
      (Just vol, Just a) ->
        composite window (vComp v3) (1.5 * vBrightness v3 * max 1 (fromIntegral (slN vol) / 128)) a
      _ -> pure ()
    hud v3
    (w, _) <- screenSize
    let bx = w - 130
    c <- button bx 10 120 26 (if vShowCube v3 then "Hide box (C)" else "Show box (C)")
    s <- button bx 42 120 26 (if vShowStars v3 then "Hide stars (S)" else "Show stars (S)")
    p <- button bx 74 120 26 "Colours..."
    -- brightness, on a log scale from x0.25 to x8
    text (printf "Brightness x%.2f" (vBrightness v3)) bx 108 12 textColour
    lb <- slider bx 124 120 14 (-2) 3 (logBase 2 (vBrightness v3))
    -- zooming and slicing
    zi <- button bx 150 120 26 (printf "Zoom in x%s (Z)" (showFactor (vZoomFactor v3)))
    zo <- button bx 182 120 26 "Zoom out (X)"
    zr <- button bx 214 120 26 "Whole set (R)"
    text "Zoom box  [  ]" bx 248 12 textColour
    smaller <- button bx 264 58 22 "Smaller"
    larger <- button (bx + 62) 264 58 22 "Larger"
    sl <- button bx 294 120 26 "2D slice (P)"
    -- the colour dialogue, while open
    d <- traverse rampDialog (vEdit v3)
    pure ((c, s, p, (zi, zo, zr, smaller, larger, sl)), d, 2 ** lb)
  let (cubeClick, starsClick, coloursClick, (ziB, zoB, zrB, smB, lgB, slB)) = buttons
      v4 =
        v3
          { vShowCube = vShowCube v3 /= (cubeKey || cubeClick)
          , vShowStars = vShowStars v3 /= (starsKey || starsClick)
          , vBrightness = bright
          , vZoomFactor =
              -- a smaller box zooms in further
              if smB || lbK
                then min maxFactor (vZoomFactor v3 * 2)
                else if lgB || rbK then max 1 (vZoomFactor v3 / 2) else vZoomFactor v3
          }
  v4z <-
    if ziB || zK
      then zoomIn st v4
      else
        if zoB || xK
          then zoomOut st v4
          else if zrB || rK then zoomReset st v4 else pure v4
  v4p <- if slB || pK then takeSlice v4z else pure v4z
  -- a turned or resized slice goes to the slice window a few times a
  -- second while Ctrl is held, and once more when it is let go
  v4s <-
    if vSliceDirty v4p && (not ctrl || now - vSliceSentAt v4p > 0.25)
      then (\v -> v {vSliceDirty = False, vSliceSentAt = now}) <$> sendSlice v4p
      else pure v4p
  v5 <- case (dialog, vEdit v4s) of
    -- the button opens it (or closes it again)
    _ | coloursClick ->
      pure v4s {vEdit = maybe (Just (RampEdit (vRamp v4s) 0)) (const Nothing) (vEdit v4s)}
    (Just (ed, action), Just _) -> case action of
      RampNone -> pure v4s {vEdit = Just ed}
      RampClose -> pure v4s {vEdit = Nothing}
      RampReset -> pure v4s {vEdit = Just (RampEdit defaultEscapeRamp 0)}
      RampApply -> do
        -- keep the ramp for next time. A volume already shows it (the
        -- shader colours it as drawn); surfaces have their colours baked
        -- into the triangles, so those are redone (the field is cached)
        saveRamp (reStops ed)
        let v5 = v4s {vEdit = Just ed, vRamp = reStops ed}
        v6 <- if fmap jobMode (vJob v5) == Just Surfaces then restart st v5 else pure v5
        resendSlice v6
    _ -> pure v4s
  -- a loaded view, taken on last so nothing in this frame (the camera
  -- update, above all) writes over it; the config window sends its job
  -- first, which was taken at the top of this frame or an earlier one
  loaded <- atomicModifyIORef' (pendingView st) (\p -> (Nothing, p))
  maybe (pure v5) (\wv -> applyView st wv v5) loaded

-- | Ctrl held: the mouse turns, and the wheel or a middle drag sizes,
-- the zoom box, or with Shift (or when there is no zoom box) the slice.
-- Turns follow the mouse as if dragging the near side: across the
-- screen about the camera's up, up and down about its right.
manipulate :: View -> IO View
manipulate v = do
  shift <- shiftDown
  (dx, dy) <- mouseDelta
  wheel <- mouseWheel
  mid <- middleDown
  let eye = camPos (vCam v)
      fwd = normalize (negateV eye)
      r0 = cross fwd (V3 0 1 0)
      right = if norm r0 < 1e-9 then V3 1 0 0 else normalize r0
      up = cross right fwd
      turning = not mid && (dx /= 0 || dy /= 0)
      turn = compose (axisRot up (realToFrac dx * 0.01)) (axisRot right (realToFrac dy * 0.01))
      -- wheel up or a middle drag upwards makes it bigger
      grow =
        1.1 ** realToFrac wheel
          * (if mid then exp (negate (realToFrac dy) * 0.01) else 1) :: Double
      onSlice = isJust (vSlice v) && (shift || isNothing (vFocus v))
  pure $
    if onSlice
      then case vSlice v of
        Just pl | turning || grow /= 1 ->
          let Rot u' v' _ = orthonormalize (Rot (rotate t (spU pl)) (rotate t (spV pl)) zeroV)
              t = if turning then turn else identityRot
           in v
                { vSlice = Just pl {spU = u', spV = v', spHalf = spHalf pl * grow}
                , vSliceDirty = True
                }
        _ -> v
      else
        if isJust (vFocus v)
          then
            v
              { vFocusRot = if turning then orthonormalize (compose turn (vFocusRot v)) else vFocusRot v
              , vZoomFactor = max 1 (min maxFactor (vZoomFactor v / grow))
              }
          else v

-- | The deepest single zoom step: a box this many times smaller.
maxFactor :: Double
maxFactor = 10000

-- | A zoom factor for a button: x4, x2.5.
showFactor :: Double -> String
showFactor f
  | abs (f - fromIntegral (round f :: Int)) < 0.05 = printf "%.0f" f
  | otherwise = printf "%.1f" f

-- * Saving and loading the view ------------------------------------------

-- | This window's part of the saved state. While the camera is gliding
-- to a zoom, where it is going.
viewState :: View -> WindowView
viewState v =
  WindowView
    { wvCamera = CamState (fromFloat (orbitYaw cam)) (fromFloat (orbitPitch cam)) (fromFloat dist)
    , wvCentre = centre
    , wvZoom = [RegionState (rgCentre r) (rgHalf r) (rgRot r) | r <- reverse (vZoom v)]
    , wvZoomBox = vFocus v
    , wvZoomBoxAxes = vFocusRot v
    , wvZoomFactor = vZoomFactor v
    , wvBrightness = fromFloat (vBrightness v)
    , wvShowBox = vShowCube v
    , wvShowStars = vShowStars v
    , wvRamp = [(fromFloat r, fromFloat g, fromFloat b) | RGB r g b <- vRamp v]
    , wvSlice = vSlice v
    , wvSliceWindow = Nothing
    }
  where
    cam = vCam v
    (centre, dist) = fromMaybe (vCentre v, orbitDist cam) (vGoal v)

-- | Write the view for the config window: to a side file first, then
-- renamed, so it never reads half of it.
writeView :: View -> FilePath -> IO ()
writeView v path = do
  -- the slice window's own zoom, pan and colouring, while it is open
  sliceWin <-
    if isJust (vSliceOut v) && isJust (vSlice v)
      then do
        file <- sliceStateFile
        s <- try (readFile file >>= \t -> length t `seq` pure t)
        pure $ case s of
          Right t -> readMaybe t
          Left (_ :: IOException) -> Nothing
      else pure Nothing
  let wv = (viewState v) {wvSliceWindow = sliceWin}
  r <- try (writeFile (path ++ ".part") (show wv) >> renameFile (path ++ ".part") path)
  case r of
    Left (e :: IOException) -> putStrLn ("MGS: could not write the view for saving: " ++ show e)
    Right () -> pure ()

-- | Take on a loaded view: camera, zoom regions, zoom box, colours and
-- slice. The zoom is recomputed, and an open (or new) slice window
-- shows the slice.
applyView :: Shared -> WindowView -> View -> IO View
applyView st wv v = do
  let CamState yaw pitch dist = wvCamera wv
      stops = [RGB (realToFrac r) (realToFrac g) (realToFrac b) | (r, g, b) <- wvRamp wv]
      v' =
        v
          { vCam = OrbitCam (realToFrac yaw) (realToFrac pitch) (realToFrac dist)
          , vCentre = wvCentre wv
          , vGoal = Nothing
          , vZoom = reverse [Region c h r | RegionState c h r <- wvZoom wv]
          , vFocus = wvZoomBox wv
          , vFocusRot = wvZoomBoxAxes wv
          , vZoomFactor = max 1 (min maxFactor (wvZoomFactor wv))
          , vBrightness = realToFrac (wvBrightness wv)
          , vShowCube = wvShowBox wv
          , vShowStars = wvShowStars wv
          , vRamp = if length stops >= 2 then stops else vRamp v
          , vEdit = Nothing
          , vSlice = wvSlice wv
          , vSliceDirty = False
          }
  v'' <- restart st v'
  putStrLn $
    "MGS: loaded view"
      ++ maybe "" (\s -> "; slice window to start at width " ++ show (2 * spHalf (swPlane s))) (wvSliceWindow wv)
  if isJust (wvSlice wv) then sendSliceAt (wvSliceWindow wv) v'' else pure v''

-- | Show a message in the status area for a few seconds.
note :: String -> View -> View
note msg v = v {vNote = Just (msg, vFrameT v + 4)}

-- * Zooming -------------------------------------------------------------

-- | Place the zoom box where the mouse ray (in camera space, around
-- 'vCentre') meets the set in the newest finished field.
placeFocus :: Shared -> (V3, V3) -> View -> IO View
placeFocus st (eye, dir) v = case vJob v of
  Nothing -> pure v
  Just job -> do
    cached <- readIORef (fieldCache st)
    let region = currentRegion v job
        ljob = localJob region job
        box = regionBox region
        rot = rgRot region
    case [f | ((stars, _, _, b), f) <- cached, b == box, stars == jobStars ljob] of
      [] -> pure (note "Still computing this region; click again when it has finished." v)
      -- the ray goes into the region's frame, and the point comes back
      (f : _) -> case pickInField ljob f (toLocal region (vCentre v ^+^ eye), unrotate rot dir) of
        Nothing -> pure (note "Nothing of the set under the mouse there." v)
        Just p ->
          pure
            v
              { vFocus = Just (toWorld region p)
              , -- a new box starts square to the region; a moved one keeps its turn
                vFocusRot = if isJust (vFocus v) then vFocusRot v else rot
              }

-- | Recompute inside the zoom box (or around the centre if none was
-- placed), magnified by the zoom factor, and glide the camera in.
zoomIn :: Shared -> View -> IO View
zoomIn st v = case vJob v of
  Nothing -> pure v
  Just job -> do
    let cur = currentRegion v job
        new = fromMaybe (Region (rgCentre cur) (rgHalf cur / vZoomFactor v) (rgRot cur)) (focusRegion v job)
        h = rgHalf new
    if h < 1e-9
      then pure (note "That is as deep as double precision goes." v)
      else
        restart
          st
          (glideTo (rgCentre new) (framing False h) v)
            { vZoom = new : vZoom v
            , vFocus = Nothing
            , vFocusRot = rgRot new
            }

-- | Back out to the previous region.
zoomOut :: Shared -> View -> IO View
zoomOut st v = case (vJob v, vZoom v) of
  (Just job, _ : rest) -> do
    let outer = fromMaybe (wholeRegion job) (listToMaybe rest)
    restart
      st
      (glideTo (rgCentre outer) (framing (null rest) (rgHalf outer)) v)
        { vZoom = rest
        , vFocus = Nothing
        , vFocusRot = rgRot outer
        }
  _ -> pure v

-- | Back to the whole set.
zoomReset :: Shared -> View -> IO View
zoomReset st v = case (vJob v, vZoom v) of
  (Just job, _ : _) -> do
    let whole = wholeRegion job
    restart
      st
      (glideTo (rgCentre whole) (framing True (rgHalf whole)) v)
        { vZoom = []
        , vFocus = Nothing
        , vFocusRot = identityRot
        }
  _ -> pure v {vFocus = Nothing, vFocusRot = identityRot}

-- | Start the camera gliding to a new centre and distance.
glideTo :: V3 -> Float -> View -> View
glideTo c d v = v {vGoal = Just (c, d)}

-- | A camera distance that shows a region of half-side h whole: the
-- whole set is a ball, which fits at about 3.1 h (650 for the default
-- 210); a zoom region is filled to its corners, so the camera stands
-- further back, at 5 h, to take in the whole cube.
framing :: Bool -> Double -> Float
framing whole h = realToFrac (if whole then 3.1 * h else 5 * h)

-- | Where a ray (world origin, unit direction) first meets the set in a
-- field: in Surfaces mode the innermost (solid) surface, if the ray hits
-- it; with the volume coloured by star, the first basin boundary; with
-- it coloured by escape time, or when nothing else is hit, the point of
-- steepest change in escape time along the ray inside the escape radius,
-- which is where the glowing sheets (and the fine structure) are.
pickInField :: RenderJob -> Field -> (V3, V3) -> Maybe V3
pickInField job f (o, dir) = do
  (t0, t1) <- rayBox (fieldBounds f) o dir
  let n = fieldCube f
      box = fieldBounds f
      cell = 2 * boxHalf box / fromIntegral (n - 1)
      ts = takeWhile (<= t1) [t0, t0 + 0.5 * cell ..]
      fp = jobParms job
      com = centerOfMass (jobStars job)
      cutoff = escapeRadius fp * 0.95
      at t = o ^+^ t *^ dir
      idx p = do
        let Bounds lo _ = box
            V3 x y z = (p ^-^ lo) ^/ cell
            r a = max 0 (min (n - 1) (round a))
        pure (r x, r y, r z)
      val (i, j, k) = realToFrac (fieldIters f VU.! linearIndex n (cl i, cl j, cl k)) :: Double
      basin (i, j, k) = fieldBasins f VU.! linearIndex n (cl i, cl j, cl k)
      cl = max 0 . min (n - 1)
      grad (i, j, k) =
        let gx = val (i + 1, j, k) - val (i - 1, j, k)
            gy = val (i, j + 1, k) - val (i, j - 1, k)
            gz = val (i, j, k + 1) - val (i, j, k - 1)
         in gx * gx + gy * gy + gz * gz
      samples = [(at t, ix) | t <- ts, norm (at t ^-^ com) < cutoff, Just ix <- [idx (at t)]]
      levels = isoLevels fp (max 1 (min maxSurfaces (jobSurfaces job)))
      inner = if null levels then fromIntegral (iterLimit fp) else last levels
      firstWhere p = listToMaybe [pt | (pt, ix) <- samples, p ix]
      steepest = case samples of
        [] -> Nothing
        _ ->
          let (g, pt) = maximumBy (comparing fst) [(grad ix, pt') | (pt', ix) <- samples]
           in if g > 0 then Just pt else Nothing
      byMode = case (jobMode job, jobColouring job, samples) of
        (Surfaces, _, _) -> firstWhere (\ix -> val ix >= inner)
        (Volume, ByStar, (_, ix0) : _) -> firstWhere (\ix -> basin ix /= basin ix0)
        _ -> Nothing
  case byMode of
    Just p -> Just p
    Nothing -> steepest

-- | Where a ray enters and leaves a box (distances along it), if it
-- passes through at all in front of its origin.
rayBox :: Bounds -> V3 -> V3 -> Maybe (Double, Double)
rayBox (Bounds (V3 lx ly lz) (V3 hx hy hz)) (V3 ox oy oz) (V3 dx dy dz) =
  if tMax >= max 0 tMin then Just (max 0 tMin, tMax) else Nothing
  where
    slab lo hi o d
      | abs d < 1e-12 = if o >= lo && o <= hi then (-1 / 0, 1 / 0) else (1 / 0, -1 / 0)
      | otherwise = let a = (lo - o) / d; b = (hi - o) / d in (min a b, max a b)
    (ax, bx) = slab lx hx ox dx
    (ay, by) = slab ly hy oy dy
    (az, bz) = slab lz hz oz dz
    tMin = maximum [ax, ay, az]
    tMax = minimum [bx, by, bz]

-- * 2D slices -------------------------------------------------------------

-- | Take a slice: the plane facing the camera, through the zoom box if
-- one is placed (sized to it) or else through the centre of the current
-- region (sized to that), sent to the slice window, opened if need be.
takeSlice :: View -> IO View
takeSlice v = case vJob v of
  Nothing -> pure v
  Just job -> do
    let cur = currentRegion v job
        (c, h) = case focusRegion v job of
          Just f -> (rgCentre f, rgHalf f)
          Nothing -> (vCentre v, rgHalf cur)
        -- facing the camera: as if seen from the camera's direction
        plane = planeFacing (c ^+^ camPos (vCam v)) c h
    sendSlice v {vSlice = Just plane, vSliceDirty = False}

-- | If a slice is showing, send it again with the current stars, field
-- and colours (after the config window changed them, say).
resendSlice :: View -> IO View
resendSlice v
  | isJust (vSlice v) && isJust (vSliceOut v) = sendSlice v
  | otherwise = pure v

-- | Send the current slice to the slice window, starting the window if
-- it isn't open (or was closed: then the write fails, and we start a
-- new one and try once more).
sendSlice :: View -> IO View
sendSlice = sendSliceAt Nothing

-- | 'sendSlice', telling the slice window where to be within the slice
-- (a loaded state's zoom, pan and colouring there).
sendSliceAt :: Maybe SliceWindowState -> View -> IO View
sendSliceAt startAt v = case (vJob v, vSlice v) of
  (Just job, Just plane) -> do
    let sj = SliceJob (jobStars job) (jobParms job) plane (jobColouring job) (showRamp (vRamp v)) startAt
    out <- maybe spawnSliceWindow (pure . Just) (vSliceOut v)
    ok <- maybe (pure False) (\h -> trySend h sj) out
    if ok
      then pure v {vSliceOut = out, vSliceSent = Just sj}
      else do
        mapM_ (\h -> void (try (hClose h) :: IO (Either IOException ()))) out
        fresh <- spawnSliceWindow
        ok2 <- maybe (pure False) (\h -> trySend h sj) fresh
        pure $
          if ok2
            then v {vSliceOut = fresh, vSliceSent = Just sj}
            else note "Could not open the slice window." v {vSliceOut = Nothing, vSliceSent = Nothing}
  _ -> pure v
  where
    trySend h sj = do
      r <- try (hPutStrLn h (encodeSliceJob sj) >> hFlush h)
      pure $ case r of
        Right () -> True
        Left (_ :: IOException) -> False

-- | Where the slice window keeps its view (zoom, pan, colouring) for
-- this window to save: one file per MGS window, in the temporary folder.
sliceStateFile :: IO FilePath
sliceStateFile = do
  pid <- getProcessID
  tmp <- getTemporaryDirectory
  pure (tmp </> ("mgs-slice-" ++ show pid ++ ".state"))

-- | Start the slice window (@mgs --slice FILE@) with a pipe to it.
spawnSliceWindow :: IO (Maybe Handle)
spawnSliceWindow = do
  exe <- getExecutablePath
  -- close_fds: so it sees end-of-input when this window closes
  state <- sliceStateFile
  r <- try (createProcess (proc exe ["--slice", state]) {std_in = CreatePipe, close_fds = True})
  case r of
    Right (Just h, _, _, ph) -> do
      hSetBuffering h LineBuffering
      -- once it closes, its saved view is stale: remove it, so a save
      -- doesn't record a slice window that isn't there
      void . forkIO $ do
        void (waitForProcess ph)
        void (try (removeFile state) :: IO (Either IOException ()))
      pure (Just h)
    Right _ -> pure Nothing
    Left (_ :: IOException) -> pure Nothing

-- | (Re)start the worker on the current job with the current colours,
-- under a fresh run id; anything still arriving from the old run is
-- dropped by id.
restart :: Shared -> View -> IO View
restart st v = case vJob v of
  Nothing -> pure v
  Just job -> do
    -- killThread waits until the target takes the exception; do that
    -- waiting on another thread so drawing never stalls
    mapM_ (void . forkIO . killThread) (vWorker v)
    let rid = vRuns v + 1
    tid <-
      forkIO
        (worker (handoff st) (fieldCache st) (gpuRequests st) (gpuAvailable (vGpu v)) (vRamp v) rid (currentRegion v job) job)
    pure v {vRuns = rid, vJobId = rid, vWorker = Just tid, vBusy = True}

-- | Advance graphics-card field work: start on the worker's request if
-- idle (dropping requests from a superseded job), or compute more
-- slices of the current one, within about 12 ms a frame. A finished
-- field goes back to the waiting worker.
serveGpu :: Shared -> Window -> View -> IO View
serveGpu st window v = case vRun v of
  Nothing -> do
    req <- tryTakeMVar (gpuRequests st)
    case req of
      Just r | frJob r == vJobId v -> do
        (gpu, run) <- startRun window (vGpu v) r
        pure v {vGpu = gpu, vRun = Just run}
      _ -> pure v
  Just run
    | frJob (runRequest run) /= vJobId v -> pure v {vRun = Nothing}
    | otherwise -> do
        step <- stepRun window (vGpu v) run 0.012
        case step of
          Left run' -> pure v {vRun = Just run'}
          Right field -> do
            _ <- tryPutMVar (frReply (runRequest run)) field
            pure v {vRun = Nothing}

-- | Take one surface from the worker. Surfaces of a stale job are
-- dropped; a surface of a new pass starts a fresh staging area (freeing
-- any half-uploaded older pass); a pass's last surface puts the whole
-- pass on screen in place of the old one.
receive :: View -> Chunk -> IO View
receive v ch
  | chJob ch /= vJobId v = pure v
  | otherwise = do
      let key = (chJob ch, chDetail ch)
      staging <- case vStaging v of
        Just s | stKey s == key -> pure s
        old -> do
          mapM_ (unloadStaged . stSurfaces) old
          pure (Staging key (chRegion ch) 0 [])
      surf <- uploadSurface (chPieces ch)
      let tris = stTris staging + sum [VS.length p `div` wordsPerTri | p <- chPieces ch]
          staged = (chIndex ch, chSolid ch, surf) : stSurfaces staging
      if length staged < chCount ch
        then pure v {vStaging = Just staging {stTris = tris, stSurfaces = staged}}
        else do
          mapM_ (unloadSurface . snd) (vSurfaces v)
          mapM_ unloadVolume (vVolume v)
          pure
            v
              { vVolume = Nothing
              , vSurfaces = [(solid, s) | (_, solid, Just s) <- sortOn (\(ix, _, _) -> ix) staged]
              , vShownBox = Just (stRegion staging)
              , vShown = Just (chDetail ch, tris)
              , vBusy = not (chLastPass ch)
              , vStaging = Nothing
              }
  where
    unloadStaged ss = mapM_ unloadSurface [s | (_, _, Just s) <- ss]

-- | Take one slice stack from the worker, the volume-mode counterpart
-- of 'receive': once all three axes of a pass are up, it replaces
-- whatever is on screen (an older volume, or surfaces).
receiveVolume :: View -> VolChunk -> IO View
receiveVolume v vc
  | vcJob vc /= vJobId v = pure v
  | otherwise = do
      let key = (vcJob vc, vcDetail vc)
      staging <- case vVolStaging v of
        Just s | vsKey s == key -> pure s
        old -> do
          mapM_ dropStaging old
          pure (VolStaging key [] Nothing)
      continueVolume v {vVolStaging = Just staging {vsPending = Just (vc, 0, [])}}

-- | Is a slice stack still part-way up? (No new chunk is taken until it
-- is done, so the worker waits, and only one stack sits in RAM.)
uploading :: View -> Bool
uploading v = maybe False (isJust . vsPending) (vVolStaging v)

-- | Free a part-built volume, pending uploads and all.
dropStaging :: VolStaging -> IO ()
dropStaging s = do
  mapM_ (unloadSlices . snd) (vsStacks s)
  mapM_ (\(_, _, ids) -> unloadSlices ids) (vsPending s)

-- | Upload more of the pending stack, about 4 ms worth (just one slice
-- while the camera is dragged); when the stack is done, file it, and
-- when all three are, put the volume on screen.
continueVolume :: View -> IO View
continueVolume v = case vVolStaging v of
  Just staging
    | Just (vc, next, ids) <- vsPending staging ->
        if vcJob vc /= vJobId v
          then do
            dropStaging staging
            pure v {vVolStaging = Nothing}
          else do
            quick <- orbitDragging
            t0 <- getMonotonicTime
            let n = vcDetail vc
                go s acc = do
                  tid <- uploadSlice n (vcPixels vc) s
                  t <- getMonotonicTime
                  let acc' = tid : acc
                  if s + 1 < n && not quick && t - t0 < 0.004
                    then go (s + 1) acc'
                    else pure (s + 1, acc')
            (next', ids') <- go next ids
            if next' < n
              then pure v {vVolStaging = Just staging {vsPending = Just (vc, next', ids')}}
              else finishStack v staging {vsPending = Nothing} vc (reverse ids')
  _ -> pure v

finishStack :: View -> VolStaging -> VolChunk -> [Integer] -> IO View
finishStack v staging vc ids = do
      let n = vcDetail vc
          stacks = (vcAxis vc, ids) : vsStacks staging
      case (lookup 0 stacks, lookup 1 stacks, lookup 2 stacks) of
        (Just xs, Just ys, Just zs) -> do
          mapM_ (unloadSurface . snd) (vSurfaces v)
          mapM_ unloadVolume (vVolume v)
          let Bounds lo hi = vcBox vc
          pure
            v
              { vVolume = Just (Slices lo hi n xs ys zs (vcEscape vc))
              , vShownBox = Just (vcRegion vc)
              , vSurfaces = []
              , vShown = Just (n, 0)
              , vBusy = not (vcLastPass vc)
              , vVolStaging = Nothing
              }
        _ -> pure v {vVolStaging = Just staging {vsStacks = stacks}}


background, gridColour, textColour, focusColour, sliceColour :: Color
focusColour = rgb 255 210 80
sliceColour = rgb 90 220 255
background = rgb 0 0 0
gridColour = rgb 70 70 110
textColour = rgb 220 220 220

-- | The twelve edges of a region, turned as it is.
regionWires :: (V3 -> V3) -> Region -> Color -> IO ()
regionWires rel r colour =
  forM_ edges $ \(a, b) -> line3D (corner a) (corner b) colour
  where
    h = rgHalf r
    corner (x, y, z) = rel (rgCentre r ^+^ rotate (rgRot r) (V3 (x * h) (y * h) (z * h)))
    signs = [-1, 1]
    edges =
      [((-1, y, z), (1, y, z)) | y <- signs, z <- signs]
        ++ [((x, -1, z), (x, 1, z)) | x <- signs, z <- signs]
        ++ [((x, y, -1), (x, y, 1)) | x <- signs, y <- signs]

-- | The scene, in camera space: everything is drawn relative to the
-- point the camera orbits ('vCentre').
drawView :: View -> IO ()
drawView v = do
  let rel p = p ^-^ vCentre v
  -- for reference (toggled by the button or C): the world cube the stars
  -- live in, or, zoomed in, the region being computed
  when (vShowCube v) $ case (vZoom v, vJob v) of
    ([], _) -> wireBox (rel zeroV) (2 * worldRange) gridColour
    (_, Just job) -> regionWires rel (currentRegion v job) gridColour
    _ -> pure ()
  -- the zoom box, where the next zoom will go, with ticks along its axes
  -- so its turn shows
  forM_ (vJob v >>= focusRegion v) $ \f -> do
    regionWires rel f focusColour
    let p = rgCentre f
        h = rgHalf f
        tick a = line3D (rel p) (rel (p ^+^ (0.5 * h) *^ rotate (rgRot f) a)) focusColour
    mapM_ tick [V3 1 0 0, V3 0 1 0, V3 0 0 1]
  -- the last 2D slice taken
  forM_ (vSlice v) $ \pl -> do
    let cs = map rel (planeCorners pl)
    sequence_ (zipWith (\a b -> line3D a b sliceColour) cs (drop 1 cs ++ take 1 cs))
    line3D (rel (planePoint pl (-1) 0)) (rel (planePoint pl 1 0)) sliceColour
    line3D (rel (planePoint pl 0 (-1))) (rel (planePoint pl 0 1)) sliceColour
  let light = lightDir (vCam v)
      stars = if vShowStars v then maybe [] jobStars (vJob v) else []
      mat = vMat v
  -- with the volume coloured by basin, each star wears its basin's colour
  let byBasin = isJust (vVolume v) && fmap jobColouring (vJob v) == Just ByStar
      starColour ix (Star m _) = if byBasin then basinColour ix else massColour m
      coloured = zip (zipWith starColour [0 ..] stars) stars
  forM_ coloured $ \(c, Star _ p) -> litSphere light (rel p) 2.5 c
  -- surfaces are stored relative to their region's centre, in its
  -- turned frame
  let (rot, off) = maybe (identityRot, zeroV) (\r -> (rgRot r, rel (rgCentre r))) (vShownBox v)
  opaqueSurfaces $ mapM_ (drawSurfaceOriented mat rot off . snd) (filter fst (vSurfaces v))
  -- inner shells first, so the outer ones blend over them
  translucentSurfaces $ mapM_ (drawSurfaceOriented mat rot off . snd) (filter (not . fst) (vSurfaces v))
  -- without a float buffer, draw the volume straight in (it will be
  -- darker on fine grids: see 'Accum')
  case vAccum v of
    Nothing -> mapM_ (drawVolume (vVolShader v) (vDragging v) (camPos (vCam v)) (vCentre v) rot) (vVolume v)
    Just _ -> pure ()
  glowPass $ forM_ coloured $ \(c, Star _ p) -> glow (rel p) 2.5 0.8 c

hud :: View -> IO ()
hud v = do
  let status = case (vJob v, vShown v) of
        (Nothing, _) -> "Waiting for the config window..."
        (Just _, Nothing) -> "Computing..."
        (Just job, Just (d, tris)) ->
          let what = case vVolume v of
                Just _ -> "volume" :: String
                Nothing -> printf "%d surfaces, %d triangles" (jobSurfaces job) tris
              capped =
                if effectiveDetail job < jobDetail job
                  then printf " (surfaces go up to %d)" surfacesMaxDetail
                  else "" :: String
              zoom =
                if null (vZoom v) then "" else printf "Zoom x%s, " (showZoom (zoomLevel v job)) :: String
              cpu =
                if jobGpu job && not (gpuPrecise (regionBox (currentRegion v job)) (effectiveDetail job))
                  then " (on the CPU: too deep for the graphics card's precision)"
                  else "" :: String
           in printf "%sGrid %d, %s%s%s%s" zoom d what capped
                (if vBusy v then printf ", refining to %d..." (effectiveDetail job) else ("" :: String))
                cpu
  text status 14 12 18 textColour
  text
    "Right-drag: orbit. Wheel: camera. Left-click the set: place zoom box. Z / X / R: zoom in / out / whole set. [ ]: box size. P: 2D slice."
    14 36 14 (rgb 150 150 170)
  text
    "Ctrl + mouse: turn the zoom box.  Ctrl + wheel or middle-drag: size it.  Add Shift for the 2D slice."
    14 96 14 (rgb 150 150 170)
  forM_ (vNote v) $ \(msg, _) -> text msg 14 76 16 focusColour
  -- where the frame time goes, to track down sluggishness
  let yesNo b = if b then "yes" else "no" :: String
      perf =
        printf
          "frame %.1f ms (%.0f fps)   volume redrawn: %s   GPU field: %s   uploading: %s   accum buffer: %s"
          (vFrameMs v)
          (if vFrameMs v > 0 then 1000 / vFrameMs v else 0 :: Double)
          (yesNo (vRedrew v))
          (yesNo (isJust (vRun v)))
          (yesNo (uploading v))
          (yesNo (isJust (vAccum v)))
  text perf 14 56 14 (rgb 150 150 170)

-- | A magnification for the status line: x4, x64, x1.3e5.
showZoom :: Double -> String
showZoom z
  | z < 1e5 = printf "%.0f" z
  | otherwise = printf "%.1e" z
