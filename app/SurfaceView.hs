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
import Data.List (sortOn)
import Data.Maybe (isJust)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Bits (shiftL, (.|.))
import Data.Word (Word32)
import GHC.Clock (getMonotonicTime)
import GHC.Float (castFloatToWord32)
import System.Directory (XdgDirectory (XdgConfig), createDirectoryIfMissing, getXdgDirectory)
import System.Exit (ExitCode (ExitSuccess), exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.IO (hIsEOF, stdin)
import System.Posix.Process (exitImmediately, getParentProcessID)
import Text.Printf (printf)

import Gfx
import GpuField
import MGS.Config
import MGS.Field
import MGS.March
import MGS.Physics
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
  , stTris :: !Int
  , stSurfaces :: [(Int, Bool, Maybe Surface)]
  }

-- | Fields already computed, by stars, parameters and grid size, so a
-- change to the number of surfaces (or a return to an earlier detail)
-- reuses them instead of re-running the gravity. Only the final-detail
-- field of the newest job is kept (67 MB at 256 per side); coarse ones
-- are cheap to recompute and are skipped anyway when the final one is
-- cached.
type FieldCache = IORef [(([Star], FieldParms, Int), Field)]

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
  -- ^ draw the +-100 reference cube?
  , vShowStars :: !Bool
  -- ^ draw the stars?
  , vDragging :: !Bool
  -- ^ is the camera being dragged this frame?
  , vAccum :: Maybe Accum
  -- ^ where volume slices are added up before going on screen
  , vAccumKey :: Maybe (OrbitCam, Int, Int, Bool, [Integer], [RGB])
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
  st <- Shared <$> newIORef Nothing <*> newIORef False <*> newEmptyMVar <*> newIORef [] <*> newEmptyMVar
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

-- | Read job lines until stdin closes, keeping only the newest.
reader :: Shared -> IO ()
reader st = loop `catch` \(_ :: IOException) -> writeIORef (inputClosed st) True
  where
    loop = do
      eof <- hIsEOF stdin
      if eof
        then writeIORef (inputClosed st) True
        else do
          line <- getLine
          forM_ (decodeJob line) $ \job ->
            atomicModifyIORef' (latestJob st) $ \old ->
              (Just (maybe 1 ((+ 1) . fst) old, job), ())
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
worker :: MVar Handoff -> FieldCache -> MVar FieldRequest -> Bool -> [RGB] -> Int -> RenderJob -> IO ()
worker out cache gpuQ useGpu stops jid job = do
  -- with the final field cached (the surfaces, colours or mode changed,
  -- say), skip most coarse passes, but still show one quick one first,
  -- so something appears at once even when the final pass is slow
  final <- lookup (cacheKey job finalDetail) <$> readIORef cache
  let full = refinements (effectiveDetail job)
      steps = case final of
        Nothing -> full
        Just _ -> filter (\d -> d == 64 || d == finalDetail) full
  forM_ (zip [1 :: Int ..] steps) $ \(i, d) -> do
    raw <- cachedField cache (computeField gpuQ useGpu jid job) job d (d == finalDetail)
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
        let (count, surfaceAt) = computeLayers stops job field
        forM_ [0 .. count - 1] $ \si -> do
          let (solid, lazyPieces) = surfaceAt si
          pieces <- evaluate (force lazyPieces)
          putMVar out (HSurface (Chunk jid d lastPass si count solid pieces))
      Volume -> do
        voxels <- evaluate (volumeVoxels job field)
        forM_ [2, 0, 1] $ \axis -> do
          pixels <- evaluate (volumeStack axis d voxels)
          putMVar out (HVolume (VolChunk jid d lastPass axis (fieldBounds field) (jobColouring job == ByEscape) pixels))
  where
    finalDetail = last (refinements (effectiveDetail job))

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

cacheKey :: RenderJob -> Int -> ([Star], FieldParms, Int)
cacheKey job d = (jobStars job, jobParms job, d)

-- | The field for a job at grid size d, from the cache if we have it.
-- The cache only keeps fields for the newest stars and parameters.
cachedField :: FieldCache -> (Int -> IO Field) -> RenderJob -> Int -> Bool -> IO Field
cachedField cache compute job d keep = do
  let key = cacheKey job d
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
computeField :: MVar FieldRequest -> Bool -> Int -> RenderJob -> Int -> IO Field
computeField gpuQ useGpu jid job d
  | useGpu && jobGpu job = do
      reply <- newEmptyMVar
      putMVar gpuQ (FieldRequest jid (jobParms job) (jobStars job) (fieldBox job) d reply)
      takeMVar reply
  | otherwise =
      -- WHNF of a Field forces its strict, unboxed vectors
      evaluate (renderField (jobParms job) (jobStars job) (fieldBox job) d)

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
computeLayers :: [RGB] -> RenderJob -> Field -> (Int, Int -> (Bool, [VS.Vector Word32]))
computeLayers stops job field = (k, \si -> layer (k - 1 - si) (levels !! (k - 1 - si)))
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
    vertex base alpha (V3 x y z) nv =
      let RGB r g b = shade base nv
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
          }
  closed <- readIORef (inputClosed st)
  when closed exitSuccess
  cam <- updateOrbit (vCam v0)

  -- a newer job: drop the old work and start on the new one
  latest <- readIORef (latestJob st)
  v1 <- case latest of
    Just (jid, job)
      | jid /= vSeenJob v0 -> restart st v0 {vSeenJob = jid, vJob = Just job}
    _ -> pure v0

  -- graphics-card field work for the worker, a time budget per frame,
  -- paused while the camera is dragged so dragging stays smooth
  dragNow <- orbitDragging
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
      let k = (cam, round sw, round sh, dragNow, take 1 (slZ vol), liveStops)
      when (Just k /= vAccumKey v2) $
        accumulate a cam (drawVolume (vVolShader v2) dragNow (camPos cam) vol)
      pure (Just k)
    _ -> pure Nothing
  let v3' =
        v2
          { vCam = cam
          , vDragging = dragNow
          , vAccum = acc
          , vAccumKey = key
          , vRedrew = key /= vAccumKey v2
          , vShaderRamp = liveStops
          }
  -- plain black behind the set: no sky gradient, nebulae or
  -- background stars here, so nothing competes with the glow
  cubeKey <- cubeKeyPressed
  starsKey <- starsKeyPressed
  (cubeClick, starsClick, coloursClick, dialog, bright) <- frame background $ do
    scene3D cam (drawView v3')
    -- then add the volume's buffer over the scene, with exposure: the
    -- glowing sheets are a voxel or two thick at any grid, and each
    -- slice is scaled by 128/n, so finer grids come out darker in
    -- proportion; the exposure makes up for that, times the slider
    case (vVolume v3', vAccum v3') of
      (Just vol, Just a) ->
        composite window (vComp v3') (1.5 * vBrightness v3' * max 1 (fromIntegral (slN vol) / 128)) a
      _ -> pure ()
    hud v3'
    (w, _) <- screenSize
    c <- button (w - 130) 10 120 26 (if vShowCube v3' then "Hide cube (C)" else "Show cube (C)")
    s <- button (w - 130) 42 120 26 (if vShowStars v3' then "Hide stars (S)" else "Show stars (S)")
    p <- button (w - 130) 74 120 26 "Colours..."
    -- brightness, on a log scale from x0.25 to x8
    text (printf "Brightness x%.2f" (vBrightness v3')) (w - 130) 108 12 textColour
    lb <- slider (w - 130) 124 120 14 (-2) 3 (logBase 2 (vBrightness v3'))
    -- the colour dialogue, while open
    d <- traverse rampDialog (vEdit v3')
    pure (c, s, p, d, 2 ** lb)
  let v4 =
        v3'
          { vShowCube = vShowCube v3' /= (cubeKey || cubeClick)
          , vShowStars = vShowStars v3' /= (starsKey || starsClick)
          , vBrightness = bright
          }
  case (dialog, vEdit v4) of
    -- the button opens it (or closes it again)
    _ | coloursClick ->
      pure v4 {vEdit = maybe (Just (RampEdit (vRamp v4) 0)) (const Nothing) (vEdit v4)}
    (Just (ed, action), Just _) -> case action of
      RampNone -> pure v4 {vEdit = Just ed}
      RampClose -> pure v4 {vEdit = Nothing}
      RampReset -> pure v4 {vEdit = Just (RampEdit defaultEscapeRamp 0)}
      RampApply -> do
        -- keep the ramp for next time. A volume already shows it (the
        -- shader colours it as drawn); surfaces have their colours baked
        -- into the triangles, so those are redone (the field is cached)
        saveRamp (reStops ed)
        let v5 = v4 {vEdit = Just ed, vRamp = reStops ed}
        if fmap jobMode (vJob v5) == Just Surfaces then restart st v5 else pure v5
    _ -> pure v4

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
        (worker (handoff st) (fieldCache st) (gpuRequests st) (gpuAvailable (vGpu v)) (vRamp v) rid job)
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
          pure (Staging key 0 [])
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
              , vSurfaces = []
              , vShown = Just (n, 0)
              , vBusy = not (vcLastPass vc)
              , vVolStaging = Nothing
              }
        _ -> pure v {vVolStaging = Just staging {vsStacks = stacks}}


background, gridColour, textColour :: Color
background = rgb 0 0 0
gridColour = rgb 70 70 110
textColour = rgb 220 220 220

drawView :: View -> IO ()
drawView v = do
  -- the world cube the stars live in, kept for reference (toggled by
  -- the button or C); the set extends past it, out to the escape radius
  when (vShowCube v) $ boxWires (realToFrac (2 * worldRange)) gridColour
  let light = lightDir (vCam v)
      stars = if vShowStars v then maybe [] jobStars (vJob v) else []
      mat = vMat v
  -- with the volume coloured by basin, each star wears its basin's colour
  let byBasin = isJust (vVolume v) && fmap jobColouring (vJob v) == Just ByStar
      starColour ix (Star m _) = if byBasin then basinColour ix else massColour m
      coloured = zip (zipWith starColour [0 ..] stars) stars
  forM_ coloured $ \(c, Star _ p) -> litSphere light p 2.5 c
  opaqueSurfaces $ mapM_ (drawSurface mat . snd) (filter fst (vSurfaces v))
  -- inner shells first, so the outer ones blend over them
  translucentSurfaces $ mapM_ (drawSurface mat . snd) (filter (not . fst) (vSurfaces v))
  -- without a float buffer, draw the volume straight in (it will be
  -- darker on fine grids: see 'Accum')
  case vAccum v of
    Nothing -> mapM_ (drawVolume (vVolShader v) (vDragging v) (camPos (vCam v))) (vVolume v)
    Just _ -> pure ()
  glowPass $ forM_ coloured $ \(c, Star _ p) -> glow p 2.5 0.8 c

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
           in printf "Grid %d, %s%s%s" d what capped $
                if vBusy v then printf ", refining to %d..." (effectiveDetail job) else ("" :: String)
  text status 14 12 18 textColour
  text "Right-drag to orbit, wheel to zoom. Controls are in the config window." 14 36 14 (rgb 150 150 170)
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
