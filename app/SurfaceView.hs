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
--   * the main (GL) thread uploads each finished pass and draws.
--
-- When the config window closes, our stdin closes and we exit too. A
-- watchdog thread backs that up: if the config process goes away (our
-- parent changes) or a normal exit stalls, it ends the process outright.
module SurfaceView (surfaceMain) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.DeepSeq (force)
import Control.Exception (IOException, catch, evaluate)
import Control.Monad (forM, forM_, void, when)
import Data.IORef
import Data.Maybe (catMaybes)
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)
import System.Exit (ExitCode (ExitSuccess), exitSuccess)
import System.IO (hIsEOF, stdin)
import System.Posix.Process (exitImmediately, getParentProcessID)
import Text.Printf (printf)

import Gfx
import MGS.Config
import MGS.Field
import MGS.March
import MGS.Physics
import MGS.Surface
import MGS.Vec
import Palette

-- | One finished pass: which job and grid it is for, and the surfaces
-- inner first, each flagged opaque or not, as coloured corner triples.
data Pass = Pass
  { passJob :: !Int
  , passDetail :: !Int
  , passFinal :: !Bool
  , passTris :: !Int
  , passLayers :: [(Bool, VS.Vector Float, VS.Vector Word8)]
  -- ^ per surface, inner first: solid?, x y z positions, r g b a colours
  }

-- | Fields already computed, by stars, parameters and grid size, so a
-- change to the number of surfaces (or a return to an earlier detail)
-- reuses them instead of re-running the gravity.
type FieldCache = IORef [(([Star], FieldParms, Int), Field)]

data Shared = Shared
  { latestJob :: IORef (Maybe (Int, RenderJob))
  , inputClosed :: IORef Bool
  , finished :: IORef (Maybe Pass)
  -- ^ the newest finished pass not yet on screen
  , fieldCache :: FieldCache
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
  }

surfaceMain :: IO ()
surfaceMain = do
  st <- Shared <$> newIORef Nothing <*> newIORef False <*> newIORef Nothing <*> newIORef []
  void (forkIO (reader st))
  void (forkIO (watchdog st))
  runWindow 1100 850 "Mitchell Gravity Set: surfaces" (initial st) (stepView st)
  where
    initial _ _ = do
      mat <- loadSurfaceMaterial
      -- further back than the star view: the surfaces reach out to the
      -- escape radius (210 across at the default 200), not just +-100
      pure (View defaultOrbit {orbitDist = 650} mat 0 Nothing Nothing [] Nothing False)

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

-- | Compute every refinement of a job in turn, handing each over as it
-- finishes. A pass only replaces one for the same or an older job, so a
-- stale worker that is still winding down can never hide a newer pass.
worker :: IORef (Maybe Pass) -> FieldCache -> Int -> RenderJob -> IO ()
worker out cache jid job =
  forM_ (zip [1 :: Int ..] steps) $ \(i, d) -> do
    field <- cachedField cache job d
    layers <- evaluate (force (computeLayers job field))
    let tris = sum [VS.length ps `div` 9 | (_, ps, _) <- layers]
        pass = Pass jid d (i == length steps) tris layers
    atomicModifyIORef' out $ \old -> case old of
      Just p | passJob p > jid -> (old, ())
      _ -> (Just pass, ())
  where
    steps = refinements (jobDetail job)

-- | The field for a job at grid size d, from the cache if we have it.
-- The cache only keeps fields for the newest stars and parameters.
cachedField :: FieldCache -> RenderJob -> Int -> IO Field
cachedField cache job d = do
  let key = (jobStars job, jobParms job, d)
      sameSystem ((s, p, _), _) = s == jobStars job && p == jobParms job
  hit <- lookup key <$> readIORef cache
  case hit of
    Just f -> pure f
    Nothing -> do
      -- WHNF of a Field forces its strict, unboxed iteration vector
      f <- evaluate (renderField (jobParms job) (jobStars job) (fieldBox job) d)
      atomicModifyIORef' cache $ \cs -> ((key, f) : take 7 (filter sameSystem cs), ())
      pure f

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
-- packed straight into the vectors the GPU takes.
computeLayers :: RenderJob -> Field -> [(Bool, VS.Vector Float, VS.Vector Word8)]
computeLayers job field = reverse (zipWith layer [0 ..] levels)
  where
    fp = jobParms job
    levels = isoLevels fp (max 1 (min maxSurfaces (jobSurfaces job)))
    k = length levels
    layer :: Int -> Double -> (Bool, VS.Vector Float, VS.Vector Word8)
    layer i lvl =
      let t = if k == 1 then 1 else fromIntegral i / fromIntegral (k - 1)
          inner = i == k - 1
          base = shellColour t
          alpha = byte (if inner then 1 else 0.10 + 0.30 * t)
          tris = isoSurface field lvl
       in ( inner
          , VS.fromList (concatMap positions tris)
          , VS.fromList (concatMap (colours base alpha) tris)
          )
    positions (Tri p0 _ p1 _ p2 _) = concatMap xyz [p0, p1, p2]
    xyz (V3 x y z) = [realToFrac x, realToFrac y, realToFrac z]
    colours base alpha (Tri _ n0 _ n1 _ n2) = concatMap (rgba base alpha) [n0, n1, n2]
    rgba base alpha nv = let RGB r g b = shade base nv in [byte r, byte g, byte b, alpha]
    byte x = fromIntegral (round (255 * clamp01 x) :: Int)

-- | Outermost to innermost: deep blue, violet, teal, green, amber, and
-- a hot gold-white for the set.
shellColour :: Float -> RGB
shellColour =
  ramp
    [ RGB 0.15 0.20 0.85
    , RGB 0.50 0.25 0.90
    , RGB 0.10 0.70 0.80
    , RGB 0.25 0.85 0.40
    , RGB 1.00 0.65 0.15
    , RGB 1.00 0.92 0.70
    ]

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
stepView st _window v0 = do
  closed <- readIORef (inputClosed st)
  when closed exitSuccess
  cam <- updateOrbit (vCam v0)

  -- a newer job: drop the old work and start on the new one
  latest <- readIORef (latestJob st)
  v1 <- case latest of
    Just (jid, job)
      | jid /= vJobId v0 -> do
          -- killThread waits until the target takes the exception; do
          -- that waiting on another thread so drawing never stalls
          mapM_ (void . forkIO . killThread) (vWorker v0)
          tid <- forkIO (worker (finished st) (fieldCache st) jid job)
          pure v0 {vJobId = jid, vJob = Just job, vWorker = Just tid, vBusy = True}
    _ -> pure v0

  -- a finished pass for the current job: swap it onto the GPU
  done <- atomicModifyIORef' (finished st) (\p -> (Nothing, p))
  v2 <- case done of
    Just pass
      | passJob pass == vJobId v1 -> do
          mapM_ (unloadSurface . snd) (vSurfaces v1)
          ups <- forM (passLayers pass) $ \(solid, ps, cs) -> fmap ((,) solid) <$> uploadSurface ps cs
          pure
            v1
              { vSurfaces = catMaybes ups
              , vShown = Just (passDetail pass, passTris pass)
              , vBusy = not (passFinal pass)
              }
    _ -> pure v1

  let v3' = v2 {vCam = cam}
  frame background $ do
    sky cam
    scene3D cam (drawView v3')
    hud v3'
  pure v3'

background, gridColour, textColour :: Color
background = rgb 8 10 22
gridColour = rgb 70 70 110
textColour = rgb 220 220 220

drawView :: View -> IO ()
drawView v = do
  -- the world cube the stars live in, kept for reference; the surfaces
  -- extend past it, out to the escape radius
  boxWires (realToFrac (2 * worldRange)) gridColour
  let light = lightDir (vCam v)
      stars = maybe [] jobStars (vJob v)
      mat = vMat v
  forM_ stars $ \(Star m p) -> litSphere light p 2.5 (massColour m)
  opaqueSurfaces $ mapM_ (drawSurface mat . snd) (filter fst (vSurfaces v))
  -- inner shells first, so the outer ones blend over them
  translucentSurfaces $ mapM_ (drawSurface mat . snd) (filter (not . fst) (vSurfaces v))
  glowPass $ forM_ stars $ \(Star m p) -> glow p 2.5 0.8 (massColour m)

hud :: View -> IO ()
hud v = do
  let status = case (vJob v, vShown v) of
        (Nothing, _) -> "Waiting for the config window..."
        (Just _, Nothing) -> "Computing..."
        (Just job, Just (d, tris)) ->
          printf "Grid %d, %d surfaces, %d triangles%s" d (jobSurfaces job) tris $
            if vBusy v then printf ", refining to %d..." (jobDetail job) else ("" :: String)
  text status 14 12 18 textColour
  text "Right-drag to orbit, wheel to zoom. Controls are in the config window." 14 36 14 (rgb 150 150 170)
