-- | The slice window: a flat cut through the Mitchell Gravity Set, at
-- whatever angle the surface window's camera was looking when the slice
-- was taken, computed straight from the gravity at the window's own
-- pixel resolution ('MGS.Slice.sliceField'), in double precision.
--
-- It runs as a third process (@mgs --slice@), started by the surface
-- window, which writes a 'SliceJob' line to our stdin for each slice
-- (and again when the stars or field change). Like the surface window
-- it computes coarse first, a worker thread that is killed and restarted
-- whenever the view changes, and the GL thread showing each pass as it
-- comes. In between passes the last picture is stretched and moved to
-- match, so panning and zooming answer at once.
--
-- The slice can be explored on its own: the wheel zooms in and out at
-- the mouse, a left drag pans, R goes back to the slice as it was sent,
-- M switches between colouring by escape time and by closest star.
--
-- While single-precision floats can tell neighbouring pixels apart, the
-- slice is computed on the graphics card (by the GL thread, a band of
-- rows at a time within a time budget per frame, like the 3D field);
-- deeper than that, on the CPU in double precision.
module SliceView (sliceMain) where

import Control.Concurrent (MVar, ThreadId, forkIO, killThread, newEmptyMVar, putMVar, threadDelay, tryTakeMVar)
import Control.Exception (IOException, catch, evaluate, try)
import Control.Monad (forM_, void, when)
import Data.Bits (shiftL, (.|.))
import Data.IORef
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word8)
import System.Directory (renameFile)
import System.Exit (ExitCode (ExitSuccess), exitSuccess)
import System.IO (hIsEOF, hPutStrLn, stderr, stdin)
import System.Posix.Process (exitImmediately, getParentProcessID)
import Text.Printf (printf)

import Gfx
import GpuField
import MGS.Physics
import MGS.Slice
import MGS.Surface (Colouring (..))
import MGS.Vec
import Palette

-- | One finished pass: which run, its size in pixels, the plane it
-- shows, and its pixels.
data Pass = Pass
  { paRun :: !Int
  , paW :: !Int
  , paH :: !Int
  , paPlane :: !SlicePlane
  , paLast :: !Bool
  , paPixels :: !(VS.Vector Word32)
  }

data Shared = Shared
  { latestJob :: IORef (Maybe (Int, SliceJob))
  , inputClosed :: IORef Bool
  , passes :: MVar Pass
  , statePath :: Maybe FilePath
  -- ^ where to keep 'SliceWindowState' up to date, for the MGS window
  -- to save
  , takenJob :: IORef Int
  -- ^ the newest job the frame loop has taken
  }

data View = View
  { vJob :: Maybe SliceJob
  , vSeen :: !Int
  , vPlane :: Maybe SlicePlane
  -- ^ the plane on screen, after any panning and zooming here
  , vColouring :: Maybe Colouring
  -- ^ M's choice, overriding the surface window's
  , vRun :: !Int
  , vWorker :: Maybe ThreadId
  , vImage :: Maybe (ImageTex, SlicePlane)
  -- ^ the newest pass on the GPU, and the plane it shows
  , vBusy :: !Bool
  , vRes :: !(Int, Int)
  -- ^ resolution of the pass on screen
  , vSize :: !(Int, Int)
  -- ^ the window size the current run is for
  , vDrag :: Maybe (Float, Float)
  -- ^ where a left drag started, while one is going on
  , vGpu :: GpuSlice
  , vGpuRun :: Maybe GpuPasses
  -- ^ passes still to compute on the graphics card, for the current run
  , vOnGpu :: !Bool
  -- ^ is the current run on the graphics card?
  }

-- | A run on the graphics card: what it is for, the passes (pixel
-- scale) still to do, and the one under way.
data GpuPasses = GpuPasses
  { gpRun :: !Int
  , gpJob :: SliceJob
  , gpColouring :: !Colouring
  , gpPlane :: !SlicePlane
  , gpSize :: !(Int, Int)
  , gpScales :: [Int]
  , gpCurrent :: Maybe (Int, SliceRun)
  }

-- | Run the slice window. With a path, it keeps its current view (plane
-- and colouring) written there, so a saved state can include it.
sliceMain :: Maybe FilePath -> IO ()
sliceMain path = do
  st <- Shared <$> newIORef Nothing <*> newIORef False <*> newEmptyMVar <*> pure path <*> newIORef 0
  void (forkIO (reader st))
  void (forkIO (watchdog st))
  runWindow 820 820 "MGS 2D slice" (\_ -> initial) (stepView st)
  where
    initial = do
      gpu <- loadGpuSlice
      pure (View Nothing 0 Nothing Nothing 0 Nothing Nothing False (0, 0) (0, 0) Nothing gpu Nothing False)

reader :: Shared -> IO ()
reader st = loop `catch` \(_ :: IOException) -> writeIORef (inputClosed st) True
  where
    loop = do
      eof <- hIsEOF stdin
      if eof
        then writeIORef (inputClosed st) True
        else do
          line <- getLine
          taken <- readIORef (takenJob st)
          forM_ (decodeSliceJob line) $ \job ->
            atomicModifyIORef' (latestJob st) $ \old ->
              let jid = maybe 1 ((+ 1) . fst) old
                  -- only the newest job is kept, so a loaded view must not
                  -- be lost to a plain resend of the same slice that
                  -- arrives before the frame loop took it (a new window
                  -- takes a moment to start)
                  carried = case old of
                    Just (oid, oj)
                      | oid > taken
                      , Nothing <- sjStartAt job
                      , Just s <- sjStartAt oj
                      , sjPlane oj == sjPlane job ->
                          job {sjStartAt = Just s}
                    _ -> job
               in (Just (jid, carried), ())
          loop

-- | As in the surface window: leave if our parent goes, or if stdin has
-- closed and the frame loop hasn't exited within a couple of seconds.
watchdog :: Shared -> IO ()
watchdog st = do
  parent <- getParentProcessID
  let loop ticks = do
        threadDelay 500000
        now <- getParentProcessID
        closed <- readIORef (inputClosed st)
        let ticks' = if closed then ticks + 1 else 0 :: Int
        if now /= parent || ticks' >= 4 then exitImmediately ExitSuccess else loop ticks'
  loop 0

-- | Compute the slice at 1/8, 1/4, 1/2 and then full window resolution,
-- handing each pass over as it is done.
worker :: MVar Pass -> Int -> SliceJob -> Colouring -> SlicePlane -> (Int, Int) -> IO ()
worker out rid job colouring plane (w, h) =
  forM_ (zip [1 :: Int ..] scales) $ \(i, s) -> do
    let pw = max 1 ((w + s - 1) `div` s)
        ph = max 1 ((h + s - 1) `div` s)
        (iters, basins) = sliceField (sjParms job) (sjStars job) plane pw ph
    pixels <- evaluate (colourise job colouring iters basins)
    putMVar out (Pass rid pw ph plane (i == length scales) pixels)
  where
    scales = [8, 4, 2, 1] :: [Int]

-- | Pixel colours. By escape time: the surface window's ramp, at the
-- same log scale (t squared, as the volume uses), so the slice matches
-- the 3D view. By star: each point in the colour of the star it came
-- closest to, darker the sooner it escaped.
colourise :: SliceJob -> Colouring -> VU.Vector Float -> VU.Vector Word8 -> VS.Vector Word32
colourise job colouring iters basins = VS.generate (VU.length iters) pixel
  where
    lim = fromIntegral (iterLimit (sjParms job)) :: Float
    stops = fromMaybe defaultEscapeRamp (readRamp (sjRamp job))
    pixel o =
      let v = iters VU.! o
          t = log (1 + max 0 v) / log (1 + lim)
          RGB r g b = case colouring of
            ByEscape -> ramp stops (t * t)
            ByStar -> scale (0.15 + 0.85 * sqrt t) (basinColour (fromIntegral (basins VU.! o)))
       in rgba r g b
    rgba r g b = byte r .|. (byte g `shiftL` 8) .|. (byte b `shiftL` 16) .|. (255 `shiftL` 24)
    byte x = fromIntegral (round (255 * clamp01 x) :: Int) :: Word32

stepView :: Shared -> Window -> View -> IO View
stepView st window v0 = do
  closed <- readIORef (inputClosed st)
  when closed exitSuccess
  (sw, sh) <- screenSize
  let size = (round sw, round sh)

  -- a new slice from the surface window replaces whatever is shown;
  -- the same plane again (new stars or colours) keeps any zoom made here
  latest <- readIORef (latestJob st)
  forM_ latest $ \(jid, job) -> when (jid /= vSeen v0) $ do
    writeIORef (takenJob st) jid
    hPutStrLn stderr $ case sjStartAt job of
      Just s ->
        "MGS slice: starting at the saved view, centre "
          ++ show (spCentre (swPlane s)) ++ ", width " ++ show (2 * spHalf (swPlane s))
      Nothing
        | fmap sjPlane (vJob v0) == Just (sjPlane job) -> "MGS slice: same slice again, keeping this view"
        | otherwise -> "MGS slice: new slice, width " ++ show (2 * spHalf (sjPlane job))
  let v1 = case latest of
        Just (jid, job)
          | jid /= vSeen v0 ->
              let samePlane = fmap sjPlane (vJob v0) == Just (sjPlane job)
               in v0
                    { vSeen = jid
                    , vJob = Just job
                    , -- a loaded state says where to be; otherwise a new
                      -- slice starts afresh and the same one keeps the
                      -- zoom made here
                      vPlane = case sjStartAt job of
                        Just s -> Just (swPlane s)
                        Nothing -> if samePlane then vPlane v0 else Just (sjPlane job)
                    , vColouring = case sjStartAt job of
                        Just s -> swColouring s
                        Nothing -> if samePlane then vColouring v0 else Nothing
                    , vSize = (0, 0) -- forces a restart below
                    }
        _ -> v0

  -- the mouse: wheel zooms about the pointer, left drag pans
  (mx, my) <- mousePos
  wheel <- mouseWheel
  down <- leftDown
  rK <- keyPressed 'r'
  mK <- keyPressed 'm'
  inK <- keyPressed '='
  outK <- keyPressed '-'
  let s = realToFrac (max 1 (min sw sh)) :: Double
      -- plane coordinates (each -1 .. 1 across the square) of a pixel
      toPlane (x, y) = ((2 * realToFrac x - realToFrac sw) / s, (realToFrac sh - 2 * realToFrac y) / s)
      (pa, pb) = toPlane (mx, my)
      zoomBy f p = zoomPlaneAt f pa pb p
      dragOffset (x0, y0) = let (a0, b0) = toPlane (x0, y0) in (a0 - pa, b0 - pb)
      plane0 = vPlane v1
      -- where the drag has moved the plane so far (applied on release)
      dragging = fmap (\from -> (from, dragOffset from)) (vDrag v1)
      released = not down && maybe False (const True) (vDrag v1)
      plane1 =
        fmap
          ( \p ->
              let p1 = if wheel /= 0 then zoomBy (1.25 ** realToFrac wheel) p else p
                  p2 = if inK then zoomPlaneAt 2 0 0 p1 else if outK then zoomPlaneAt 0.5 0 0 p1 else p1
                  p3 = case (released, vDrag v1) of
                    (True, Just from) -> let (da, db) = dragOffset from in panPlane da db p2
                    _ -> p2
               in p3
          )
          plane0
      plane2 = if rK then fmap sjPlane (vJob v1) else plane1
      colouring = case vJob v1 of
        Just job | mK -> Just (if effColouring v1 job == ByEscape then ByStar else ByEscape)
        _ -> vColouring v1
      v2 =
        v1
          { vPlane = plane2
          , vColouring = colouring
          , vDrag = if down then Just (fromMaybe (mx, my) (vDrag v1)) else Nothing
          }
      changed = plane2 /= plane0 || colouring /= vColouring v1 || size /= vSize v1
  v3 <- if changed && not down then restart st v2 size else pure v2

  -- graphics-card work for this frame, or a finished pass from the CPU
  (v3g, gpass) <- stepGpu window v3
  pass <- maybe (tryTakeMVar (passes st)) (pure . Just) gpass
  v4 <- case pass of
    Just pa' | paRun pa' == vRun v3g -> do
      img <- uploadImage (paW pa') (paH pa') (paPixels pa')
      mapM_ (unloadImage . fst) (vImage v3g)
      pure v3g {vImage = Just (img, paPlane pa'), vBusy = not (paLast pa'), vRes = (paW pa', paH pa')}
    _ -> pure v3g

  frame (rgb 0 0 0) $ do
    -- the newest picture, placed where its plane falls in the current
    -- view (so a pan or zoom shows straight away, refined after)
    case (vImage v4, vPlane v4) of
      (Just (img, ip), Just p) -> do
        let (ddx, ddy) = case dragging of
              Just (from, _) | down -> (mx - fst from, my - snd from)
              _ -> (0, 0)
            -- the picture's centre, in plane coordinates of the view
            rel = spCentre ip ^-^ spCentre p
            ca = dot rel (spU p) / spHalf p
            cb = dot rel (spV p) / spHalf p
            k = realToFrac (spHalf ip / spHalf p) :: Float
            sF = realToFrac s :: Float
            iw = fromIntegral (itW img)
            ih = fromIntegral (itH img)
            -- the picture spans the window it was made for: its shorter
            -- side covers the square
            spanW = iw / min iw ih * sF * k
            spanH = ih / min iw ih * sF * k
            cx = sw / 2 + realToFrac ca * sF / 2 + ddx
            cy = sh / 2 - realToFrac cb * sF / 2 + ddy
        drawImage img (cx - spanW / 2) (cy - spanH / 2) spanW spanH
      _ -> pure ()
    hud v4 (sw, sh)
  pure v4

effColouring :: View -> SliceJob -> Colouring
effColouring v job = fromMaybe (sjColouring job) (vColouring v)

-- | Start computing the current plane at this window size: on the
-- graphics card when it is precise enough there, else a fresh CPU worker.
restart :: Shared -> View -> (Int, Int) -> IO View
restart st v size@(w, h) = case (vJob v, vPlane v) of
  (Just job, Just plane) -> do
    mapM_ (void . forkIO . killThread) (vWorker v)
    writeState st (SliceWindowState plane (vColouring v))
    let rid = vRun v + 1
        colouring = effColouring v job
    if gpuSliceAvailable (vGpu v) && slicePrecise plane w h
      then
        -- quick: a quarter-resolution pass, then the full one
        pure
          v
            { vRun = rid
            , vWorker = Nothing
            , vGpuRun = Just (GpuPasses rid job colouring plane size [4, 1] Nothing)
            , vOnGpu = True
            , vBusy = True
            , vSize = size
            }
      else do
        tid <- forkIO (worker (passes st) rid job colouring plane size)
        pure v {vRun = rid, vWorker = Just tid, vGpuRun = Nothing, vOnGpu = False, vBusy = True, vSize = size}
  _ -> pure v {vSize = size}

-- | Keep the view written for the MGS window: to a side file first, then
-- renamed, so it never reads half of it.
writeState :: Shared -> SliceWindowState -> IO ()
writeState st s = forM_ (statePath st) $ \path -> do
  r <- try (writeFile (path ++ ".part") (show s) >> renameFile (path ++ ".part") path)
  case r of
    Left (_ :: IOException) -> pure ()
    Right () -> pure ()

-- | Advance graphics-card work by about 12 ms: start the next pass if
-- none is under way, or compute more of the current one. A finished
-- pass is coloured and returned, to be shown like a CPU one.
stepGpu :: Window -> View -> IO (View, Maybe Pass)
stepGpu window v = case vGpuRun v of
  Nothing -> pure (v, Nothing)
  Just gp -> case (gpCurrent gp, gpScales gp) of
    (Nothing, []) -> pure (v {vGpuRun = Nothing}, Nothing)
    (Nothing, s : rest) -> do
      let (w, h) = gpSize gp
          pw = max 1 ((w + s - 1) `div` s)
          ph = max 1 ((h + s - 1) `div` s)
          job = gpJob gp
      (gs, run) <- startSlice window (vGpu v) (sjParms job) (sjStars job) (gpPlane gp) pw ph
      pure (v {vGpu = gs, vGpuRun = Just gp {gpScales = rest, gpCurrent = Just (s, run)}}, Nothing)
    (Just (s, run), rest) -> do
      r <- stepSlice window (vGpu v) run 0.012
      case r of
        Left run' -> pure (v {vGpuRun = Just gp {gpCurrent = Just (s, run')}}, Nothing)
        Right (iters, basins) -> do
          let (w, h) = gpSize gp
              pw = max 1 ((w + s - 1) `div` s)
              ph = max 1 ((h + s - 1) `div` s)
          pixels <- evaluate (colourise (gpJob gp) (gpColouring gp) iters basins)
          pure
            ( v {vGpuRun = if null rest then Nothing else Just gp {gpCurrent = Nothing}}
            , Just (Pass (gpRun gp) pw ph (gpPlane gp) (null rest) pixels)
            )

hud :: View -> (Float, Float) -> IO ()
hud v (_, sh) = do
  let dim = rgb 160 160 180
  darkStrip 0 56
  darkStrip (sh - 32) 32
  case (vJob v, vPlane v) of
    (Nothing, _) -> text "Waiting for a slice: press P in the MGS window." 14 12 18 (rgb 220 220 220)
    (Just job, Just p) -> do
      let V3 x y z = spCentre p
          zoom = spHalf (sjPlane job) / spHalf p
          (rw, rh) = vRes v
          colour = if effColouring v job == ByEscape then "escape time" else "closest star" :: String
      text
        ( printf
            "Centre (%.6g, %.6g, %.6g)   width %.3g   zoom x%.3g   %dx%d%s"
            x y z (2 * spHalf p) zoom rw rh
            (if vBusy v then ", refining..." else "" :: String)
        )
        14 12 16 (rgb 220 220 220)
      text
        ( "Coloured by " ++ colour
            ++ if vOnGpu v then ", computed on the graphics card" else ", computed on the CPU (double precision)"
        )
        14 34 14 dim
    _ -> pure ()
  text "Wheel: zoom at the mouse.  Left-drag: pan.  = / -: zoom in / out.  R: back to the slice sent.  M: colouring." 14 (sh - 24) 14 dim
