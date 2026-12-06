-- | Mitchell Gravity Set, interactive star-field view (h-raylib).
--
-- Replaces the Qt 5 @StarConfig@ + @StarFieldGUI@ pair: a 3D view of the
-- stars and the cube of free point masses on the left, and the config
-- panel (raygui) on the right. All physics lives in the pure library;
-- this file only draws the 'Sim' and turns button presses into updates.
--
-- The set itself is drawn in a second window ('SurfaceView'), run as a
-- child process of this same executable (@mgs --render@). This window
-- streams it a 'RenderJob' whenever the stars or field change.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, try)
import Control.Monad (foldM, void, when)
import Data.Maybe (isJust)
import qualified Data.Vector as V
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.IO (BufferMode (LineBuffering), Handle, hClose, hFlush, hPutStrLn, hSetBuffering)
import System.Process
  ( CreateProcess (close_fds, std_in)
  , StdStream (CreatePipe)
  , createProcess
  , proc
  , waitForProcess
  )
import Text.Printf (printf)

import Gfx
import Palette
import MGS.Arrangements
import MGS.Config
import MGS.Physics
import MGS.Simulation
import MGS.Surface
import MGS.Vec
import SliceView (sliceMain)
import SurfaceView (surfaceMain)

data App = App
  { appSim :: !Sim
  , appCam :: !OrbitCam
  , appSel :: !StarSel
  , appShowCenter :: !Bool
  , appShowArrows :: !Bool
  , appSurfaces :: !Int
  , appDetail :: !Int
  , appSmoothing :: !Double
  , appMode :: !RenderMode
  , appColouring :: !Colouring
  , appGpu :: !Bool
  , appRenderer :: Maybe Handle
  -- ^ pipe to the surface window, while it is open
  , appSent :: Maybe RenderJob
  -- ^ the last job sent to it
  }

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--render"] -> surfaceMain
    ["--slice"] -> sliceMain
    _ -> runWindow 1600 960 "Mitchell Gravity Set, 5th Generation" initial (const step)
  where
    initial _ = do
      r <- spawnRenderer
      pure (App newSim defaultOrbit AllStars True True 4 64 1 Volume ByEscape True r Nothing)

-- | Start the surface window as a child process, with a pipe to it.
spawnRenderer :: IO (Maybe Handle)
spawnRenderer = do
  exe <- getExecutablePath
  -- MGS_RENDER_RTS passes RTS options to the surface window only, e.g.
  -- MGS_RENDER_RTS=-s to have it print its memory summary when it exits
  rts <- maybe [] (\o -> ["+RTS"] ++ words o ++ ["-RTS"]) <$> lookupEnv "MGS_RENDER_RTS"
  -- close_fds: the child must not inherit any write end of a pipe (its
  -- own, or one to an earlier surface window), or it would never see
  -- end-of-input when this window closes, and would never exit
  r <- try (createProcess (proc exe ("--render" : rts)) {std_in = CreatePipe, close_fds = True})
  case r of
    Right (Just h, _, _, ph) -> do
      hSetBuffering h LineBuffering
      void (forkIO (void (waitForProcess ph))) -- reap it when it exits
      pure (Just h)
    Right _ -> pure Nothing
    Left (_ :: IOException) -> pure Nothing

-- | Send the current job to the surface window if it changed. If the
-- window has been closed the write fails, and we forget the pipe.
sendJob :: App -> IO App
sendJob app = case appRenderer app of
  Just h | appSent app /= Just job -> do
    ok <- try (hPutStrLn h (encodeJob job) >> hFlush h)
    case ok of
      Right () -> pure app {appSent = Just job}
      Left (_ :: IOException) -> do
        void (try (hClose h) :: IO (Either IOException ()))
        pure app {appRenderer = Nothing, appSent = Nothing}
  _ -> pure app
  where
    sim = appSim app
    job =
      RenderJob
        (simStars sim)
        (fieldParms (simParms sim))
        (appSurfaces app)
        (appDetail app)
        (appSmoothing app)
        (appMode app)
        (appColouring app)
        (appGpu app)

step :: App -> IO App
step app0 = do
  cam <- updateOrbit (appCam app0)
  click <- clickedAt
  (sw, sh) <- screenSize
  let -- a left click in the 3D view (not on the panel) selects the
      -- star under the mouse; a click on empty space changes nothing
      picked = case click of
        Just (mx, my)
          | mx < sw - panelWidth ->
              pickStar (pickRay cam (sw, sh) (mx, my)) (simStars (appSim app0))
        _ -> Nothing
      app1 = app0 {appCam = cam, appSel = maybe (appSel app0) OneStar picked}
      sim1 = appSim app1
      sim2
        | simRunning sim1 = iterate stepSim sim1 !! stepsPerFrame sim1
        | otherwise = sim1
      app2 = app1 {appSim = sim2}
  app3 <- frame background $ do
    sky cam
    scene3D cam (drawScene app2)
    (w, _) <- screenSize
    panel (w - panelWidth) app2
  sendJob app3

-- * The 3D view ------------------------------------------------------

background, gridColour :: Color
background = rgb 8 10 22
gridColour = rgb 70 70 110

selectedTint, centreTint, fogTint :: RGB
selectedTint = RGB 1.00 0.85 0.25
-- | The centre of mass: emerald green, a hue no star uses (stars are
-- red-orange to blue-white, negative ones lavender to magenta).
centreTint = RGB 0.20 1.00 0.45
-- | What distant things fade towards; close to the sky's horizon colour.
fogTint = RGB 0.10 0.08 0.18

drawScene :: App -> IO ()
drawScene app = do
  boxWires (realToFrac (2 * worldRange)) gridColour
  let sim = appSim app
      cam = appCam app
      light = lightDir cam
      eye = camPos cam
      stars = zip [0 ..] (simStars sim)
      com = centerOfMass (simStars sim)
  mapM_ (drawStar light (appSel app)) stars
  when (appShowCenter app) $ litSphere light com 3 centreTint
  when (appShowArrows app) $ V.mapM_ (drawFpm light eye) (simFpms sim)
  glowPass $ do
    mapM_ (starGlow (appSel app)) stars
    when (appShowCenter app) $ glow com 3 1.2 centreTint

-- | Stars are coloured by mass, like stellar temperature: light ones
-- red-orange, heavy ones blue-white. Negative (repelling) masses go
-- lavender to magenta, massless ones grey. The selected star turns gold.
starRGB :: StarSel -> Int -> Star -> RGB
starRGB sel i (Star m _)
  | sel == OneStar i = selectedTint
  | otherwise = massColour m

drawStar :: V3 -> StarSel -> (Int, Star) -> IO ()
drawStar light sel (i, s@(Star _ p)) = litSphere light p 4 (starRGB sel i s)

starGlow :: StarSel -> (Int, Star) -> IO ()
starGlow sel (i, s@(Star _ p)) = glow p 4 strength (starRGB sel i s)
  where
    strength = if sel == OneStar i then 1.6 else 1

-- | Arrows point along the velocity and are coloured by speed (blue
-- when slow, through green and yellow, to red when fast). The shaft is
-- darker than the head, arrows facing the light are brighter, and
-- everything fades into the background with distance from the camera.
drawFpm :: V3 -> V3 -> PosVel -> IO ()
drawFpm light eye (PosVel p v)
  | speed < 1e-9 = sphere p 0.6 (toColor (depth (scale 0.6 (heat 0))))
  | otherwise =
      arrowShaded p (p ^+^ (len *^ dir)) 0.35 (depth (scale facing base))
  where
    speed = norm v
    dir = normalize v
    len = min 12 (4 + speed * 2)
    base = heat (realToFrac (min 1 (speed / 6)))
    facing = realToFrac (0.6 + 0.4 * abs (dot dir light))
    -- 0 at the near side of the world cube, 1 at the far side
    camDist = norm eye
    far = realToFrac (clamp01' ((norm (p ^-^ eye) - (camDist - worldRange * 1.7)) / (worldRange * 3.4)))
    depth c = mix (0.75 * far) (scale (1 - 0.4 * far) c) fogTint
    clamp01' :: Double -> Double
    clamp01' = max 0 . min 1

arrowShaded :: V3 -> V3 -> Float -> RGB -> IO ()
arrowShaded p tip radius col =
  arrow p tip radius (toColor (scale 0.6 col)) (toColor (mix 0.25 col white))

-- * The config panel ---------------------------------------------------

-- | Star masses range over -maxStarMass .. maxStarMass; negative repels.
maxStarMass :: Double
maxStarMass = 50000

panelWidth :: Float
panelWidth = 330

textColour :: Color
textColour = rgb 220 220 220

-- | Draw the panel and apply whatever the user changed this frame.
panel :: Float -> App -> IO App
panel x0 app = do
  let x = x0 + 10
      w = panelWidth - 20

  -- Star configurations (the Qt row of Platonic-solid buttons)
  groupBox x 10 w 120 "Star Configs"
  a1 <- foldM (arrangementButton x) app (zip [0 ..] [minBound .. maxBound])

  -- Stars: selection, mass and (for a single star) position
  groupBox x 145 w 200 "Stars"
  a2 <- starGroup x 160 w a1

  -- Free point masses
  groupBox x 360 w 90 "Free Point Mass"
  a3 <- fpmGroup x 375 w a2

  -- Overall field parameters
  groupBox x 465 w 260 "Overall"
  a4 <- overallGroup x 480 w a3

  -- Toggles, in one row
  let bw = (w - 30) / 3
  a5 <- toggle (x + 10) 738 bw "Simulation" a4 $ \a ->
    a {appSim = (appSim a) {simRunning = not (simRunning (appSim a))}}
  a6 <- toggle (x + 15 + bw) 738 bw "Center" a5 $ \a -> a {appShowCenter = not (appShowCenter a)}
  a7 <- toggle (x + 20 + 2 * bw) 738 bw "Arrows" a6 $ \a -> a {appShowArrows = not (appShowArrows a)}

  -- The MGS surface window
  groupBox x 776 w 176 "MGS Window"
  mgsGroup x 790 w a7
  where
    toggle bx by width label a f = do
      pressed <- button bx by width 28 label
      pure (if pressed then f a else a)

-- | How many nested surfaces, how fine a grid, and (re)opening the
-- surface window if it was closed.
mgsGroup :: Float -> Float -> Float -> App -> IO App
mgsGroup x y w app = do
  -- three switches side by side: Volume <-> Surfaces, (volume
  -- colouring) closest star <-> escape time, and GPU <-> CPU
  let bw = (w - 30) / 3
  modePressed <- button (x + 10) y bw 24 (show (appMode app))
  colPressed <-
    button (x + 15 + bw) y bw 24 $
      if appColouring app == ByStar then "By star" else "By escape"
  gpuPressed <- button (x + 20 + 2 * bw) y bw 24 (if appGpu app then "GPU" else "CPU")
  let mode = if modePressed then (if appMode app == Volume then Surfaces else Volume) else appMode app
      colouring =
        if colPressed
          then (if appColouring app == ByStar then ByEscape else ByStar)
          else appColouring app
  s <-
    labelled x (y + 32) w "Surfaces (surface mode)" (show (appSurfaces app))
      1 (fromIntegral maxSurfaces) (fromIntegral (appSurfaces app))
  d <-
    labelled x (y + 68) w "Detail (grid cells per side)" (show (appDetail app))
      (fromIntegral minDetail) (fromIntegral maxDetail) (fromIntegral (appDetail app))
  sm <-
    labelled x (y + 104) w "Smoothing (cells)" (printf "%.2f" (appSmoothing app))
      0 maxSmoothing (appSmoothing app)
  let open = isJust (appRenderer app)
  pressed <- button (x + 10) (y + 140) (w - 20) 24 (if open then "MGS window is open" else "Open MGS Window")
  r <- if pressed && not open then spawnRenderer else pure (appRenderer app)
  pure
    app
      { appSurfaces = round s
      , appDetail = round d
      , appSmoothing = sm
      , appMode = mode
      , appColouring = colouring
      , appGpu = if gpuPressed then not (appGpu app) else appGpu app
      , appRenderer = r
      , appSent = if pressed && not open then Nothing else appSent app
      }

arrangementButton :: Float -> App -> (Int, Arrangement) -> IO App
arrangementButton x app (i, arr) = do
  let col = i `mod` 3
      row = i `div` 3
      bw = 95
  pressed <- button (x + 10 + fromIntegral col * (bw + 5)) (30 + fromIntegral row * 45) bw 38 (arrangementName arr)
  pure $
    if pressed
      then app {appSim = setArrangement arr (appSim app), appSel = AllStars}
      else app

starGroup :: Float -> Float -> Float -> App -> IO App
starGroup x y w app = do
  let stars = simStars (appSim app)
      n = length stars
      sel = clampSel n (appSel app)
      label = case sel of
        AllStars -> printf "All %d stars" n
        OneStar i -> printf "Star %d of %d" (i + 1) n
  prev <- button (x + 10) y 40 26 "<"
  next <- button (x + w - 50) y 40 26 ">"
  text label (x + 70) (y + 6) 18 textColour
  let sel' = cycleSel n sel (fromEnum next - fromEnum prev)
      current = case sel' of
        OneStar i | i < n -> stars !! i
        _ -> case stars of
          (s : _) -> s
          [] -> Star defaultStarMass zeroV
      Star mass (V3 px py pz) = current

  m0 <- labelled x (y + 40) w "Mass" (printf "%.0f" mass) (-maxStarMass) maxStarMass mass
  -- flip the sign: the quick way to an exactly opposite (repelling) mass
  flipSign <- button (x + w - 50) (y + 37) 40 18 "+/-"
  let m' = if flipSign then negate m0 else m0
  (px', py', pz') <- case sel' of
    AllStars -> pure (px, py, pz)
    OneStar _ -> do
      a <- labelled x (y + 80) w "X pos" (printf "%.1f" px) (-worldRange) worldRange px
      b <- labelled x (y + 110) w "Y pos" (printf "%.1f" py) (-worldRange) worldRange py
      c <- labelled x (y + 140) w "Z pos" (printf "%.1f" pz) (-worldRange) worldRange pz
      pure (a, b, c)
  let edited = Star m' (V3 px' py' pz')
      sim' =
        if edited /= current
          then updateStar sel' edited (appSim app)
          else appSim app
  pure app {appSel = sel', appSim = sim'}

clampSel :: Int -> StarSel -> StarSel
clampSel n (OneStar i) | i >= n = AllStars
clampSel _ s = s

-- | Step through All, 1, 2, ..., n and wrap around.
cycleSel :: Int -> StarSel -> Int -> StarSel
cycleSel _ s 0 = s
cycleSel n s d = fromPos ((toPos s + d) `mod` (n + 1))
  where
    toPos AllStars = 0
    toPos (OneStar i) = i + 1
    fromPos 0 = AllStars
    fromPos k = OneStar (k - 1)

fpmGroup :: Float -> Float -> Float -> App -> IO App
fpmGroup x y w app = do
  let sim = appSim app
      cube = simCube sim
  v <-
    labelled x y w (printf "FPM cube (%d-%d)" minFpmCube maxFpmCube) (show cube)
      (fromIntegral minFpmCube) (fromIntegral maxFpmCube) (fromIntegral cube)
  reset <- button (x + 10) (y + 40) (w - 20) 26 "Reset FPM Arrows"
  let sim' = setFpmCube (round v) sim
  pure app {appSim = if reset then resetFpms sim' else sim'}

overallGroup :: Float -> Float -> Float -> App -> IO App
overallGroup x y w app = do
  let sp = simParms (appSim app)
      fp = fieldParms sp
  g <- labelledLog x y w "Grav Const" (printf "%.4f" (gravConst fp)) 0.0005 0.1 (gravConst fp)
  dt <- labelledLog x (y + 45) w "delta T" (printf "%.3f" (deltaT fp)) 0.005 10 (deltaT fp)
  it <-
    labelled x (y + 90) w "Iter Limit" (show (iterLimit fp)) 10 2000 (fromIntegral (iterLimit fp))
  er <- labelled x (y + 135) w "Escape Radius" (printf "%.0f" (escapeRadius fp)) 10 1000 (escapeRadius fp)
  spd <- labelled x (y + 180) w "Simulation Speed" (printf "%.0f steps/frame" (simSpeed sp)) 1 20 (simSpeed sp)
  let sp' = SimParms (FieldParms g dt (round it) er) spd
  pure app {appSim = setSimParms sp' (appSim app)}

-- | A caption with its current value, and a slider underneath.
labelled :: Float -> Float -> Float -> String -> String -> Double -> Double -> Double -> IO Double
labelled x y w caption shown lo hi value = do
  text (caption ++ ": " ++ shown) (x + 10) y 16 textColour
  v <- slider (x + 10) (y + 18) (w - 20) 14 (realToFrac lo) (realToFrac hi) (realToFrac value)
  pure (realToFrac v)

-- | Like 'labelled', but the slider moves along a logarithmic scale, so
-- every factor of ten gets the same travel: 0.005 to 0.05 is as easy to
-- set as 1 to 10. The value only changes when the slider actually
-- moves, so float round-off through the log can't make it drift (and
-- resend a job to the surface window every frame).
labelledLog :: Float -> Float -> Float -> String -> String -> Double -> Double -> Double -> IO Double
labelledLog x y w caption shown lo hi value = do
  text (caption ++ ": " ++ shown) (x + 10) y 16 textColour
  let pos = realToFrac (logBase 10 (max lo (min hi value))) :: Float
  pos' <- slider (x + 10) (y + 18) (w - 20) 14 (realToFrac (logBase 10 lo)) (realToFrac (logBase 10 hi)) pos
  pure (if pos' == pos then value else 10 ** realToFrac pos')
