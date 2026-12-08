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
--
-- The whole state (stars, field, settings, both windows' views) can be
-- saved to a YAML file and loaded again ('MGS.State'): the Save state
-- and Load state buttons (Ctrl+S, Ctrl+O), or @mgs FILE@ to start from
-- one.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, SomeException, try)
import Control.Monad (foldM, forM_, void, when)
import Data.Char (isSpace)
import Data.IORef
import Data.List (isPrefixOf, sort)
import Data.Maybe (isJust)
import qualified Data.Time as Time
import qualified Data.Vector as V
import GHC.Clock (getMonotonicTime)
import System.Directory
  ( XdgDirectory (XdgData)
  , createDirectoryIfMissing
  , doesFileExist
  , getHomeDirectory
  , getXdgDirectory
  , listDirectory
  , removeFile
  )
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.FilePath (takeExtension, (</>))
import System.IO (BufferMode (LineBuffering), Handle, hClose, hFlush, hPutStrLn, hSetBuffering)
import Text.Read (readMaybe)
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
import MGS.State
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
  , appPendingView :: Maybe WindowView
  -- ^ a loaded MGS window view, to send after the job
  , appDialog :: Maybe Dialog
  -- ^ the Save state / Load state dialogue, while open
  , appNote :: IORef (Maybe (String, Double))
  -- ^ a message for the 3D view and when it expires (saving finishes on
  -- another thread, so this is shared)
  }

-- | The Save state / Load state dialogue.
data Dialog = Dialog
  { dlSaving :: !Bool
  , dlDir :: FilePath
  , dlFiles :: [FilePath]
  , dlName :: String
  , dlEditing :: !Bool
  , dlScroll :: !Int
  , dlPicked :: Maybe Int
  }

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--render"] -> surfaceMain
    ["--slice"] -> sliceMain Nothing
    ["--slice", path] -> sliceMain (Just path)
    [path] | not ("--" `isPrefixOf` path) -> start (Just path)
    _ -> start Nothing
  where
    start path = runWindow 1600 960 "Mitchell Gravity Set, 5th Generation" (initial path) (const step)
    initial path _ = do
      r <- spawnRenderer
      noteRef <- newIORef Nothing
      let app = App newSim defaultOrbit AllStars True True 4 64 1 Volume ByEscape True r Nothing Nothing Nothing noteRef
      maybe (pure app) (loadInto app) path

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
    ok <- try (hPutStrLn h (encodeToRenderer (RJob job)) >> hFlush h)
    case ok of
      Right () -> pure app {appSent = Just job}
      Left (_ :: IOException) -> do
        void (try (hClose h) :: IO (Either IOException ()))
        pure app {appRenderer = Nothing, appSent = Nothing}
  _ -> pure app
  where
    job = currentJob app

-- | Send the MGS window anything else; False if it is gone.
sendMsg :: App -> ToRenderer -> IO Bool
sendMsg app msg = case appRenderer app of
  Nothing -> pure False
  Just h -> do
    ok <- try (hPutStrLn h (encodeToRenderer msg) >> hFlush h)
    pure $ case ok of
      Right () -> True
      Left (_ :: IOException) -> False

currentJob :: App -> RenderJob
currentJob app = job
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
  let -- a left click in the 3D view (not on the panel, the state
      -- buttons or the dialogue) selects the star under the mouse; a
      -- click on empty space changes nothing
      onUi (mx, my) = (mx < 280 && my < 44) || isJust (appDialog app0)
      picked = case click of
        Just (mx, my)
          | mx < sw - panelWidth && not (onUi (mx, my)) ->
              pickStar (pickRay cam (sw, sh) (mx, my)) (simStars (appSim app0))
        _ -> Nothing
      app1 = app0 {appCam = cam, appSel = maybe (appSel app0) OneStar picked}
      sim1 = appSim app1
      sim2
        | simRunning sim1 = iterate stepSim sim1 !! stepsPerFrame sim1
        | otherwise = sim1
      app2 = app1 {appSim = sim2}
  ctrl <- ctrlDown
  sKey <- keyPressed 's'
  oKey <- keyPressed 'o'
  now <- getMonotonicTime
  note <- readIORef (appNote app2)
  (app3, (saveB, loadB), dialogOut) <- frame background $ do
    sky cam
    scene3D cam (drawScene app2)
    (w, _) <- screenSize
    a <- panel (w - panelWidth) app2
    sb <- button 10 10 125 26 "Save state (^S)"
    lb <- button 145 10 125 26 "Load state (^O)"
    forM_ note $ \(msg, until') -> when (until' > now) $ text msg 14 (sh - 30) 18 noteColour
    d <- traverse dialog (appDialog a)
    pure (a, (sb, lb), d)
  -- open the dialogue (the buttons or Ctrl+S / Ctrl+O, not while typing
  -- a name), or act on it
  app4 <-
    if (saveB || (ctrl && sKey && not typing)) then openDialog True app3
      else if (loadB || (ctrl && oKey && not typing)) then openDialog False app3
      else case dialogOut of
        Just (d, act) -> dialogAction d act app3
        Nothing -> pure app3
  app5 <- sendJob app4
  -- a loaded view goes after its job, so the MGS window has both
  case appPendingView app5 of
    Just wv | isJust (appRenderer app5) -> do
      _ <- sendMsg app5 (RLoadView wv)
      pure app5 {appPendingView = Nothing}
    _ -> pure app5
  where
    typing = maybe False dlEditing (appDialog app0)

-- * Saving and loading the whole state ---------------------------------

noteColour :: Color
noteColour = rgb 255 210 80

-- | Show a message at the bottom of the 3D view for a few seconds.
postNote :: IORef (Maybe (String, Double)) -> String -> IO ()
postNote ref msg = do
  now <- getMonotonicTime
  writeIORef ref (Just (msg, now + 5))

-- | Where saved states go by default.
statesDir :: IO FilePath
statesDir = (</> "states") <$> getXdgDirectory XdgData "mitchell-gravity-set"

openDialog :: Bool -> App -> IO App
openDialog saving app = do
  dir <- statesDir
  createDirectoryIfMissing True dir
  files <- either (const []) id <$> (try (listDirectory dir) :: IO (Either IOException [FilePath]))
  stamp <- Time.formatTime Time.defaultTimeLocale "%Y-%m-%d-%H%M%S" <$> Time.getZonedTime
  let yamls = sort [f | f <- files, takeExtension f `elem` [".yaml", ".yml"]]
  pure
    app
      { appDialog =
          Just
            Dialog
              { dlSaving = saving
              , dlDir = dir
              , dlFiles = yamls
              , dlName = if saving then "mgs-" ++ stamp ++ ".yaml" else ""
              , dlEditing = False
              , dlScroll = 0
              , dlPicked = Nothing
              }
      }

data DialogAction = DlNone | DlCancel | DlGo

-- | Draw the dialogue: the saved states in the folder (pick one to fill
-- in its name), a name box (a bare name goes in the folder; a path,
-- with ~ for home, goes where it says), and the buttons.
dialog :: Dialog -> IO (Dialog, DialogAction)
dialog d = do
  let x0 = 40
      y0 = 60
      title = if dlSaving d then "Save state" else "Load state"
  closed <- windowBox x0 y0 560 440 title
  text ("States in " ++ dlDir d) (x0 + 12) (y0 + 34) 14 textColour
  (scroll, picked) <- listView (x0 + 12) (y0 + 54) 536 250 (dlFiles d) (dlScroll d) (dlPicked d)
  text "File name (or a path):" (x0 + 12) (y0 + 316) 14 textColour
  (toggleEdit, name) <- textBox (x0 + 12) (y0 + 336) 536 30 (dlName d) (dlEditing d)
  go <- button (x0 + 12) (y0 + 384) 130 32 title
  cancel <- button (x0 + 152) (y0 + 384) 100 32 "Cancel"
  enter <- keyPressed '\n'
  let newlyPicked = picked /= dlPicked d
      name' = case picked of
        Just i | newlyPicked, i < length (dlFiles d) -> dlFiles d !! i
        _ -> name
      d' =
        d
          { dlScroll = scroll
          , dlPicked = picked
          , dlName = name'
          , dlEditing = if toggleEdit then not (dlEditing d) else dlEditing d
          }
      act
        | closed || cancel = DlCancel
        | go || (enter && not (dlEditing d) && not toggleEdit) = DlGo
        | otherwise = DlNone
  pure (d', act)

dialogAction :: Dialog -> DialogAction -> App -> IO App
dialogAction d act app = case act of
  DlNone -> pure app {appDialog = Just d}
  DlCancel -> pure app {appDialog = Nothing}
  DlGo
    | null (trim (dlName d)) -> pure app {appDialog = Just d}
    | otherwise -> do
        path <- resolvePath (dlDir d) (trim (dlName d))
        let app' = app {appDialog = Nothing}
        if dlSaving d then saveAs app' path else loadInto app' path
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | A bare name goes in the states folder (with .yaml added if it has no
-- extension); a path with a slash is used as it is, ~ meaning home.
resolvePath :: FilePath -> String -> IO FilePath
resolvePath dir name
  | "~/" `isPrefixOf` name = (</> drop 2 name) <$> getHomeDirectory
  | '/' `elem` name = pure name
  | null (takeExtension name) = pure (dir </> name ++ ".yaml")
  | otherwise = pure (dir </> name)

-- | The config window's part of the state.
configState :: App -> MgsState
configState app =
  MgsState
    { msStars = simStars sim
    , msField = fieldParms (simParms sim)
    , msSimSpeed = simSpeed (simParms sim)
    , msRunning = simRunning sim
    , msFpmCube = simCube sim
    , msRender =
        RenderSettings
          { rsMode = appMode app
          , rsColouring = appColouring app
          , rsSurfaces = appSurfaces app
          , rsDetail = appDetail app
          , rsSmoothing = appSmoothing app
          , rsGpu = appGpu app
          }
    , msConfigView =
        ConfigView
          { cvCamera = CamState (fromFloat (orbitYaw cam)) (fromFloat (orbitPitch cam)) (fromFloat (orbitDist cam))
          , cvShowCentre = appShowCenter app
          , cvShowArrows = appShowArrows app
          , cvSelected = case appSel app of
              OneStar i -> Just i
              AllStars -> Nothing
          }
    , msWindow = Nothing
    }
  where
    sim = appSim app
    cam = appCam app

-- | Save: with the MGS window open, ask it for its view (written to a
-- side file), and finish on another thread once it arrives, so drawing
-- carries on. If it doesn't answer within a few seconds, save without it.
saveAs :: App -> FilePath -> IO App
saveAs app path = do
  let st = configState app
      side = path ++ ".view"
      noteRef = appNote app
  _ <- try (removeFile side) :: IO (Either IOException ())
  asked <- sendMsg app (RSaveView side)
  void . forkIO $ do
    wv <- if asked then waitForView side (60 :: Int) else pure Nothing
    r <- try (saveState path st {msWindow = wv})
    postNote noteRef $ case r of
      Left (e :: SomeException) -> "Could not save: " ++ show e
      Right ()
        | asked && wv == Nothing -> "Saved to " ++ path ++ " (without the MGS window's view: it didn't answer)"
        | otherwise -> "Saved to " ++ path
  pure app
  where
    waitForView _ 0 = pure Nothing
    waitForView side n = do
      there <- doesFileExist side
      if not there
        then threadDelay 50000 >> waitForView side (n - 1)
        else do
          txt <- try (readFile side >>= \s -> length s `seq` pure s) :: IO (Either IOException String)
          _ <- try (removeFile side) :: IO (Either IOException ())
          pure (either (const Nothing) readMaybe txt)

-- | Load a state file: the config window takes its part now; the MGS
-- window's part (opening it if need be) follows its job.
loadInto :: App -> FilePath -> IO App
loadInto app path = do
  r <- try (loadState path) :: IO (Either IOException (Either String MgsState))
  case r of
    Left e -> app <$ postNote (appNote app) ("Could not read " ++ path ++ ": " ++ show e)
    Right (Left err) -> app <$ postNote (appNote app) ("Could not load " ++ path ++ ": " ++ takeWhile (/= '\n') err)
    Right (Right st) -> do
      let n = length (msStars st)
          cube = max minFpmCube (min maxFpmCube (msFpmCube st))
          rs = msRender st
          cv = msConfigView st
          CamState yaw pitch dist = cvCamera cv
          sim =
            (appSim app)
              { simStars = msStars st
              , simParms = SimParms (msField st) (msSimSpeed st)
              , simRunning = msRunning st
              , simCube = cube
              , simFpms = initialFpms worldRange cube
              }
      renderer <-
        if isJust (msWindow st) && not (isJust (appRenderer app))
          then spawnRenderer
          else pure (appRenderer app)
      postNote (appNote app) ("Loaded " ++ path)
      pure
        app
          { appSim = sim
          , appCam = OrbitCam (realToFrac yaw) (realToFrac pitch) (realToFrac dist)
          , appSel = case cvSelected cv of
              Just i | i >= 0, i < n -> OneStar i
              _ -> AllStars
          , appShowCenter = cvShowCentre cv
          , appShowArrows = cvShowArrows cv
          , appSurfaces = max 1 (min maxSurfaces (rsSurfaces rs))
          , appDetail = max minDetail (min maxDetail (rsDetail rs))
          , appSmoothing = max 0 (min maxSmoothing (rsSmoothing rs))
          , appMode = rsMode rs
          , appColouring = rsColouring rs
          , appGpu = rsGpu rs
          , appRenderer = renderer
          , appSent = if renderer /= appRenderer app then Nothing else appSent app
          , appPendingView = msWindow st
          }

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
