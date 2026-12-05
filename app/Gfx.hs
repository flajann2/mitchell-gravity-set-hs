-- | The only module that touches h-raylib directly. Everything else in
-- the app goes through these few wrappers, so if an h-raylib release
-- renames or reshapes something, this is the one file to fix.
--
-- Written against the h-raylib 5.5.3 API (where guiSliderBar returns
-- an (edited, value) pair). Not yet compiled: see the README.
module Gfx
  ( Color
  , rgb
  , runWindow
  , frame
  , scene3D
  , OrbitCam (..)
  , defaultOrbit
  , updateOrbit
  , sphere
  , arrow
  , boxWires
  , text
  , button
  , slider
  , groupBox
  , screenSize
  ) where

import Raylib.Core
  ( clearBackground
  , getMouseDelta
  , getMouseWheelMove
  , getScreenHeight
  , getScreenWidth
  , isMouseButtonDown
  , setConfigFlags
  , windowShouldClose
  )
import Raylib.Core.Models (drawCubeWires, drawCylinderEx, drawSphere)
import Raylib.Core.Text (drawText)
-- Imported whole: in h-raylib 5.5 Vector2/Vector3 are pattern synonyms,
-- so an explicit import list would need PatternSynonyms syntax.
import Raylib.Types
import Raylib.Util (drawing, mode3D, withWindow)
import Raylib.Util.GUI (guiButton, guiGroupBox, guiSliderBar)

import MGS.Vec (V3 (..))

rgb :: Int -> Int -> Int -> Color
rgb r g b = Color (fromIntegral r) (fromIntegral g) (fromIntegral b) 255

-- | Open a window and run the frame loop until it is closed.
-- The step function draws one frame and returns the next state.
runWindow :: Int -> Int -> String -> s -> (s -> IO s) -> IO ()
runWindow w h title s0 step = do
  setConfigFlags [Msaa4xHint, WindowResizable]
  withWindow w h title 60 $ \_window ->
    let loop s = do
          done <- windowShouldClose
          if done then pure () else step s >>= loop
     in loop s0

frame :: Color -> IO a -> IO a
frame bg body = drawing (clearBackground bg >> body)

screenSize :: IO (Float, Float)
screenSize = do
  w <- getScreenWidth
  h <- getScreenHeight
  pure (fromIntegral w, fromIntegral h)

-- | A camera orbiting the origin: right-drag to rotate, wheel to zoom.
-- (The Qt view used an isometric-right preset; this starts close to it.)
data OrbitCam = OrbitCam
  { orbitYaw :: !Float
  , orbitPitch :: !Float
  , orbitDist :: !Float
  }

defaultOrbit :: OrbitCam
defaultOrbit = OrbitCam (pi / 4) 0.6 380

updateOrbit :: OrbitCam -> IO OrbitCam
updateOrbit c = do
  dragging <- isMouseButtonDown MouseButtonRight
  Vector2 dx dy <- getMouseDelta
  wheel <- getMouseWheelMove
  let (yaw, pitch)
        | dragging = (orbitYaw c - dx * 0.005, clampF (-1.5) 1.5 (orbitPitch c + dy * 0.005))
        | otherwise = (orbitYaw c, orbitPitch c)
      dist = clampF 50 1500 (orbitDist c * (1 - wheel * 0.1))
  pure (OrbitCam yaw pitch dist)

clampF :: Float -> Float -> Float -> Float
clampF lo hi = max lo . min hi

toCamera :: OrbitCam -> Camera3D
toCamera (OrbitCam yaw pitch dist) =
  Camera3D
    (Vector3 (dist * cos pitch * cos yaw) (dist * sin pitch) (dist * cos pitch * sin yaw))
    (Vector3 0 0 0)
    (Vector3 0 1 0)
    45
    CameraPerspective

scene3D :: OrbitCam -> IO a -> IO a
scene3D cam = mode3D (toCamera cam)

v3 :: V3 -> Vector3
v3 (V3 x y z) = Vector3 (realToFrac x) (realToFrac y) (realToFrac z)

sphere :: V3 -> Float -> Color -> IO ()
sphere p r = drawSphere (v3 p) r

-- | An arrow from @p@ to @tip@: a thin shaft and a cone head.
arrow :: V3 -> V3 -> Float -> Color -> IO ()
arrow p tip radius col = do
  let V3 px py pz = p
      V3 tx ty tz = tip
      neck = V3 (px + 0.7 * (tx - px)) (py + 0.7 * (ty - py)) (pz + 0.7 * (tz - pz))
  drawCylinderEx (v3 p) (v3 neck) radius radius 6 col
  drawCylinderEx (v3 neck) (v3 tip) (radius * 2.5) 0 8 col

boxWires :: Float -> Color -> IO ()
boxWires side = drawCubeWires (Vector3 0 0 0) side side side

text :: String -> Float -> Float -> Int -> Color -> IO ()
text s x y size = drawText s (round x) (round y) size

button :: Float -> Float -> Float -> Float -> String -> IO Bool
button x y w h label = guiButton (Rectangle x y w h) (Just label)

-- | A slider returning the (possibly) new value.
slider :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> IO Float
slider x y w h lo hi value = snd <$> guiSliderBar (Rectangle x y w h) Nothing Nothing value lo hi

groupBox :: Float -> Float -> Float -> Float -> String -> IO ()
groupBox x y w h title = guiGroupBox (Rectangle x y w h) (Just title)
