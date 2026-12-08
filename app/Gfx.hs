-- | The only module that touches h-raylib directly. Everything else in
-- the app goes through these few wrappers, so if an h-raylib release
-- renames or reshapes something, this is the one file to fix.
--
-- Written against the h-raylib 5.5.3 API (where guiSliderBar returns
-- an (edited, value) pair). Not yet compiled: see the README.
--
-- The sky, glow and lit-sphere helpers additionally use getWorldToScreen,
-- blend modes and the rlgl depth-mask calls, all present in h-raylib 5.5.
module Gfx
  ( Color
  , Window
  , rgb
  , runWindow
  , frame
  , scene3D
  , OrbitCam (..)
  , defaultOrbit
  , updateOrbit
  , updateOrbitWithin
  , sphere
  , litSphere
  , glowPass
  , glow
  , sky
  , camPos
  , clickedAt
  , pickRay
  , lightDir
  , toColor
  , toColorA
  , Surface
  , SurfaceMaterial
  , loadSurfaceMaterial
  , setSurfaceBrightness
  , uploadSurface
  , unloadSurface
  , drawSurface
  , drawSurfaceAt
  , drawSurfaceOriented
  , opaqueSurfaces
  , Slices (..)
  , uploadSlices
  , uploadSlice
  , volumeGlowScale
  , orbitDragging
  , unloadSlices
  , unloadVolume
  , drawVolume
  , VolumeShader
  , loadVolumeShader
  , setVolumeRamp
  , Accum
  , ensureAccum
  , accumulate
  , composite
  , CompositeShader
  , loadCompositeShader
  , translucentSurfaces
  , arrow
  , boxWires
  , wireBox
  , line3D
  , keyPressed
  , darkStrip
  , ImageTex (..)
  , uploadImage
  , unloadImage
  , drawImage
  , mousePos
  , mouseWheel
  , mouseDelta
  , leftDown
  , rightDown
  , middleDown
  , ctrlDown
  , shiftDown
  , text
  , button
  , windowBox
  , textBox
  , listView
  , cubeKeyPressed
  , RampEdit (..)
  , RampAction (..)
  , rampDialog
  , starsKeyPressed
  , slider
  , groupBox
  , screenSize
  ) where

import Control.Monad (forM, forM_, when)
import Data.List (intercalate)
import System.Directory (XdgDirectory (XdgData), doesFileExist, getXdgDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import qualified Data.Vector.Storable as VS
import Data.Word (Word32)
import Foreign.Marshal.Utils (fromBool)
import Foreign.Ptr (castPtr, nullPtr, plusPtr)
import Foreign.Storable (sizeOf)
import Raylib.Core
  ( setWindowIcon
  , beginBlendMode
  , beginShaderMode
  , beginTextureMode
  , endShaderMode
  , endTextureMode
  , clearBackground
  , endBlendMode
  , getMouseDelta
  , getMousePosition
  , getMouseWheelMove
  , getScreenHeight
  , getScreenWidth
  , getWorldToScreen
  , loadShaderFromMemory
  , setShaderValue
  , setShaderValueV
  , isMouseButtonDown
  , isKeyDown
  , isKeyPressed
  , isMouseButtonPressed
  , setConfigFlags
  , windowShouldClose
  )
import Raylib.Core.Models
  ( drawCubeWires
  , drawCylinderEx
  , drawLine3D
  , drawMesh
  , drawSphere
  , drawSphereEx
  , loadMaterialDefault
  )
import Raylib.Internal (WindowResources)
import Raylib.Core.Shapes
  ( checkCollisionPointRec
  , drawCircleGradient
  , drawCircleV
  , drawRectangle
  , drawRectangleGradientH
  , drawRectangleGradientV
  , drawRectangleLinesEx
  )
import Raylib.Core.Text (drawText)
import Raylib.Core.Textures (drawTexturePro, drawTextureRec, loadImage)
-- Imported whole: in h-raylib 5.5 Vector2/Vector3 are pattern synonyms,
-- so an explicit import list would need PatternSynonyms syntax.
import Raylib.Types
import Raylib.Util (drawing, mode3D, withWindow)
import Raylib.Util.GUI (guiButton, guiColorPicker, guiGroupBox, guiListView, guiSliderBar, guiTextBox, guiWindowBox)
import Raylib.Util.Math (matrixIdentity, matrixTranslate)
import Raylib.Util.RLGL
  ( c'rlLoadTexture
  , c'rlLoadVertexBuffer
  , c'rlUpdateVertexBuffer
  , rlBegin
  , rlColor4ub
  , rlEnd
  , rlSetTexture
  , rlTexCoord2f
  , rlTextureParameters
  , rlUnloadTexture
  , rlVertex3f
  , rlDisableBackfaceCulling
  , rlDisableDepthMask
  , rlDisableVertexArray
  , rlDrawRenderBatchActive
  , rlEnableBackfaceCulling
  , rlEnableDepthMask
  , rlEnableVertexArray
  , rlEnableVertexAttribute
  , rlFramebufferAttach
  , rlFramebufferComplete
  , rlLoadFramebuffer
  , rlLoadVertexArray
  , rlUnloadFramebuffer
  , rlSetClipPlanes
  , rlSetVertexAttribute
  , rlUnloadVertexArray
  , rlUnloadVertexBuffer
  )

import MGS.Rotation
import MGS.Vec (V3 (..), cross, dot, normalize, (*^), (^+^), (^-^))
import Palette (RGB (..), clamp01, maxRampStops)
import qualified Palette as P

rgb :: Int -> Int -> Int -> Color
rgb r g b = Color (fromIntegral r) (fromIntegral g) (fromIntegral b) 255

-- | The open window's resources, needed to load and unload GPU data.
type Window = WindowResources

-- | Open a window and run the frame loop until it is closed. The first
-- action builds the starting state once the window (and its GL
-- context) exists; the step function draws one frame and returns the
-- next state.
runWindow :: Int -> Int -> String -> (Window -> IO s) -> (Window -> s -> IO s) -> IO ()
runWindow w h title initial step = do
  setConfigFlags [Msaa4xHint, WindowResizable]
  withWindow w h title 60 $ \window -> do
    -- raylib clips everything beyond 1000 units by default; the set can
    -- reach out to the escape radius (up to 1000 from the centre) and the
    -- camera can back off to 5000, so push the far plane well out
    rlSetClipPlanes 1 20000
    setAppIcon
    s0 <- initial window
    let loop s = do
          done <- windowShouldClose
          if done then pure () else step window s >>= loop
    loop s0

-- | Give the window the app icon, for taskbars and window switchers
-- that use the window's own icon rather than the desktop file's. Looks
-- where the icon gets installed (~/.local/share, then the system data
-- folders), then in the source tree (for cabal run); without one, the
-- window keeps the default icon.
setAppIcon :: IO ()
setAppIcon = do
  local <- getXdgDirectory XdgData ""
  dirs <- maybe ["/usr/local/share", "/usr/share"] splitColons <$> lookupEnv "XDG_DATA_DIRS"
  let rel = "icons/hicolor/256x256/apps/mitchell-gravity-set.png"
      candidates = map (</> rel) (local : dirs) ++ ["packaging" </> rel]
  found <- filterM' doesFileExist candidates
  case found of
    (path : _) -> loadImage path >>= setWindowIcon
    [] -> pure ()
  where
    splitColons s = case break (== ':') s of
      (a, []) -> [a | not (null a)]
      (a, _ : rest) -> [a | not (null a)] ++ splitColons rest
    filterM' p = fmap concat . mapM (\x -> (\ok -> [x | ok]) <$> p x)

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
  deriving (Eq)

defaultOrbit :: OrbitCam
defaultOrbit = OrbitCam (pi / 4) 0.6 380

updateOrbit :: OrbitCam -> IO OrbitCam
updateOrbit = updateOrbitWithin 50 5000

-- | 'updateOrbit' with the wheel's zoom kept between two distances (the
-- MGS window scales them with how far it has zoomed into the set).
updateOrbitWithin :: Float -> Float -> OrbitCam -> IO OrbitCam
updateOrbitWithin lo hi c = do
  dragging <- isMouseButtonDown MouseButtonRight
  Vector2 dx dy <- getMouseDelta
  wheel <- getMouseWheelMove
  let (yaw, pitch)
        | dragging = (orbitYaw c - dx * 0.005, clampF (-1.5) 1.5 (orbitPitch c + dy * 0.005))
        | otherwise = (orbitYaw c, orbitPitch c)
      dist = clampF lo hi (orbitDist c * (1 - wheel * 0.1))
  pure (OrbitCam yaw pitch dist)

clampF :: Float -> Float -> Float -> Float
clampF lo hi = max lo . min hi

-- | Where the orbiting camera sits in world space.
camPos :: OrbitCam -> V3
camPos (OrbitCam yaw pitch dist) =
  V3 (d * cos p * cos y) (d * sin p) (d * cos p * sin y)
  where
    (y, p, d) = (realToFrac yaw, realToFrac pitch, realToFrac dist)

toCamera :: OrbitCam -> Camera3D
toCamera cam =
  Camera3D
    (v3 (camPos cam))
    (Vector3 0 0 0)
    (Vector3 0 1 0)
    45
    CameraPerspective

-- | Where the left mouse button went down this frame, if it did.
clickedAt :: IO (Maybe (Float, Float))
clickedAt = do
  pressed <- isMouseButtonPressed MouseButtonLeft
  if pressed
    then do
      Vector2 x y <- getMousePosition
      pure (Just (x, y))
    else pure Nothing

-- | The world-space ray (origin, unit direction) under a screen pixel,
-- for the same perspective camera as 'toCamera': looking at the
-- origin, y up, 45 degree vertical field of view.
pickRay :: OrbitCam -> (Float, Float) -> (Float, Float) -> (V3, V3)
pickRay cam (w, h) (mx, my) = (eye, normalize dir)
  where
    eye = camPos cam
    fwd = normalize (V3 0 0 0 ^-^ eye)
    right = normalize (cross fwd (V3 0 1 0))
    up = cross right fwd
    tanHalf = tan (pi / 8) :: Double
    aspect = realToFrac w / realToFrac h :: Double
    nx = 2 * realToFrac mx / realToFrac w - 1
    ny = 1 - 2 * realToFrac my / realToFrac h
    dir = fwd ^+^ (nx * tanHalf * aspect) *^ right ^+^ (ny * tanHalf) *^ up

-- | Draw in 3D from the camera. The near and far clipping planes follow
-- its distance, so a camera zoomed right down onto a tiny region of the
-- set (distance well under 1) doesn't clip it all away, and depth keeps
-- its precision at every scale.
scene3D :: OrbitCam -> IO a -> IO a
scene3D cam body = do
  let d = realToFrac (orbitDist cam) :: Double
  rlSetClipPlanes (d * 0.002) (d * 40)
  mode3D (toCamera cam) body

v3 :: V3 -> Vector3
v3 (V3 x y z) = Vector3 (realToFrac x) (realToFrac y) (realToFrac z)

sphere :: V3 -> Float -> Color -> IO ()
sphere p r = drawSphere (v3 p) r

toColor :: RGB -> Color
toColor = toColorA 1

toColorA :: Float -> RGB -> Color
toColorA a (RGB r g b) = Color (byte r) (byte g) (byte b) (byte a)
  where
    byte x = fromIntegral (round (255 * clamp01 x) :: Int)

-- * Lighting --------------------------------------------------------

-- | Unit vector towards the light: a key light over the viewer's left
-- shoulder, so it turns with the camera and highlights stay in view.
lightDir :: OrbitCam -> V3
lightDir cam = normalize (back ^+^ 0.7 *^ up ^-^ 0.6 *^ right)
  where
    back = normalize (camPos cam) -- from the scene towards the viewer
    right = normalize (cross (V3 0 1 0) back)
    up = cross back right

-- | A sphere that looks lit: raylib's immediate-mode spheres carry no
-- normals, so instead of a shader we stack slightly smaller, brighter
-- spheres shifted towards the light. Each pokes out of the one below
-- as a cap of the given half-angle, giving a shadowed limb, a
-- gradient and a specular spot.
litSphere :: V3 -> V3 -> Float -> RGB -> IO ()
litSphere light p r base = do
  drawSphereEx (v3 p) r 18 18 (toColor (P.scale 0.28 base))
  mapM_ layer
    [ (70, 0.97, P.scale 0.55 base)
    , (50, 0.92, P.scale 0.85 base)
    , (32, 0.84, P.mix 0.35 base P.white)
    , (14, 0.65, P.mix 0.85 base P.white)
    ]
  where
    layer :: (Double, Double, RGB) -> IO ()
    layer (deg, rho, col) =
      let th = deg * pi / 180
          rd = realToFrac r :: Double
          -- offset so the inner sphere meets the outer one at angle th
          off = rd * (cos th - sqrt (max 0 (rho * rho - sin th * sin th)))
       in drawSphereEx (v3 (p ^+^ off *^ light)) (realToFrac rho * r) 18 18 (toColor col)

-- | Draw translucent, additive things (glows) after the solid scene,
-- without writing depth so they never hide what is behind them.
glowPass :: IO () -> IO ()
glowPass body = do
  rlDrawRenderBatchActive
  rlDisableDepthMask
  beginBlendMode BlendAdditive
  body
  endBlendMode
  rlDrawRenderBatchActive
  rlEnableDepthMask

-- | A soft halo of nested additive shells around a sphere of radius r.
-- Only meaningful inside 'glowPass'.
glow :: V3 -> Float -> Float -> RGB -> IO ()
glow p r strength col =
  mapM_ shell [(1.5, 0.30), (2.2, 0.16), (3.2, 0.08), (4.6, 0.04)]
  where
    shell (k, a) = drawSphereEx (v3 p) (r * k) 12 12 (toColorA (a * strength) col)

-- * Surfaces ----------------------------------------------------------

-- | Triangles living on the GPU, drawn with per-vertex colours.
--
-- We fill the GPU buffers ourselves, straight from packed storable
-- vectors, rather than through h-raylib's 'uploadMesh': its 'Mesh' holds
-- vertex data as Haskell lists, and marshalling millions of list
-- elements on the drawing thread froze the window. The 'Mesh' we keep
-- for 'drawMesh' carries only the vertex count and the vertex array
-- object (VAO); with a VAO, raylib never reads the vertex fields.
data Surface = Surface
  { surfMesh :: Mesh
  , surfVao :: Integer
  , surfVbos :: [Integer]
  }

type SurfaceMaterial = Material

-- | The plain material: white texture, so vertex colours show as is.
loadSurfaceMaterial :: IO SurfaceMaterial
loadSurfaceMaterial = do
  m <- loadMaterialDefault
  sh <- loadShaderFromMemory Nothing (Just (unlines surfaceShaderSource))
  pure m {material'shader = sh}

-- | Scale the surfaces' colours (the Brightness slider). Linear up to
-- 0.8, then a soft knee that eases towards white instead of clipping.
setSurfaceBrightness :: Window -> SurfaceMaterial -> Float -> IO ()
setSurfaceBrightness window m b =
  setShaderValue (material'shader m) "brightness" (ShaderUniformFloat b) window

-- | raylib's usual textured, vertex-coloured shading, times a
-- brightness, with a soft knee above 0.8.
surfaceShaderSource :: [String]
surfaceShaderSource =
    [ "#version 330"
    , "in vec2 fragTexCoord;"
    , "in vec4 fragColor;"
    , "uniform sampler2D texture0;"
    , "uniform vec4 colDiffuse;"
    , "uniform float brightness;"
    , "out vec4 finalColor;"
    , "void main() {"
    , "  vec4 c = texture(texture0, fragTexCoord) * colDiffuse * fragColor;"
    , "  // linear up to 0.8, then easing towards white instead of clipping"
    , "  vec3 x = c.rgb * brightness;"
    , "  vec3 knee = vec3(0.8) + 0.2 * (vec3(1.0) - exp(-(x - vec3(0.8)) / 0.2));"
    , "  finalColor = vec4(mix(x, knee, step(vec3(0.8), x)), c.a);"
    , "}"
    ]

-- | Upload triangles, three vertices each, interleaved in one buffer of
-- 32-bit words: per vertex x, y, z (float bits) then one word of r g b
-- a bytes, 16 bytes in all. The data comes in pieces, written one after
-- another into a GPU buffer sized for all of them, so the whole surface
-- is never joined into one more copy in RAM. Nothing when there are no
-- vertices. Must run on the drawing (GL) thread.
uploadSurface :: [VS.Vector Word32] -> IO (Maybe Surface)
uploadSurface pieces
  | n == 0 = pure Nothing
  | otherwise = do
      vao <- rlLoadVertexArray
      _ <- rlEnableVertexArray vao
      -- allocate the buffer without data, then fill it piece by piece
      vbo <- c'rlLoadVertexBuffer nullPtr (fromIntegral (totalWords * wordBytes)) (fromBool False)
      let fill _ [] = pure ()
          fill off (v : vs) = do
            VS.unsafeWith v $ \p ->
              c'rlUpdateVertexBuffer vbo (castPtr p) (fromIntegral (VS.length v * wordBytes)) (fromIntegral off)
            fill (off + VS.length v * wordBytes) vs
      fill (0 :: Int) pieces
      -- raylib's default shader takes position at location 0 and colour
      -- at location 3; texcoord and normal fall back to their defaults
      rlSetVertexAttribute 0 3 glFloat False stride 0
      rlEnableVertexAttribute 0
      rlSetVertexAttribute 3 4 glUnsignedByte True stride 12
      rlEnableVertexAttribute 3
      rlDisableVertexArray
      pure (Just (Surface (meshFor vao) vao [toInteger vbo]))
  where
    totalWords = sum (map VS.length pieces)
    wordBytes = sizeOf (0 :: Word32)
    n = totalWords `div` 4
    stride = 16
    glFloat = 0x1406
    glUnsignedByte = 0x1401
    meshFor vao =
      Mesh
        { mesh'vertexCount = n
        , mesh'triangleCount = n `div` 3
        , mesh'vertices = []
        , mesh'texcoords = []
        , mesh'texcoords2 = Nothing
        , mesh'normals = []
        , mesh'tangents = Nothing
        , mesh'colors = Nothing
        , mesh'indices = Nothing
        , mesh'animVertices = Nothing
        , mesh'animNormals = Nothing
        , mesh'boneIds = Nothing
        , mesh'boneWeights = Nothing
        , mesh'boneMatrices = Nothing
        , mesh'boneCount = 0
        , mesh'vaoId = vao
        , mesh'vboId = Nothing
        }

unloadSurface :: Surface -> IO ()
unloadSurface s = do
  rlUnloadVertexArray (surfVao s)
  mapM_ rlUnloadVertexBuffer (surfVbos s)

drawSurface :: SurfaceMaterial -> Surface -> IO ()
drawSurface mat s = drawMesh (surfMesh s) mat matrixIdentity

-- | Draw a surface moved by an offset: surfaces are stored relative to
-- the centre of the region they were computed for (single-precision
-- floats lose a deep zoom's detail far from the origin), and drawn
-- relative to the camera's centre, so this is the difference of the two.
-- | Draw a surface turned by a rotation (about its own origin) and then
-- moved by an offset: for a zoom region at any orientation.
drawSurfaceOriented :: SurfaceMaterial -> Rot -> V3 -> Surface -> IO ()
drawSurfaceOriented mat (Rot (V3 ax ay az) (V3 bx by bz) (V3 cx cy cz)) (V3 tx ty tz) s =
  drawMesh
    (surfMesh s)
    mat
    (Matrix (f ax) (f bx) (f cx) (f tx) (f ay) (f by) (f cy) (f ty) (f az) (f bz) (f cz) (f tz) 0 0 0 1)
  where
    f = realToFrac :: Double -> Float

drawSurfaceAt :: SurfaceMaterial -> V3 -> Surface -> IO ()
drawSurfaceAt mat (V3 x y z) s =
  drawMesh (surfMesh s) mat (matrixTranslate (realToFrac x) (realToFrac y) (realToFrac z))

-- | Solid surfaces, seen from both sides (we can look inside a shell
-- through a translucent one).
opaqueSurfaces :: IO () -> IO ()
opaqueSurfaces body = do
  rlDrawRenderBatchActive
  rlDisableBackfaceCulling
  body
  rlDrawRenderBatchActive
  rlEnableBackfaceCulling

-- | See-through surfaces: both sides, alpha-blended, and not writing
-- depth so shells behind still show. Draw inner shells first.
translucentSurfaces :: IO () -> IO ()
translucentSurfaces body = do
  rlDrawRenderBatchActive
  rlDisableBackfaceCulling
  rlDisableDepthMask
  body
  rlDrawRenderBatchActive
  rlEnableDepthMask
  rlEnableBackfaceCulling

-- * Volume rendering --------------------------------------------------

-- | A volume drawn as stacks of textured slices: one stack across each
-- axis, so we can always look through the stack most nearly facing the
-- camera. Slices glow additively, so their order doesn't matter.
data Slices = Slices
  { slLo :: V3
  , slHi :: V3
  -- ^ the grid's corner points
  , slN :: Int
  -- ^ grid points per side
  , slX :: [Integer]
  , slY :: [Integer]
  , slZ :: [Integer]
  -- ^ texture ids of the slices across x, y and z
  , slEscape :: Bool
  -- ^ True: texels hold escape-time data (red t, green edge strength)
  -- for 'VolumeShader' to colour with the ramp; False: baked colours
  }

-- | Upload a stack of n slices, each n x n RGBA pixels (one 'Word32'
-- each), consecutive in the vector, as linearly filtered textures. Must
-- run on the GL thread.
uploadSlices :: Int -> VS.Vector Word32 -> IO [Integer]
uploadSlices n pixels = forM [0 .. n - 1] (uploadSlice n pixels)

-- | Upload slice s of such a stack; slices can go up a few at a time.
uploadSlice :: Int -> VS.Vector Word32 -> Int -> IO Integer
uploadSlice n pixels s = VS.unsafeWith pixels $ \p -> do
  tid <-
    toInteger
      <$> c'rlLoadTexture
        (castPtr p `plusPtr` (s * n * n * sizeOf (0 :: Word32)))
        (fromIntegral n)
        (fromIntegral n)
        (fromIntegral (fromEnum RLPixelFormatUncompressedR8G8B8A8))
        1
  -- smooth between texels, and no wrapping across the edges
  rlTextureParameters tid RLTextureParamMagFilter glLinear
  rlTextureParameters tid RLTextureParamMinFilter glLinear
  rlTextureParameters tid RLTextureParamWrapS glClampToEdge
  rlTextureParameters tid RLTextureParamWrapT glClampToEdge
  pure tid
  where
    glLinear = 0x2601
    glClampToEdge = 0x812F

unloadSlices :: [Integer] -> IO ()
unloadSlices = mapM_ rlUnloadTexture

unloadVolume :: Slices -> IO ()
unloadVolume s = mapM_ unloadSlices [slX s, slY s, slZ s]

-- | Slice textures store glow at this multiple of what one slice of a
-- 128 grid adds; 'drawVolume' scales it back down for the actual
-- number of slices drawn. Storing it large keeps faint glow from
-- rounding to zero in 8 bits on fine grids.
volumeGlowScale :: Float
volumeGlowScale = 16

-- | Is the camera being dragged (right mouse button held)?
orbitDragging :: IO Bool
orbitDragging = isMouseButtonDown MouseButtonRight

-- | Draw a volume from where the camera is: the stack across the axis
-- that points most nearly at the camera, each slice a quad covering
-- the grid (half a cell beyond the outer points, so texel centres sit
-- on grid points), added onto the scene without writing depth. While
-- @quick@ (the camera is being dragged), only every k-th slice is drawn,
-- k times as bright, for at most 128: same picture, a fraction of the
-- work, so dragging stays smooth on fine grids.
--
-- The slices' corners are in the region's own frame: a box turned by
-- @rot@ about its centre. Each vertex is turned and moved so it is
-- relative to @off@ (the camera's centre in the world), in double
-- precision before it becomes a float, so a deep zoom far from the
-- origin keeps its detail. @eye@ is the camera position relative to
-- that centre.
drawVolume :: VolumeShader -> Bool -> V3 -> V3 -> Rot -> Slices -> IO ()
drawVolume (VolumeShader sh) quick eye off rot s = do
  let V3 x0 y0 z0 = slLo s
      V3 x1 y1 z1 = slHi s
      centre = 0.5 *^ (slLo s ^+^ slHi s)
      n = slN s
      -- the eye in the region's frame, relative to its centre
      V3 dx dy dz = unrotate rot (eye ^-^ (centre ^-^ off))
      half lo hi = (hi - lo) / (2 * fromIntegral (n - 1))
      (hx, hy, hz) = (half x0 x1, half y0 y1, half z0 z1)
      (ax0, ax1, ay0, ay1, az0, az1) = (x0 - hx, x1 + hx, y0 - hy, y1 + hy, z0 - hz, z1 + hz)
      at lo hi k = lo + (hi - lo) * fromIntegral k / fromIntegral (n - 1)
      f = realToFrac :: Double -> Float
      vtx u v x y z = do
        let V3 px py pz = rotate rot (V3 x y z ^-^ centre) ^+^ (centre ^-^ off)
        rlTexCoord2f u v
        rlVertex3f (f px) (f py) (f pz)
      step = if quick then max 1 (n `div` 128) else 1
      every :: [a] -> [a]
      every xs = [x | (ix, x) <- zip [0 :: Int ..] xs, ix `mod` step == 0]
      -- scale stored glow to this many slices (see 'volumeGlowScale')
      alpha =
        fromIntegral
          (round (255 * clamp01 (128 / fromIntegral n * fromIntegral step / volumeGlowScale)) :: Int)
      quad tid corners = do
        rlSetTexture tid
        rlBegin RLQuads
        rlColor4ub 255 255 255 alpha
        sequence_ corners
        rlEnd
      axis
        | abs dx >= abs dy && abs dx >= abs dz = 0 :: Int
        | abs dy >= abs dz = 1
        | otherwise = 2
  glowPass $ do
    rlDisableBackfaceCulling
    when (slEscape s) (beginShaderMode sh)
    case axis of
      -- slice i: columns y, rows z
      0 -> forM_ (every (zip [0 :: Int ..] (slX s))) $ \(i, tid) ->
        let x = at x0 x1 i
         in quad tid [vtx 0 0 x ay0 az0, vtx 1 0 x ay1 az0, vtx 1 1 x ay1 az1, vtx 0 1 x ay0 az1]
      -- slice j: columns x, rows z
      1 -> forM_ (every (zip [0 :: Int ..] (slY s))) $ \(j, tid) ->
        let y = at y0 y1 j
         in quad tid [vtx 0 0 ax0 y az0, vtx 1 0 ax1 y az0, vtx 1 1 ax1 y az1, vtx 0 1 ax0 y az1]
      -- slice k: columns x, rows y
      _ -> forM_ (every (zip [0 :: Int ..] (slZ s))) $ \(k, tid) ->
        let z = at z0 z1 k
         in quad tid [vtx 0 0 ax0 ay0 z, vtx 1 0 ax1 ay0 z, vtx 1 1 ax1 ay1 z, vtx 0 1 ax0 ay1 z]
    rlSetTexture 0
    rlDrawRenderBatchActive
    when (slEscape s) endShaderMode
    rlEnableBackfaceCulling

-- | The shader that colours escape-time volume slices with the ramp: a
-- texel's red is t, its green the edge strength; colour is the ramp at
-- t squared, glow 0.32 x edge + 0.008 x t^2 (at 'volumeGlowScale', as
-- before), times the vertex alpha. The ramp is a uniform, so changing
-- it is instant: nothing is re-baked.
newtype VolumeShader = VolumeShader Shader

loadVolumeShader :: IO VolumeShader
loadVolumeShader = VolumeShader <$> loadShaderFromMemory Nothing (Just (unlines volumeShaderSource))

-- | Set the ramp the shader uses (2 to 10 stops).
setVolumeRamp :: Window -> VolumeShader -> [RGB] -> IO ()
setVolumeRamp window (VolumeShader sh) stops = do
  let cs = take maxRampStops stops
  setShaderValue sh "rampCount" (ShaderUniformInt (length cs)) window
  setShaderValueV sh "ramp" (ShaderUniformVec3V [Vector3 r g b | RGB r g b <- cs]) window

volumeShaderSource :: [String]
volumeShaderSource =
    [ "#version 330"
    , "in vec2 fragTexCoord;"
    , "in vec4 fragColor;"
    , "uniform sampler2D texture0;"
    , "uniform int rampCount;"
    , "uniform vec3 ramp[10];"
    , "out vec4 finalColor;"
    , "vec3 rampAt(float t) {"
    , "  float x = clamp(t, 0.0, 1.0) * float(rampCount - 1);"
    , "  int i = clamp(int(floor(x)), 0, rampCount - 2);"
    , "  return mix(ramp[i], ramp[i + 1], x - float(i));"
    , "}"
    , "void main() {"
    , "  vec4 d = texture(texture0, fragTexCoord);"
    , "  float t = d.r;"
    , "  float edge = d.g;"
    , "  float glow = 0.32 * edge + 0.008 * t * t;"
    , "  finalColor = vec4(rampAt(t * t), glow * fragColor.a);"
    , "}"
    ]

-- | A floating-point buffer (16-bit half floats per channel) the size
-- of the window, for adding up volume slices. Added straight into the
-- 8-bit screen, each slice of a fine grid adds less than one step of
-- brightness (under 1/255) and most of it rounds away, so the volume
-- comes out dark; added up here first, nothing is lost, and the total
-- goes onto the screen in one pass ('composite').
data Accum = Accum
  { acFbo :: Integer
  , acTex :: Integer
  , acW :: Int
  , acH :: Int
  }

-- | An accumulation buffer for a window of this size: the old one if it
-- still fits, else a new one. Nothing if the driver will not render to
-- half-float textures (then draw the volume straight to the screen).
ensureAccum :: Maybe Accum -> Int -> Int -> IO (Maybe Accum)
ensureAccum old w h = case old of
  Just a | acW a == w && acH a == h -> pure old
  _ -> do
    -- unloading a framebuffer also frees the texture attached to it
    mapM_ (rlUnloadFramebuffer . acFbo) old
    fbo <- rlLoadFramebuffer
    tex <-
      toInteger
        <$> c'rlLoadTexture
          nullPtr
          (fromIntegral w)
          (fromIntegral h)
          (fromIntegral (fromEnum RLPixelFormatUncompressedR16G16B16A16))
          1
    rlFramebufferAttach fbo tex RLAttachmentColorChannel0 RLAttachmentTexture2D 0
    ok <- rlFramebufferComplete fbo
    if ok
      then pure (Just (Accum fbo tex w h))
      else do
        rlUnloadFramebuffer fbo
        pure Nothing

accumTarget :: Accum -> RenderTexture
accumTarget a =
  RenderTexture
    (acFbo a)
    (Texture (acTex a) (acW a) (acH a) 1 PixelFormatUncompressedR16G16B16A16)
    (Texture 0 0 0 1 PixelFormatUncompressedR8G8B8A8)

-- | Draw into the buffer (cleared first) with the given camera. Call
-- outside 'frame'. There is no depth buffer here, so what is drawn is
-- not hidden behind the stars; it is glow, added over them anyway.
accumulate :: Accum -> OrbitCam -> IO () -> IO ()
accumulate a cam body = do
  beginTextureMode (accumTarget a)
  clearBackground (Color 0 0 0 0)
  scene3D cam body
  endTextureMode

-- | Add the buffer onto the screen. Call inside 'frame', after the 3D
-- scene. (Render textures are upside down, hence the negative height.)
composite :: Window -> CompositeShader -> Float -> Accum -> IO ()
composite window (CompositeShader sh) exposure a = do
  setShaderValue sh "exposure" (ShaderUniformFloat exposure) window
  beginBlendMode BlendAddColors
  beginShaderMode sh
  drawTextureRec
    (renderTexture'texture (accumTarget a))
    (Rectangle 0 0 (fromIntegral (acW a)) (negate (fromIntegral (acH a))))
    (Vector2 0 0)
    (Color 255 255 255 255)
  endShaderMode
  endBlendMode

-- | Puts the float buffer on screen with exposure and gentle tone
-- mapping: 1 - e^(-exposure x glow). Faint glow is lifted about
-- linearly; bright cores roll off towards white instead of clipping, so
-- the exposure can be raised to bring out thin sheets.
newtype CompositeShader = CompositeShader Shader

loadCompositeShader :: IO CompositeShader
loadCompositeShader = CompositeShader <$> loadShaderFromMemory Nothing (Just (unlines compositeShaderSource))

compositeShaderSource :: [String]
compositeShaderSource =
    [ "#version 330"
    , "in vec2 fragTexCoord;"
    , "in vec4 fragColor;"
    , "uniform sampler2D texture0;"
    , "uniform float exposure;"
    , "out vec4 finalColor;"
    , "void main() {"
    , "  vec3 c = texture(texture0, fragTexCoord).rgb;"
    , "  finalColor = vec4(vec3(1.0) - exp(-exposure * c), 1.0);"
    , "}"
    ]

-- * Sky ---------------------------------------------------------------

-- | The backdrop, drawn in 2D before the 3D scene. A zenith-to-horizon-
-- to-nadir gradient whose horizon rises and falls with the camera
-- pitch, nebula glows and faint background stars fixed to directions
-- in the world, so the whole sky turns as the camera orbits.
sky :: OrbitCam -> IO ()
sky cam = do
  (w, h) <- screenSize
  let OrbitCam _ pitch _ = cam
      fovHalf = pi / 8 -- half of the 45 degree vertical field of view
      horizonY = h / 2 - (h / 2) * tan (clampF (-1.45) 1.45 pitch) / tan fovHalf
      band = h * 0.55
      zenith = RGB 0.02 0.02 0.07
      horizon = RGB 0.13 0.08 0.22
      nadir = RGB 0.03 0.05 0.09
      iw = round w
      topH = round (horizonY - band)
  if topH > 0 then drawRectangle 0 0 iw topH (toColor zenith) else pure ()
  drawRectangleGradientV 0 (round (horizonY - band)) iw (round band) (toColor zenith) (toColor horizon)
  drawRectangleGradientV 0 (round horizonY) iw (round band) (toColor horizon) (toColor nadir)
  let botY = round (horizonY + band)
      botH = round h - botY
  if botH > 0 then drawRectangle 0 botY iw botH (toColor nadir) else pure ()

  let eye = camPos cam
      fwd = normalize (V3 0 0 0 ^-^ eye)
      onSky dir = do
        Vector2 x y <- getWorldToScreen (v3 (eye ^+^ 2000 *^ dir)) (toCamera cam)
        pure (x, y, dot dir fwd)
  mapM_ (nebula onSky h) nebulae
  mapM_ (speck onSky) skyStars

nebula :: (V3 -> IO (Float, Float, Double)) -> Float -> (V3, Float, RGB) -> IO ()
nebula onSky h (dir, size, col) = do
  (x, y, facing) <- onSky (normalize dir)
  let a = realToFrac (min 1 (facing * 2.5)) * 0.35
  if facing > 0.02
    then drawCircleGradient (round x) (round y) (size * h) (toColorA a col) (toColorA 0 col)
    else pure ()

nebulae :: [(V3, Float, RGB)]
nebulae =
  [ (V3 1 0.35 0.2, 0.9, RGB 0.55 0.20 0.70)
  , (V3 (-0.6) (-0.2) 0.9, 0.8, RGB 0.10 0.45 0.55)
  , (V3 0.1 0.5 (-1), 0.7, RGB 0.70 0.40 0.15)
  , (V3 (-0.9) 0.6 (-0.4), 0.6, RGB 0.20 0.25 0.70)
  ]

speck :: (V3 -> IO (Float, Float, Double)) -> (V3, Float) -> IO ()
speck onSky (dir, bright) = do
  (x, y, facing) <- onSky dir
  if facing > 0.05
    then drawCircleV (Vector2 x y) (0.6 + bright) (toColorA (0.25 + 0.5 * bright) (RGB 0.85 0.88 1))
    else pure ()

-- | Fixed pseudo-random directions on the sphere, with a brightness.
skyStars :: [(V3, Float)]
skyStars = take 350 (go (12345 :: Int))
  where
    next s = (s * 1103515245 + 12345) `mod` 2147483648
    unit s = fromIntegral s / 2147483648 :: Double
    go s0 =
      let s1 = next s0
          s2 = next s1
          s3 = next s2
          z = 2 * unit s1 - 1
          phi = 2 * pi * unit s2
          rxy = sqrt (1 - z * z)
          b = realToFrac (unit s3) ^ (3 :: Int)
       in (V3 (rxy * cos phi) z (rxy * sin phi), b) : go s3

-- | An arrow from @p@ to @tip@: a thin shaft and a cone head, each
-- with its own colour.
arrow :: V3 -> V3 -> Float -> Color -> Color -> IO ()
arrow p tip radius shaftCol headCol = do
  let V3 px py pz = p
      V3 tx ty tz = tip
      neck = V3 (px + 0.7 * (tx - px)) (py + 0.7 * (ty - py)) (pz + 0.7 * (tz - pz))
  drawCylinderEx (v3 p) (v3 neck) radius radius 6 shaftCol
  drawCylinderEx (v3 neck) (v3 tip) (radius * 2.5) 0 8 headCol

boxWires :: Float -> Color -> IO ()
boxWires side = drawCubeWires (Vector3 0 0 0) side side side

-- | A wire cube of the given side around a point.
wireBox :: V3 -> Double -> Color -> IO ()
wireBox c side = drawCubeWires (v3 c) s s s
  where
    s = realToFrac side

line3D :: V3 -> V3 -> Color -> IO ()
line3D a b = drawLine3D (v3 a) (v3 b)

-- | Was this key pressed this frame? Letters, and [ ] - = for the zoom
-- box and slice controls.
keyPressed :: Char -> IO Bool
keyPressed ch = maybe (pure False) isKeyPressed (lookup ch keys)
  where
    keys =
      [ ('m', KeyM)
      , ('p', KeyP)
      , ('r', KeyR)
      , ('x', KeyX)
      , ('z', KeyZ)
      , ('[', KeyLeftBracket)
      , (']', KeyRightBracket)
      , ('-', KeyMinus)
      , ('=', KeyEqual)
      , ('s', KeyS)
      , ('o', KeyO)
      , ('\n', KeyEnter)
      ]

-- | A see-through dark band across the window, behind text drawn over
-- a bright picture.
darkStrip :: Float -> Float -> IO ()
darkStrip y h = do
  w <- getScreenWidth
  drawRectangle 0 (round y) w (round h) (Color 0 0 0 150)

mousePos :: IO (Float, Float)
mousePos = do
  Vector2 x y <- getMousePosition
  pure (x, y)

mouseWheel :: IO Float
mouseWheel = getMouseWheelMove

mouseDelta :: IO (Float, Float)
mouseDelta = do
  Vector2 x y <- getMouseDelta
  pure (x, y)

leftDown, rightDown, middleDown, ctrlDown, shiftDown :: IO Bool
leftDown = isMouseButtonDown MouseButtonLeft
rightDown = isMouseButtonDown MouseButtonRight
middleDown = isMouseButtonDown MouseButtonMiddle
ctrlDown = (||) <$> isKeyDown KeyLeftControl <*> isKeyDown KeyRightControl
shiftDown = (||) <$> isKeyDown KeyLeftShift <*> isKeyDown KeyRightShift

-- | A picture on the GPU: a texture id and its size in pixels.
data ImageTex = ImageTex
  { itId :: Integer
  , itW :: Int
  , itH :: Int
  }

-- | Upload w x h RGBA pixels (one 'Word32' each, rows top first). Must
-- run on the GL thread. Nearest-pixel scaling, so a coarse pass shows
-- as honest blocks rather than a blur.
uploadImage :: Int -> Int -> VS.Vector Word32 -> IO ImageTex
uploadImage w h pixels = VS.unsafeWith pixels $ \p -> do
  tid <-
    toInteger
      <$> c'rlLoadTexture
        (castPtr p)
        (fromIntegral w)
        (fromIntegral h)
        (fromIntegral (fromEnum RLPixelFormatUncompressedR8G8B8A8))
        1
  rlTextureParameters tid RLTextureParamMagFilter glNearest
  rlTextureParameters tid RLTextureParamMinFilter glLinear
  pure (ImageTex tid w h)
  where
    glNearest = 0x2600
    glLinear = 0x2601

unloadImage :: ImageTex -> IO ()
unloadImage = rlUnloadTexture . itId

-- | Draw a picture stretched over a screen rectangle.
drawImage :: ImageTex -> Float -> Float -> Float -> Float -> IO ()
drawImage t x y w h =
  drawTexturePro
    (Texture (itId t) (itW t) (itH t) 1 PixelFormatUncompressedR8G8B8A8)
    (Rectangle 0 0 (fromIntegral (itW t)) (fromIntegral (itH t)))
    (Rectangle x y w h)
    (Vector2 0 0)
    0
    (Color 255 255 255 255)

text :: String -> Float -> Float -> Int -> Color -> IO ()
text s x y size = drawText s (round x) (round y) size

-- * The escape-ramp colour dialogue --------------------------------------

-- | The dialogue's state: the stops being edited and the selected one.
data RampEdit = RampEdit
  { reStops :: [RGB]
  , reSel :: Int
  }

data RampAction = RampNone | RampApply | RampReset | RampClose
  deriving (Eq, Show)

-- | Draw the colour dialogue and handle its controls for one frame: a
-- live strip of the ramp, a row of stop swatches (click one to select
-- it), raygui's colour picker for the selected stop, and buttons to add
-- or remove a stop, reset to the defaults, apply, or close (the window's
-- X). Returns the edited state and what was asked for.
rampDialog :: RampEdit -> IO (RampEdit, RampAction)
rampDialog ed = do
  let x0 = 20
      y0 = 80
      w = 340
      h = 440
      stops = reStops ed
      k = length stops
      sel = max 0 (min (k - 1) (reSel ed))
      innerW = w - 20
  closed <- guiWindowBox (Rectangle x0 y0 w h) (Just "Escape-time colours")
  drawText "quick escape" (round x0 + 10) (round y0 + 32) 12 (Color 200 200 210 255)
  drawText "never escapes" (round (x0 + w) - 92) (round y0 + 32) 12 (Color 200 200 210 255)

  -- the ramp itself, one gradient segment per pair of stops
  let barY = round y0 + 48
      segW = innerW / fromIntegral (max 1 (k - 1))
  sequence_
    [ drawRectangleGradientH
        (round (x0 + 10 + fromIntegral i * segW))
        barY
        (ceiling segW)
        24
        (toColor a)
        (toColor b)
    | (i, (a, b)) <- zip [0 :: Int ..] (zip stops (drop 1 stops))
    ]

  -- the stops: click a swatch to edit it
  let swY = y0 + 82
      swW = min 30 ((innerW - fromIntegral (k - 1) * 4) / fromIntegral k)
      swX i = x0 + 10 + fromIntegral i * (swW + 4)
  clickedAt' <- do
    down <- isMouseButtonPressed MouseButtonLeft
    if down then Just <$> getMousePosition else pure Nothing
  let hit = case clickedAt' of
        Just m -> [i | i <- [0 .. k - 1], checkCollisionPointRec m (Rectangle (swX i) swY swW 24)]
        Nothing -> []
      sel' = case hit of
        (i : _) -> i
        [] -> sel
  sequence_
    [ do
        drawRectangle (round (swX i)) (round swY) (round swW) 24 (toColor c)
        let outline = if i == sel' then Color 255 255 255 255 else Color 90 90 110 255
        drawRectangleLinesEx (Rectangle (swX i) swY swW 24) (if i == sel' then 3 else 1) outline
    | (i, c) <- zip [0 ..] stops
    ]

  -- the picker for the selected stop (raygui puts the hue bar to its right)
  picked <- guiColorPicker (Rectangle (x0 + 10) (y0 + 120) 240 240) (Just (toColor (stops !! sel')))
  let stops1 = [if i == sel' then fromColor picked else c | (i, c) <- zip [0 ..] stops]

  -- buttons
  let by = y0 + 372
      bw = (innerW - 10) / 3
  addP <- button (x0 + 10) by bw 26 "Add stop"
  remP <- button (x0 + 15 + bw) by bw 26 "Remove stop"
  resetP <- button (x0 + 20 + 2 * bw) by bw 26 "Reset"
  applyP <- button (x0 + 10) (by + 32) innerW 26 "Apply"

  let (stops2, sel2)
        | addP && k < maxRampStops =
            -- a new stop just after the selected one, halfway to the next
            let next = if sel' + 1 < k then stops1 !! (sel' + 1) else stops1 !! sel'
                new = P.mix 0.5 (stops1 !! sel') next
             in (take (sel' + 1) stops1 ++ [new] ++ drop (sel' + 1) stops1, sel' + 1)
        | remP && k > 2 = (take sel' stops1 ++ drop (sel' + 1) stops1, max 0 (min (k - 2) sel'))
        | otherwise = (stops1, sel')
      action
        | closed = RampClose
        | applyP = RampApply
        | resetP = RampReset
        | otherwise = RampNone
  pure (RampEdit stops2 sel2, action)

fromColor :: Color -> RGB
fromColor (Color r g b _) = RGB (f r) (f g) (f b)
  where
    f x = fromIntegral x / 255

-- | The C key, which toggles the reference cube in the MGS window.
cubeKeyPressed :: IO Bool
cubeKeyPressed = isKeyPressed KeyC

-- | The S key, which toggles the stars in the MGS window.
starsKeyPressed :: IO Bool
starsKeyPressed = isKeyPressed KeyS

-- | A window frame with a title; True when its close button is pressed.
windowBox :: Float -> Float -> Float -> Float -> String -> IO Bool
windowBox x y w h title = guiWindowBox (Rectangle x y w h) (Just title)

-- | A one-line text box. Click it to start or stop editing; returns
-- whether to toggle editing, and the text.
textBox :: Float -> Float -> Float -> Float -> String -> Bool -> IO (Bool, String)
textBox x y w h s editing = guiTextBox (Rectangle x y w h) s (Just 512) editing

-- | A scrolling list to pick from: scroll index and picked item in,
-- the same out.
listView :: Float -> Float -> Float -> Float -> [String] -> Int -> Maybe Int -> IO (Int, Maybe Int)
listView x y w h items = guiListView (Rectangle x y w h) (intercalate ";" items)

button :: Float -> Float -> Float -> Float -> String -> IO Bool
button x y w h label = guiButton (Rectangle x y w h) (Just label)

-- | A slider returning the (possibly) new value.
slider :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> IO Float
slider x y w h lo hi value = snd <$> guiSliderBar (Rectangle x y w h) Nothing Nothing value lo hi

groupBox :: Float -> Float -> Float -> Float -> String -> IO ()
groupBox x y w h title = guiGroupBox (Rectangle x y w h) (Just title)
