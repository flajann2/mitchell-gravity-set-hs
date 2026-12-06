-- | Computing the escape field on the graphics card.
--
-- raylib targets OpenGL 3.3, which has no compute shaders, so the work
-- is done by a fragment shader: each pixel of an n x n render texture
-- is one grid cell of one z-slice, and the shader runs that cell's
-- whole trajectory, exactly as 'MGS.Physics.escapeAndClosest' does
-- (same Euler step, escape test and interpolation, same closest-star
-- tracking), in single precision. It writes the escape time as 16 bits
-- (red and green) and the closest star in blue; we read each slice back
-- and assemble a 'Field', which the rest of the pipeline uses as if the
-- CPU had made it.
--
-- GL calls must come from the drawing thread, so a run is advanced a
-- little each frame, within a time budget, and the window stays
-- responsive. To keep each step short even on a fine grid, a slice is
-- drawn in bands of rows (about 64k cells each), not all at once. Single precision means chaotic trajectories can end
-- differently from the CPU's double precision in places; the set's
-- structure is the same.
module GpuField
  ( GpuField
  , loadGpuField
  , gpuAvailable
  , FieldRequest (..)
  , GpuRun
  , runRequest
  , startRun
  , stepRun
  , GpuSlice
  , loadGpuSlice
  , gpuSliceAvailable
  , slicePrecise
  , SliceRun
  , startSlice
  , stepSlice
  , sliceRunDone
  ) where

import Control.Concurrent (MVar)
import Control.Monad (forM_, when)
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM
import Data.Word (Word8)
import Foreign.Marshal.Alloc (free)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peekByteOff)
import Raylib.Core
  ( beginShaderMode
  , beginTextureMode
  , endShaderMode
  , endTextureMode
  , getTime
  , loadShaderFromMemory
  , setShaderValue
  , setShaderValueV
  )
import Raylib.Core.Shapes (drawRectangle)
import Raylib.Core.Textures (loadRenderTexture, unloadRenderTexture)
import Raylib.Internal (WindowResources)
import Raylib.Types
import Raylib.Util.RLGL (c'rlReadTexturePixels, rlGetShaderIdDefault)

import MGS.Field (Bounds (..), Field (..))
import MGS.Physics
import MGS.Slice (SlicePlane (..))
import MGS.Vec (V3 (..))

-- | The shader, and a render texture kept for reuse at one size.
data GpuField = GpuField
  { gfShader :: Shader
  , gfOk :: Bool
  -- ^ did the shader compile? (raylib falls back to its default shader)
  , gfTarget :: Maybe ((Int, Int), RenderTexture)
  -- ^ width and band height it was made for
  }

-- | A field the worker thread wants computed, and where to put it.
data FieldRequest = FieldRequest
  { frJob :: Int
  , frParms :: FieldParms
  , frStars :: [Star]
  , frBox :: Bounds
  , frN :: Int
  , frReply :: MVar Field
  }

-- | A field being computed, slice by slice.
data GpuRun = GpuRun
  { grReq :: FieldRequest
  , grNext :: !Int
  -- ^ the next z-slice to compute
  , grRow :: !Int
  -- ^ the next band within it starts at this row
  , grIters :: VUM.IOVector Float
  , grBasins :: VUM.IOVector Word8
  }

runRequest :: GpuRun -> FieldRequest
runRequest = grReq

-- | Most stars the shader takes (the largest arrangement has 20).
maxShaderStars :: Int
maxShaderStars = 64

loadGpuField :: IO GpuField
loadGpuField = do
  sh <- loadShaderFromMemory Nothing (Just fragmentShader)
  def <- rlGetShaderIdDefault
  let ok = shader'id sh /= def
  when (not ok) $
    putStrLn "MGS: the field shader did not compile; computing on the CPU instead"
  pure (GpuField sh ok Nothing)

gpuAvailable :: GpuField -> Bool
gpuAvailable = gfOk

-- | Begin computing a request: set the shader's per-run inputs and make
-- room for the result.
startRun :: WindowResources -> GpuField -> FieldRequest -> IO (GpuField, GpuRun)
startRun wr gf req = do
  let n = frN req
      fp = frParms req
      stars = frStars req
      Bounds lo hi = frBox req
      sh = gfShader gf
      set name val = setShaderValue sh name val wr
  gf' <- ensureTarget wr gf n (bandRows n)
  set "boxLo" (ShaderUniformVec3 (vec3 lo))
  set "boxHi" (ShaderUniformVec3 (vec3 hi))
  set "n" (ShaderUniformInt n)
  setPhysics wr sh fp stars
  iters <- VUM.unsafeNew (n * n * n)
  basins <- VUM.unsafeNew (n * n * n)
  pure (gf', GpuRun req 0 0 iters basins)

-- | The uniforms every escape shader shares: gravity, step, escape
-- radius, limit and the stars (at most 'maxShaderStars').
setPhysics :: WindowResources -> Shader -> FieldParms -> [Star] -> IO ()
setPhysics wr sh fp allStars = do
  let set name val = setShaderValue sh name val wr
      stars = take maxShaderStars allStars
  set "com" (ShaderUniformVec3 (vec3 (centerOfMass allStars)))
  set "G" (ShaderUniformFloat (realToFrac (gravConst fp)))
  set "dt" (ShaderUniformFloat (realToFrac (deltaT fp)))
  set "escapeR" (ShaderUniformFloat (realToFrac (escapeRadius fp)))
  set "limit" (ShaderUniformInt (iterLimit fp))
  set "starCount" (ShaderUniformInt (length stars))
  when (not (null stars)) $
    setShaderValueV sh "stars" (ShaderUniformVec4V [Vector4 (f x) (f y) (f z) (f m) | Star m (V3 x y z) <- stars]) wr
  where
    f = realToFrac :: Double -> Float

-- | Compute slices until the time budget (seconds) is used up, at least
-- one. Right the finished field once every slice is done.
stepRun :: WindowResources -> GpuField -> GpuRun -> Double -> IO (Either GpuRun Field)
stepRun wr gf run budget = do
  t0 <- getTime
  let n = frN (grReq run)
      go r
        | grNext r >= n = Right <$> finish r
        | otherwise = do
            band wr gf r
            t <- getTime
            let row = grRow r + bandRows n
                r'
                  | row >= n = r {grNext = grNext r + 1, grRow = 0}
                  | otherwise = r {grRow = row}
            if t - t0 < budget then go r' else pure (Left r')
  go run
  where
    finish r = do
      iters <- VU.unsafeFreeze (grIters r)
      basins <- VU.unsafeFreeze (grBasins r)
      pure (Field (frBox (grReq r)) (frN (grReq r)) iters basins)

-- | Rows per band for a grid of side n: about 64k cells per draw.
bandRows :: Int -> Int
bandRows n = max 1 (min n (65536 `div` n))

-- | Render one band of rows of one z-slice with the shader and copy it
-- into the run.
band :: WindowResources -> GpuField -> GpuRun -> IO ()
band wr gf run = case gfTarget gf of
  Nothing -> pure ()
  Just (_, rt) -> do
    let req = grReq run
        n = frN req
        k = grNext run
        row0 = grRow run
        bh = bandRows n
        rows = min bh (n - row0)
        Bounds (V3 _ _ z0) (V3 _ _ z1) = frBox req
        z = z0 + (z1 - z0) * fromIntegral k / fromIntegral (n - 1)
        limit = fromIntegral (iterLimit (frParms req)) :: Float
        sh = gfShader gf
    beginTextureMode rt
    beginShaderMode sh
    -- the per-slice input; it is read when the batch is drawn, at
    -- endShaderMode, after this
    setShaderValue sh "zCoord" (ShaderUniformFloat (realToFrac z)) wr
    setShaderValue sh "rowOffset" (ShaderUniformInt row0) wr
    drawRectangle 0 0 n bh (Color 255 255 255 255)
    endShaderMode
    endTextureMode
    let tex = renderTexture'texture rt
    px <-
      c'rlReadTexturePixels
        (fromIntegral (texture'id tex))
        (fromIntegral n)
        (fromIntegral bh)
        (fromIntegral (fromEnum PixelFormatUncompressedR8G8B8A8))
    if px == nullPtr
      then pure ()
      else do
        let base = k * n * n + row0 * n
        forM_ [0 .. rows * n - 1] $ \o -> do
          (hiB, loB, b) <- texel px o
          let q = fromIntegral hiB * 256 + fromIntegral loB :: Int
          VUM.unsafeWrite (grIters run) (base + o) (fromIntegral q / 65535 * limit)
          VUM.unsafeWrite (grBasins run) (base + o) b
        free px

texel :: Ptr () -> Int -> IO (Word8, Word8, Word8)
texel p o = do
  r <- peekByteOff (castPtr p :: Ptr Word8) (4 * o)
  g <- peekByteOff (castPtr p :: Ptr Word8) (4 * o + 1)
  b <- peekByteOff (castPtr p :: Ptr Word8) (4 * o + 2)
  pure (r, g, b)

-- | A render texture n wide and h high, reusing the last one if it fits.
ensureTarget :: WindowResources -> GpuField -> Int -> Int -> IO GpuField
ensureTarget wr gf n h = case gfTarget gf of
  Just (m, _) | m == (n, h) -> pure gf
  old -> do
    forM_ old $ \(_, rt) -> unloadRenderTexture rt wr
    rt <- loadRenderTexture n h
    pure gf {gfTarget = Just ((n, h), rt)}

-- * 2D slices on the graphics card ----------------------------------------

-- | The slice shader and its render texture, as 'GpuField' has.
data GpuSlice = GpuSlice
  { gsShader :: Shader
  , gsOk :: Bool
  , gsTarget :: Maybe ((Int, Int), RenderTexture)
  }

loadGpuSlice :: IO GpuSlice
loadGpuSlice = do
  sh <- loadShaderFromMemory Nothing (Just sliceShader)
  def <- rlGetShaderIdDefault
  let ok = shader'id sh /= def
  when (not ok) $
    putStrLn "MGS: the slice shader did not compile; computing slices on the CPU instead"
  pure (GpuSlice sh ok Nothing)

gpuSliceAvailable :: GpuSlice -> Bool
gpuSliceAvailable = gsOk

-- | Can single-precision floats tell this slice's neighbouring pixels
-- apart? The same test as for the 3D field: a pixel must be well over
-- the float spacing at the slice's distance from the origin.
slicePrecise :: SlicePlane -> Int -> Int -> Bool
slicePrecise (SlicePlane (V3 x y z) _ _ h) w hgt = pixel > 32 * 1.2e-7 * reach
  where
    pixel = 2 * h / fromIntegral (max 1 (min w hgt))
    reach = maximum (map abs [x, y, z]) + 1.5 * h * fromIntegral (max w hgt) / fromIntegral (max 1 (min w hgt))

-- | A slice being computed, a band of rows at a time.
data SliceRun = SliceRun
  { srW :: !Int
  , srH :: !Int
  , srRow :: !Int
  -- ^ the next band starts at this row (0 = top)
  , srLimit :: !Float
  , srIters :: VUM.IOVector Float
  , srBasins :: VUM.IOVector Word8
  }

sliceRunDone :: SliceRun -> Bool
sliceRunDone r = srRow r >= srH r

-- | Begin a w x h slice: the plane, the physics, and room for the result.
startSlice :: WindowResources -> GpuSlice -> FieldParms -> [Star] -> SlicePlane -> Int -> Int -> IO (GpuSlice, SliceRun)
startSlice wr gs fp stars (SlicePlane c u v h) w hgt = do
  let sh = gsShader gs
      set name val = setShaderValue sh name val wr
      s = fromIntegral (max 1 (min w hgt)) :: Double
  gs' <- ensureSliceTarget wr gs w (bandRows' w hgt)
  set "centre" (ShaderUniformVec3 (vec3 c))
  -- a pixel step along u and v, in world units, and the window's size
  set "du" (ShaderUniformVec3 (vec3 (scaleV (2 * h / s) u)))
  set "dv" (ShaderUniformVec3 (vec3 (scaleV (2 * h / s) v)))
  set "size" (ShaderUniformVec2 (Vector2 (fromIntegral w) (fromIntegral hgt)))
  setPhysics wr sh fp stars
  iters <- VUM.unsafeNew (w * hgt)
  basins <- VUM.unsafeNew (w * hgt)
  pure (gs', SliceRun w hgt 0 (fromIntegral (iterLimit fp)) iters basins)
  where
    scaleV k (V3 a b d) = V3 (k * a) (k * b) (k * d)

-- | Compute bands until the time budget (seconds) is used, at least one;
-- the escape times and closest stars, rows top first, once all are done.
stepSlice :: WindowResources -> GpuSlice -> SliceRun -> Double -> IO (Either SliceRun (VU.Vector Float, VU.Vector Word8))
stepSlice wr gs run budget = do
  t0 <- getTime
  let go r
        | sliceRunDone r = do
            iters <- VU.unsafeFreeze (srIters r)
            basins <- VU.unsafeFreeze (srBasins r)
            pure (Right (iters, basins))
        | otherwise = do
            sliceBand wr gs r
            t <- getTime
            let r' = r {srRow = srRow r + bandRows' (srW r) (srH r)}
            if sliceRunDone r' || t - t0 < budget then go r' else pure (Left r')
  go run

-- | Rows per band: about 64k pixels per draw.
bandRows' :: Int -> Int -> Int
bandRows' w h = max 1 (min h (65536 `div` max 1 w))

sliceBand :: WindowResources -> GpuSlice -> SliceRun -> IO ()
sliceBand wr gs run = case gsTarget gs of
  Nothing -> pure ()
  Just (_, rt) -> do
    let w = srW run
        h = srH run
        row0 = srRow run
        bh = bandRows' w h
        rows = min bh (h - row0)
        sh = gsShader gs
    beginTextureMode rt
    beginShaderMode sh
    setShaderValue sh "rowOffset" (ShaderUniformInt row0) wr
    drawRectangle 0 0 w bh (Color 255 255 255 255)
    endShaderMode
    endTextureMode
    let tex = renderTexture'texture rt
    px <-
      c'rlReadTexturePixels
        (fromIntegral (texture'id tex))
        (fromIntegral w)
        (fromIntegral bh)
        (fromIntegral (fromEnum PixelFormatUncompressedR8G8B8A8))
    if px == nullPtr
      then pure ()
      else do
        -- texture row r holds image row row0 + r ('sliceShader')
        forM_ [0 .. rows * w - 1] $ \o -> do
          (hiB, loB, b) <- texel px o
          let q = fromIntegral hiB * 256 + fromIntegral loB :: Int
          VUM.unsafeWrite (srIters run) (row0 * w + o) (fromIntegral q / 65535 * srLimit run)
          VUM.unsafeWrite (srBasins run) (row0 * w + o) b
        free px

ensureSliceTarget :: WindowResources -> GpuSlice -> Int -> Int -> IO GpuSlice
ensureSliceTarget wr gs w h = case gsTarget gs of
  Just (m, _) | m == (w, h) -> pure gs
  old -> do
    forM_ old $ \(_, rt) -> unloadRenderTexture rt wr
    rt <- loadRenderTexture w h
    pure gs {gsTarget = Just ((w, h), rt)}

-- | One pixel = one point of the slice: pixel (x, row) of a w x h image,
-- row 0 at the top, at centre + a du + b dv with a and b in pixels from
-- the middle, matching 'MGS.Slice.sliceField'.
sliceShader :: String
sliceShader =
  escapeShader
    [ "uniform vec3 centre;"
    , "uniform vec3 du;"
    , "uniform vec3 dv;"
    , "uniform vec2 size;"
    ]
    [ "  ivec2 ij = ivec2(gl_FragCoord.xy) + ivec2(0, rowOffset);"
    , "  float a = (float(ij.x) + 0.5) - 0.5 * size.x;"
    , "  float b = 0.5 * size.y - (float(ij.y) + 0.5);"
    , "  vec3 p = centre + a * du + b * dv;"
    ]

vec3 :: V3 -> Vector3
vec3 (V3 x y z) = Vector3 (realToFrac x) (realToFrac y) (realToFrac z)

-- | One pixel = one grid cell of the slice at height zCoord.
fragmentShader :: String
fragmentShader =
  escapeShader
    [ "uniform vec3 boxLo;"
    , "uniform vec3 boxHi;"
    , "uniform int n;"
    , "uniform float zCoord;"
    ]
    [ "  ivec2 ij = ivec2(gl_FragCoord.xy) + ivec2(0, rowOffset);"
    , "  float span = float(n - 1);"
    , "  vec3 p = vec3(mix(boxLo.x, boxHi.x, float(ij.x) / span),"
    , "                mix(boxLo.y, boxHi.y, float(ij.y) / span),"
    , "                zCoord);"
    ]

-- | A fragment shader that runs one point's whole trajectory per pixel
-- and writes its escape time (16 bits, red and green, as a fraction of
-- the limit) and closest star (blue). The first lines declare the
-- shader's own uniforms; the second set the starting point @p@ from the
-- pixel (and the band's @rowOffset@). Mirrors
-- MGS.Physics.escapeAndClosest; keep the two in step.
escapeShader :: [String] -> [String] -> String
escapeShader uniforms position =
  unlines $
    [ "#version 330"
    , "out vec4 finalColor;"
    , "uniform int rowOffset;"
    ]
      ++ uniforms
      ++ [ "uniform vec3 com;"
    , "uniform float G;"
    , "uniform float dt;"
    , "uniform float escapeR;"
    , "uniform int limit;"
    , "uniform int starCount;"
    , "uniform vec4 stars[64];"
    , ""
    , "void main() {"
         ]
      ++ position
      ++ [ "  vec3 v = vec3(0.0);"
    , "  int best = 0;"
    , "  float bestD = 1e30;"
    , "  for (int s = 0; s < starCount; s++) {"
    , "    float sd = length(p - stars[s].xyz);"
    , "    if (sd < bestD) { bestD = sd; best = s; }"
    , "  }"
    , "  float t = float(limit);"
    , "  float prev = -1.0;"
    , "  for (int i = 0; i <= limit; i++) {"
    , "    float d = length(p - com);"
    , "    if (d > escapeR) {"
    , "      t = prev < 0.0 ? 0.0 : float(i - 1) + (escapeR - prev) / (d - prev);"
    , "      break;"
    , "    }"
    , "    if (i >= limit) { t = float(limit); break; }"
    , "    vec3 a = vec3(0.0);"
    , "    for (int s = 0; s < starCount; s++) {"
    , "      vec3 rv = p - stars[s].xyz;"
    , "      float r2 = dot(rv, rv);"
    , "      if (r2 > 0.0) a += (-G * stars[s].w / (r2 * sqrt(r2))) * rv;"
    , "    }"
    , "    v += dt * a;"
    , "    p += dt * v;"
    , "    for (int s = 0; s < starCount; s++) {"
    , "      float sd = length(p - stars[s].xyz);"
    , "      if (sd < bestD) { bestD = sd; best = s; }"
    , "    }"
    , "    prev = d;"
    , "  }"
    , "  uint q = uint(clamp(t / float(max(limit, 1)), 0.0, 1.0) * 65535.0 + 0.5);"
    , "  finalColor = vec4(float(q >> 8u) / 255.0, float(q & 255u) / 255.0, float(best) / 255.0, 1.0);"
    , "}"
    ]
