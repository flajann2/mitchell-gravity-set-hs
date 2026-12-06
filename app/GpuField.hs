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
      stars = take maxShaderStars (frStars req)
      Bounds lo hi = frBox req
      sh = gfShader gf
      set name val = setShaderValue sh name val wr
  gf' <- ensureTarget wr gf n (bandRows n)
  set "boxLo" (ShaderUniformVec3 (vec3 lo))
  set "boxHi" (ShaderUniformVec3 (vec3 hi))
  set "n" (ShaderUniformInt n)
  set "com" (ShaderUniformVec3 (vec3 (centerOfMass (frStars req))))
  set "G" (ShaderUniformFloat (realToFrac (gravConst fp)))
  set "dt" (ShaderUniformFloat (realToFrac (deltaT fp)))
  set "escapeR" (ShaderUniformFloat (realToFrac (escapeRadius fp)))
  set "limit" (ShaderUniformInt (iterLimit fp))
  set "starCount" (ShaderUniformInt (length stars))
  when (not (null stars)) $
    setShaderValueV sh "stars" (ShaderUniformVec4V [Vector4 (f x) (f y) (f z) (f m) | Star m (V3 x y z) <- stars]) wr
  iters <- VUM.unsafeNew (n * n * n)
  basins <- VUM.unsafeNew (n * n * n)
  pure (gf', GpuRun req 0 0 iters basins)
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

vec3 :: V3 -> Vector3
vec3 (V3 x y z) = Vector3 (realToFrac x) (realToFrac y) (realToFrac z)

-- | One pixel = one grid cell of the slice at height zCoord. Mirrors
-- MGS.Physics.escapeAndClosest; keep the two in step.
fragmentShader :: String
fragmentShader =
  unlines
    [ "#version 330"
    , "out vec4 finalColor;"
    , "uniform vec3 boxLo;"
    , "uniform vec3 boxHi;"
    , "uniform int n;"
    , "uniform float zCoord;"
    , "uniform int rowOffset;"
    , "uniform vec3 com;"
    , "uniform float G;"
    , "uniform float dt;"
    , "uniform float escapeR;"
    , "uniform int limit;"
    , "uniform int starCount;"
    , "uniform vec4 stars[64];"
    , ""
    , "void main() {"
    , "  ivec2 ij = ivec2(gl_FragCoord.xy) + ivec2(0, rowOffset);"
    , "  float span = float(n - 1);"
    , "  vec3 p = vec3(mix(boxLo.x, boxHi.x, float(ij.x) / span),"
    , "                mix(boxLo.y, boxHi.y, float(ij.y) / span),"
    , "                zCoord);"
    , "  vec3 v = vec3(0.0);"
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
