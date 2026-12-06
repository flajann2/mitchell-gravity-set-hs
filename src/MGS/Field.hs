-- | The Mitchell Gravity Set itself: a cube of grid cells, each holding
-- how many iterations a free point mass starting there at rest took to
-- escape, as a fractional 'escapeTime' (or the iteration limit).
--
-- Ported from the C++ @Field@ / @StarField@. The C++ never finished
-- @render_with_callback@; 'renderField' completes it, in parallel.
module MGS.Field
  ( Bounds (..)
  , Index3
  , Field (..)
  , cubeBounds
  , linearIndex
  , index2coord
  , coord2index
  , renderField
  , smoothField
  , fieldAt
  ) where

import Control.Parallel.Strategies (parList, rdeepseq, withStrategy)
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word8)

import MGS.Physics
import MGS.Vec

-- | Bounding box: negative-most and positive-most corners.
data Bounds = Bounds
  { boundsLo :: !V3
  , boundsHi :: !V3
  }
  deriving (Eq, Show)

type Index3 = (Int, Int, Int)

data Field = Field
  { fieldBounds :: !Bounds
  , fieldCube :: !Int
  -- ^ cells per side (at least 2)
  , fieldIters :: !(VU.Vector Float)
  -- ^ fractional escape iterations ('escapeTime'), x fastest then y
  -- then z, stored single precision: half the memory (67 MB rather than
  -- 134 at 256 per side), and far more precision than the surfaces need
  , fieldBasins :: !(VU.Vector Word8)
  -- ^ per cell, the index of the star its point came closest to
  -- ('escapeAndClosest'), same order
  }
  deriving (Show)

-- | A cube from -r to +r on every axis.
cubeBounds :: Double -> Bounds
cubeBounds r = Bounds (V3 (-r) (-r) (-r)) (V3 r r r)

-- | Same layout as the C++ @operator[]@: i + j·n + k·n².
linearIndex :: Int -> Index3 -> Int
linearIndex n (i, j, k) = i + n * (j + n * k)

index2coord :: Bounds -> Int -> Index3 -> V3
index2coord (Bounds (V3 lx ly lz) (V3 hx hy hz)) n (i, j, k) =
  V3 (at lx hx i) (at ly hy j) (at lz hz k)
  where
    at lo hi m = lo + (hi - lo) * fromIntegral m / fromIntegral (n - 1)

-- | Nearest-lower grid index for a coordinate, or 'Nothing' when it lies
-- outside the box. (The C++ version silently wrote out of bounds.)
coord2index :: Bounds -> Int -> V3 -> Maybe Index3
coord2index (Bounds (V3 lx ly lz) (V3 hx hy hz)) n (V3 x y z) =
  (,,) <$> ix lx hx x <*> ix ly hy y <*> ix lz hz z
  where
    ix lo hi c
      | c < lo || c > hi = Nothing
      | otherwise = Just (truncate ((c - lo) / (hi - lo) * fromIntegral (n - 1)))

-- | Compute the whole field. Each z-slice is computed in parallel.
renderField :: FieldParms -> [Star] -> Bounds -> Int -> Field
renderField fp stars box n
  | n < 2 = error "renderField: need at least 2 cells per side"
  | otherwise = Field box n (VU.concat (map fst slices)) (VU.concat (map snd slices))
  where
    com = centerOfMass stars
    cell idx = escapeAndClosest fp stars com (PosVel (index2coord box n idx) zeroV)
    -- generated straight into an unboxed vector: no boxed list of the
    -- slice's n^2 values in between
    slice k =
      VU.unzip . VU.generate (n * n) $ \ij ->
        let (j, i) = ij `divMod` n
            (t, s) = cell (i, j, k)
         in (realToFrac t, fromIntegral (min 255 s))
    slices = withStrategy (parList rdeepseq) (map slice [0 .. n - 1])

fieldAt :: Field -> Index3 -> Maybe Double
fieldAt f idx@(i, j, k)
  | any (\m -> m < 0 || m >= n) [i, j, k] = Nothing
  | otherwise = Just (realToFrac (fieldIters f VU.! linearIndex n idx))
  where
    n = fieldCube f

-- | Gaussian blur of a field, standard deviation @sigma@ in grid cells,
-- as three one-dimensional passes (x, then y, then z), clamping at the
-- edges. Escape times jump between neighbouring cells near the set's
-- boundary; blurring turns those cliffs into slopes, so iso-surfaces
-- pass smoothly between cells instead of hugging the grid, and lone
-- specks fade out. Detail finer than @sigma@ is lost. @sigma@ below
-- 0.05 returns the field unchanged.
smoothField :: Double -> Field -> Field
smoothField sigma f
  | sigma < 0.05 || n < 2 = f
  | otherwise = f {fieldIters = pass (n * n) (pass n (pass 1 (fieldIters f)))}
  where
    n = fieldCube f
    r = max 1 (ceiling (3 * sigma)) :: Int
    raw = [exp (negate (fromIntegral (d * d)) / (2 * sigma * sigma)) | d <- [-r .. r]]
    weights = VU.fromList (map (\w -> realToFrac (w / sum raw)) raw) :: VU.Vector Float

    -- blur along the axis whose neighbours are @stride@ apart
    pass :: Int -> VU.Vector Float -> VU.Vector Float
    pass stride v =
      VU.concat (withStrategy (parList rdeepseq) [slice k | k <- [0 .. n - 1]])
      where
        slice k = VU.generate (n * n) $ \o ->
          let idx = k * n * n + o
              c = (idx `div` stride) `mod` n -- coordinate along the axis
              base = idx - c * stride
              tap t w = w * v VU.! (base + max 0 (min (n - 1) (c + t)) * stride)
           in VU.sum (VU.imap (\ti w -> tap (ti - r) w) weights)
