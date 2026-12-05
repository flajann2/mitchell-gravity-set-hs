-- | Marching tetrahedra: slicing each grid cube into six tetrahedra,
-- and from that, iso-surfaces of the escape-iteration field.
--
-- The dicing is ported from @marching_tetrahedra.h@. 'isoSurface' is
-- the @MakeMesh@ step the C++ never got to.
module MGS.March
  ( dicer
  , cornerOffset
  , tessellateCube
  , Tri (..)
  , isoSurface
  , isoSurfaceWith
  , isoSurfacePieces
  ) where

import Control.DeepSeq (NFData (..))
import Control.Parallel.Strategies (parList, rdeepseq, rseq, withStrategy)
import Data.Bits (shiftR, (.&.))
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Foreign.Storable (Storable)

import MGS.Field (Bounds, Field (..), Index3, index2coord, linearIndex)
import MGS.Vec

-- | How a cube splits into six tetrahedra sharing the 000–111 diagonal.
-- Each corner is encoded in binary: bit 0 adds 1 to i, bit 1 to j and
-- bit 2 to k, relative to the cube's lowest corner.
dicer :: [[Int]]
dicer =
  [ [0b000, 0b001, 0b011, 0b111]
  , [0b000, 0b010, 0b011, 0b111]
  , [0b000, 0b010, 0b110, 0b111]
  , [0b000, 0b100, 0b110, 0b111]
  , [0b000, 0b100, 0b101, 0b111]
  , [0b000, 0b001, 0b101, 0b111]
  ]

cornerOffset :: Int -> Index3 -> Index3
cornerOffset bits (i, j, k) = (i + bit 0, j + bit 1, k + bit 2)
  where
    bit n = (bits `shiftR` n) .&. 1

-- | The six tetrahedra (four corner positions each) of the cube whose
-- lowest corner is at the given index.
tessellateCube :: Bounds -> Int -> Index3 -> [[V3]]
tessellateCube box n lo =
  [[index2coord box n (cornerOffset b lo) | b <- tetra] | tetra <- dicer]

-- * Iso-surfaces ------------------------------------------------------

-- | A triangle: three corners, each with a unit normal pointing out of
-- the surface (towards fewer iterations, away from the stars). The
-- corners are unpacked: a 'Tri' is 18 flat doubles, not six pointers.
data Tri
  = Tri
      {-# UNPACK #-} !V3
      {-# UNPACK #-} !V3
      {-# UNPACK #-} !V3
      {-# UNPACK #-} !V3
      {-# UNPACK #-} !V3
      {-# UNPACK #-} !V3
  deriving (Eq, Show)

instance NFData Tri where
  rnf (Tri {}) = ()

-- | The surface where the escape-iteration count crosses @iso@, by
-- marching tetrahedra. Cells count as inside when their value is at
-- least @iso@. Normals come from the field gradient (central
-- differences), so the surface shades smoothly; where the gradient
-- vanishes the triangle's own normal is used instead. Computed one
-- z-layer of cubes per spark.
isoSurface :: Field -> Double -> [Tri]
isoSurface f iso = concat (withStrategy (parList rdeepseq) (map (marchLayer f iso) (layers f)))

-- | 'isoSurface' packed straight into a storable vector: @enc@ turns
-- each triangle into its elements (vertex data for the GPU, say). Each
-- z-layer is marched and packed in its own spark and the packed pieces
-- are joined, so the boxed triangles of the whole surface never exist
-- at once: only a layer's worth per spark, which is garbage as soon as
-- it is packed. Packed, a triangle costs tens of bytes instead of the
-- hundreds its boxed 'Tri' and list cells take.
isoSurfaceWith :: (Storable a) => (Tri -> [a]) -> Field -> Double -> VS.Vector a
isoSurfaceWith enc f iso = VS.concat (isoSurfacePieces enc f iso)

-- | 'isoSurfaceWith' without the final join: one packed piece per
-- z-layer. Joining copies the whole surface, so a consumer that can
-- take the pieces one by one (a GPU upload) saves that second copy.
isoSurfacePieces :: (Storable a) => (Tri -> [a]) -> Field -> Double -> [VS.Vector a]
isoSurfacePieces enc f iso =
  filter (not . VS.null) $
    withStrategy (parList rseq) [pack (marchLayer f iso k) | k <- layers f]
  where
    -- a storable vector in WHNF is fully built, so rseq is enough
    pack = VS.fromList . concatMap enc

-- | The z-layers of cubes in a field.
layers :: Field -> [Int]
layers f = [0 .. fieldCube f - 2]

-- | The surface triangles in one z-layer of cubes.
marchLayer :: Field -> Double -> Int -> [Tri]
marchLayer f iso = layer
  where
    n = fieldCube f
    box = fieldBounds f
    vals = fieldIters f
    val :: Index3 -> Double
    val (i, j, k) = realToFrac (vals VU.! linearIndex n (i, j, k))
    pos = index2coord box n

    -- outward normal: down the gradient of the field
    normalAt (i, j, k) =
      normalize (V3 (diff (\m -> (m, j, k)) i) (diff (\m -> (i, m, k)) j) (diff (\m -> (i, j, m)) k))
    diff at m = val (at (max 0 (m - 1))) - val (at (min (n - 1) (m + 1)))

    layer k = concat [cube (i, j, k) | j <- [0 .. n - 2], i <- [0 .. n - 2]]

    cube lo
      | mn >= iso || mx < iso = [] -- no crossing in this cube
      | otherwise = concatMap (tetra . map (`cornerOffset` lo)) dicer
      where
        vs = [val (cornerOffset b lo) | b <- [0 .. 7]]
        mn = minimum vs
        mx = maximum vs

    tetra corners = case (ins, outs) of
      ([a], [b, c, d]) -> [tri (edge a b) (edge a c) (edge a d)]
      ([b, c, d], [a]) -> [tri (edge a b) (edge a c) (edge a d)]
      ([a, b], [c, d]) ->
        let ac = edge a c; ad = edge a d; bd = edge b d; bc = edge b c
         in [tri ac ad bd, tri ac bd bc]
      _ -> []
      where
        ins = filter (\c -> val c >= iso) corners
        outs = filter (\c -> val c < iso) corners

    -- where the surface crosses the edge between an inside and an
    -- outside corner, with the normal interpolated the same way
    edge a b =
      let va = val a
          vb = val b
          t = if va == vb then 0.5 else (iso - va) / (vb - va)
          lerp p q = p ^+^ t *^ (q ^-^ p)
       in (lerp (pos a) (pos b), lerp (normalAt a) (normalAt b))

    tri (p0, n0) (p1, n1) (p2, n2) = Tri p0 (fix n0) p1 (fix n1) p2 (fix n2)
      where
        face = normalize (cross (p1 ^-^ p0) (p2 ^-^ p0))
        fix m = if normSq m < 1e-12 then face else normalize m
