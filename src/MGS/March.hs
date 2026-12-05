-- | Marching tetrahedra: slicing each grid cube into six tetrahedra.
--
-- Ported from @marching_tetrahedra.h@. Like the C++, this stops at the
-- tessellation step; generating the iso-surface mesh (@MakeMesh@) was
-- never written and is the next piece of work.
module MGS.March
  ( dicer
  , cornerOffset
  , tessellateCube
  ) where

import Data.Bits (shiftR, (.&.))

import MGS.Field (Bounds, Index3, index2coord)
import MGS.Vec (V3)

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
