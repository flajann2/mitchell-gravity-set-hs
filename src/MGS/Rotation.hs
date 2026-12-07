-- | Rotations in 3D, as the three columns of a rotation matrix (where the
-- x, y and z axes go). Used for zoom regions and slice planes that the
-- user turns to any orientation.
module MGS.Rotation
  ( Rot (..)
  , identityRot
  , rotate
  , unrotate
  , compose
  , axisRot
  , orthonormalize
  ) where

import MGS.Vec

-- | Columns: the images of the x, y and z axes.
data Rot = Rot !V3 !V3 !V3
  deriving (Eq, Show, Read)

identityRot :: Rot
identityRot = Rot (V3 1 0 0) (V3 0 1 0) (V3 0 0 1)

-- | Apply the rotation.
rotate :: Rot -> V3 -> V3
rotate (Rot a b c) (V3 x y z) = (x *^ a) ^+^ (y *^ b) ^+^ (z *^ c)

-- | Apply the inverse (the transpose, for a rotation).
unrotate :: Rot -> V3 -> V3
unrotate (Rot a b c) p = V3 (dot a p) (dot b p) (dot c p)

-- | @compose r s@ applies s, then r.
compose :: Rot -> Rot -> Rot
compose r (Rot a b c) = Rot (rotate r a) (rotate r b) (rotate r c)

-- | Turn by an angle (radians) about a unit axis.
axisRot :: V3 -> Double -> Rot
axisRot k theta = Rot (f (V3 1 0 0)) (f (V3 0 1 0)) (f (V3 0 0 1))
  where
    f = rotateAxisAngle k theta

-- | Undo the drift of many small composed turns: make the columns unit
-- length and at right angles again (Gram-Schmidt, keeping the first
-- column's direction and the handedness).
orthonormalize :: Rot -> Rot
orthonormalize (Rot a b _) = Rot a' b' (cross a' b')
  where
    a' = normalize a
    b' = normalize (b ^-^ dot a' b *^ a')
