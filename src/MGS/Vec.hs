-- | Minimal strict 3-vector algebra for the Mitchell Gravity Set.
--
-- Ported from the C++ @mgs::Vector@ template. We only ever need three
-- dimensions, so a strict unpacked record is both simpler and faster
-- than the general @std::vector@-backed version.
module MGS.Vec
  ( V3 (..)
  , zeroV
  , (^+^)
  , (^-^)
  , (*^)
  , (^/)
  , negateV
  , dot
  , cross
  , normSq
  , norm
  , normalize
  , axisAngleTo
  , rotateAxisAngle
  , raySphere
  ) where

import Control.DeepSeq (NFData (..))

data V3 = V3 {-# UNPACK #-} !Double {-# UNPACK #-} !Double {-# UNPACK #-} !Double
  deriving (Eq, Show, Read)

instance NFData V3 where
  rnf (V3 _ _ _) = ()

infixl 6 ^+^, ^-^
infixl 7 *^, ^/

zeroV :: V3
zeroV = V3 0 0 0

(^+^) :: V3 -> V3 -> V3
V3 a b c ^+^ V3 x y z = V3 (a + x) (b + y) (c + z)
{-# INLINE (^+^) #-}

(^-^) :: V3 -> V3 -> V3
V3 a b c ^-^ V3 x y z = V3 (a - x) (b - y) (c - z)
{-# INLINE (^-^) #-}

(*^) :: Double -> V3 -> V3
s *^ V3 x y z = V3 (s * x) (s * y) (s * z)
{-# INLINE (*^) #-}

(^/) :: V3 -> Double -> V3
V3 x y z ^/ s = V3 (x / s) (y / s) (z / s)
{-# INLINE (^/) #-}

negateV :: V3 -> V3
negateV (V3 x y z) = V3 (negate x) (negate y) (negate z)

dot :: V3 -> V3 -> Double
dot (V3 a b c) (V3 x y z) = a * x + b * y + c * z
{-# INLINE dot #-}

-- | Cross product, u × v (Sarrus's rule, as in the C++ version).
cross :: V3 -> V3 -> V3
cross (V3 u0 u1 u2) (V3 v0 v1 v2) =
  V3 (u1 * v2 - u2 * v1) (u2 * v0 - u0 * v2) (u0 * v1 - u1 * v0)

normSq :: V3 -> Double
normSq v = dot v v
{-# INLINE normSq #-}

norm :: V3 -> Double
norm = sqrt . normSq
{-# INLINE norm #-}

-- | Unit vector in the same direction. The zero vector stays zero
-- (the C++ version divided by zero here).
normalize :: V3 -> V3
normalize v
  | n == 0 = zeroV
  | otherwise = v ^/ n
  where
    n = norm v

-- | The rotation that carries unit vector @from@ onto unit vector @to@,
-- as an (axis, angle in radians) pair. This replaces the C++
-- @rotateToVector@ quaternion (including its unexplained x sign flip,
-- which was a Qt DataVisualization quirk) and is what raylib's
-- @drawModelEx@ wants. Parallel and antiparallel inputs are handled.
axisAngleTo :: V3 -> V3 -> (V3, Double)
axisAngleTo from to
  | n < eps = if d > 0 then (V3 0 1 0, 0) else (perpendicular from, pi)
  | otherwise = (axis ^/ n, acos (max (-1) (min 1 d)))
  where
    axis = cross from to
    n = norm axis
    d = dot from to
    eps = 1e-12

-- | Any unit vector perpendicular to the given one.
perpendicular :: V3 -> V3
perpendicular v@(V3 x _ _)
  | abs x < 0.9 = normalize (cross v (V3 1 0 0))
  | otherwise = normalize (cross v (V3 0 1 0))

-- | Rodrigues' rotation of a vector about a unit axis.
rotateAxisAngle :: V3 -> Double -> V3 -> V3
rotateAxisAngle k theta v =
  (c *^ v) ^+^ (s *^ cross k v) ^+^ (((1 - c) * dot k v) *^ k)
  where
    c = cos theta
    s = sin theta

-- | Distance along a ray (origin @o@, unit direction @d@) to where it
-- first meets a sphere (centre @c@, radius @r@), if it does at all in
-- front of the origin. Used to pick stars with the mouse.
raySphere :: V3 -> V3 -> V3 -> Double -> Maybe Double
raySphere o d c r
  | disc < 0 = Nothing
  | tNear >= 0 = Just tNear
  | tFar >= 0 = Just tFar -- the origin is inside the sphere
  | otherwise = Nothing
  where
    oc = o ^-^ c
    b = dot oc d
    disc = b * b - (normSq oc - r * r)
    tNear = -b - sqrt disc
    tFar = -b + sqrt disc
