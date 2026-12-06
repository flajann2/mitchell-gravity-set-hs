-- | Newtonian gravity and Eulerian integration for free point masses (FPMs).
--
-- Ported from @compute.h@: @compute_acceleration@,
-- @compute_center_of_star_mass@, @render_single_cell@ and the GUI's
-- @eularianFPMAdvance@.
module MGS.Physics
  ( Star (..)
  , PosVel (..)
  , FieldParms (..)
  , SimParms (..)
  , defaultSimParms
  , acceleration
  , totalAcceleration
  , centerOfMass
  , eulerStep
  , trajectory
  , escapeIterations
  , escapeTime
  , escapeAndClosest
  ) where

import Control.DeepSeq (NFData (..))
-- qualified: foldl' is in the Prelude from GHC 9.10, which makes an
-- unqualified import of it redundant there
import qualified Data.List as List

import MGS.Vec

data Star = Star
  { starMass :: {-# UNPACK #-} !Double
  , starPos :: {-# UNPACK #-} !V3
  }
  deriving (Eq, Show, Read)

-- | A free point mass: position and velocity together.
data PosVel = PosVel
  { pvPos :: {-# UNPACK #-} !V3
  , pvVel :: {-# UNPACK #-} !V3
  }
  deriving (Eq, Show)

instance NFData PosVel where
  rnf (PosVel _ _) = ()

-- | The parameters that determine the nature of the generated fractal.
data FieldParms = FieldParms
  { gravConst :: !Double
  , deltaT :: !Double
  , iterLimit :: !Int
  , escapeRadius :: !Double
  }
  deriving (Eq, Show, Read)

-- | 'FieldParms' plus the interactive simulation speed
-- (the C++ @FieldParmsSimulation@ / @Overall@).
data SimParms = SimParms
  { fieldParms :: !FieldParms
  , simSpeed :: !Double
  }
  deriving (Eq, Show)

-- | Defaults. Gravity and escape radius are from the C++
-- @FieldParmsSimulation@ constructor; the time step and iteration
-- limit are raised from its 0.1 and 100, at which almost nothing
-- released at rest ever escapes and the set is invisible. At 1.0 and
-- 300 about half the cube escapes, in large lobes with fine banding.
defaultSimParms :: SimParms
defaultSimParms =
  SimParms
    { fieldParms =
        FieldParms
          { gravConst = 0.01
          , deltaT = 1.0
          , iterLimit = 300
          , escapeRadius = 200
          }
    , simSpeed = 1.0
    }

-- | Acceleration of a free point mass at @p@ due to one star.
-- A point sitting exactly on a star gets zero rather than NaN.
acceleration :: Double -> V3 -> Star -> V3
acceleration g p (Star m sp)
  | r2 == 0 = zeroV
  | otherwise = ((-g) * m / (r2 * sqrt r2)) *^ rv
  where
    rv = p ^-^ sp
    r2 = normSq rv
{-# INLINE acceleration #-}

totalAcceleration :: Double -> [Star] -> V3 -> V3
totalAcceleration g stars p = List.foldl' (\a s -> a ^+^ acceleration g p s) zeroV stars
{-# INLINE totalAcceleration #-}

-- | Centre of the stars weighted by the size of each mass (origin if
-- there is no mass). Stars may have negative mass, which repels; with
-- signed weights the total could be zero or tiny and fling the centre
-- far outside the system, so we weight by @|m|@ instead. That keeps
-- the centre inside the stars, which is what the escape test needs.
centerOfMass :: [Star] -> V3
centerOfMass stars
  | total == 0 = zeroV
  | otherwise = List.foldl' (\acc (Star m p) -> acc ^+^ (abs m *^ p)) zeroV stars ^/ total
  where
    total = sum (map (abs . starMass) stars)

-- | One semi-implicit Euler step, exactly as the C++ did it:
-- update velocity first, then position with the new velocity.
eulerStep :: FieldParms -> [Star] -> PosVel -> PosVel
eulerStep fp stars (PosVel p v) = PosVel p' v'
  where
    dt = deltaT fp
    a = totalAcceleration (gravConst fp) stars p
    v' = v ^+^ (dt *^ a)
    p' = p ^+^ (dt *^ v')

-- | The lazy, infinite path of a free point mass. This replaces the
-- C++ per-step callback: take, zip or fold over it as needed.
trajectory :: FieldParms -> [Star] -> PosVel -> [PosVel]
trajectory fp stars = iterate (eulerStep fp stars)

-- | Iterate one free point mass until it escapes the escape radius
-- around the centre of mass, or hits the iteration limit. Returns the
-- number of iterations performed (the C++ @render_single_cell@).
escapeIterations :: FieldParms -> [Star] -> V3 -> PosVel -> Int
escapeIterations fp stars com = go 0
  where
    limit = iterLimit fp
    er = escapeRadius fp
    go !i pv
      | i >= limit || norm (pvPos pv ^-^ com) > er = i
      | otherwise = go (i + 1) (eulerStep fp stars pv)

-- | 'escapeIterations' made continuous: when the point crosses the
-- escape radius during step @i@, interpolate where in that step it
-- crossed, from its distance just before and just after. The result
-- lies in (i - 1, i], so whole-number levels mean the same as before,
-- but neighbouring starting points get neighbouring values instead of
-- jumping a whole step, and iso-surfaces come out smooth rather than
-- terraced. 0 if the point starts outside, the iteration limit if it
-- never escapes.
escapeTime :: FieldParms -> [Star] -> V3 -> PosVel -> Double
escapeTime fp stars com = fst . escapeAndClosest fp stars com

-- | 'escapeTime', together with which star (index into the list) the
-- point came closest to on its way, counting its start and every step
-- until it escaped or ran out of iterations. Colouring by that star,
-- one colour per star, splits space into one basin per star; that is
-- how Jason Rampe coloured the 3D set in Visions of Chaos. 0 when
-- there are no stars.
escapeAndClosest :: FieldParms -> [Star] -> V3 -> PosVel -> (Double, Int)
escapeAndClosest fp stars com pv0 = go 0 Nothing (closer (-1, 1 / 0) pv0) pv0
  where
    limit = iterLimit fp
    er = escapeRadius fp
    -- the nearest star so far, as (index, distance)
    closer :: (Int, Double) -> PosVel -> (Int, Double)
    closer best pv = List.foldl' pick best (zip [0 ..] stars)
      where
        pick b@(_, bd) (ix, Star _ sp) =
          let sd = norm (pvPos pv ^-^ sp) in if sd < bd then (ix, sd) else b
    go :: Int -> Maybe Double -> (Int, Double) -> PosVel -> (Double, Int)
    go !i prev !best pv
      | d > er = case prev of
          Nothing -> (0, star)
          Just dp -> (fromIntegral (i - 1) + (er - dp) / (d - dp), star)
      | i >= limit = (fromIntegral limit, star)
      | otherwise =
          let pv' = eulerStep fp stars pv
           in go (i + 1) (Just d) (closer best pv') pv'
      where
        d = norm (pvPos pv ^-^ com)
        star = max 0 (fst best)
