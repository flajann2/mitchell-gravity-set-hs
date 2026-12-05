-- | The interactive simulation state behind the 3D view: a set of stars
-- and a cube of free point masses moving under their gravity.
--
-- This is the pure half of the C++ @StarFieldGUI@; the h-raylib app
-- only draws it and feeds it user input.
module MGS.Simulation
  ( Sim (..)
  , StarSel (..)
  , newSim
  , initialFpms
  , stepSim
  , stepsPerFrame
  , setArrangement
  , setFpmCube
  , resetFpms
  , updateStar
  , setSimParms
  , pickStar
  , pickRadius
  ) where

import Control.DeepSeq (deepseq)
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Control.Parallel.Strategies (parListChunk, rdeepseq, withStrategy)
import qualified Data.Vector as V

import MGS.Arrangements
import MGS.Config
import MGS.Physics
import MGS.Vec

data Sim = Sim
  { simStars :: ![Star]
  , simFpms :: !(V.Vector PosVel)
  -- ^ kept fully evaluated (see 'stepSim'): lazy, it piled up a chain
  -- of unevaluated steps whenever nothing drew the arrows
  , simCube :: !Int
  , simParms :: !SimParms
  , simRunning :: !Bool
  }
  deriving (Show)

-- | Which star a config edit applies to. Editing 'AllStars' changes
-- only the mass of every star, never positions (as in the C++).
data StarSel = AllStars | OneStar !Int
  deriving (Eq, Show)

newSim :: Sim
newSim =
  Sim
    { simStars = defaultArrangement Tetrahedron
    , simFpms = initialFpms worldRange defaultFpmCube
    , simCube = defaultFpmCube
    , simParms = defaultSimParms
    , simRunning = True
    }

-- | An evenly spaced (n + 1)^3 cube of FPMs at rest spanning
-- -range .. +range, x outermost and z innermost as in the C++.
initialFpms :: Double -> Int -> V.Vector PosVel
initialFpms range n =
  V.fromList
    [ PosVel (V3 (coord i) (coord j) (coord k)) zeroV
    | i <- [0 .. n]
    , j <- [0 .. n]
    , k <- [0 .. n]
    ]
  where
    coord m = -range + fromIntegral m * 2 * range / fromIntegral n

-- | Advance every FPM by one Euler step, in parallel.
stepSim :: Sim -> Sim
stepSim s = v `deepseq` s {simFpms = v}
  where
    -- a boxed vector's elements stay thunks unless forced, and each
    -- would hold on to the previous frame's vector
    v = V.fromList stepped
    fp = fieldParms (simParms s)
    stars = simStars s
    stepped =
      withStrategy (parListChunk 256 rdeepseq) $
        map (eulerStep fp stars) (V.toList (simFpms s))

-- | How many Euler steps to take per rendered frame. The C++ stored a
-- simulation speed but never used it (it stepped on a fixed 15 ms
-- timer); here it sets steps per frame, at least one.
stepsPerFrame :: Sim -> Int
stepsPerFrame = max 1 . round . simSpeed . simParms

setArrangement :: Arrangement -> Sim -> Sim
setArrangement a s = s {simStars = defaultArrangement a}

setFpmCube :: Int -> Sim -> Sim
setFpmCube n s
  | n' == simCube s = s
  | otherwise = s {simCube = n', simFpms = initialFpms worldRange n'}
  where
    n' = max minFpmCube (min maxFpmCube n)

resetFpms :: Sim -> Sim
resetFpms s = s {simFpms = initialFpms worldRange (simCube s)}

updateStar :: StarSel -> Star -> Sim -> Sim
updateStar AllStars (Star m _) s =
  s {simStars = [st {starMass = m} | st <- simStars s]}
updateStar (OneStar i) st s =
  s {simStars = [if j == i then st else old | (j, old) <- zip [0 ..] (simStars s)]}

setSimParms :: SimParms -> Sim -> Sim
setSimParms p s = s {simParms = p}

-- | How close a click ray must pass to a star's centre to pick it.
-- A bit larger than the drawn star (radius 4) to allow for its glow.
pickRadius :: Double
pickRadius = 6

-- | The star nearest the eye along a ray (origin, unit direction),
-- if the ray passes within 'pickRadius' of any star.
pickStar :: (V3, V3) -> [Star] -> Maybe Int
pickStar (o, d) stars =
  fmap snd . listToMaybe . sortOn fst $
    [ (t, i)
    | (i, Star _ c) <- zip [0 ..] stars
    , Just t <- [raySphere o d c pickRadius]
    ]
