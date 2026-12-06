-- | What the surface window should draw, and the pure half of drawing
-- it: which escape-iteration levels to wrap in surfaces, and at which
-- grid resolutions to refine.
--
-- The config window sends a 'RenderJob' (as one 'show'n line) every
-- time the stars or field parameters change; the surface window
-- recomputes, coarse first, and throws away work for stale jobs.
module MGS.Surface
  ( RenderJob (..)
  , RenderMode (..)
  , Colouring (..)
  , maxSmoothing
  , minDetail
  , maxDetail
  , maxSurfaces
  , isoLevels
  , refinements
  , encodeJob
  , decodeJob
  ) where

import Text.Read (readMaybe)

import MGS.Physics

data RenderJob = RenderJob
  { jobStars :: [Star]
  , jobParms :: FieldParms
  , jobSurfaces :: Int
  -- ^ how many nested surfaces to draw
  , jobDetail :: Int
  -- ^ final grid resolution, cells per side
  , jobSmoothing :: Double
  -- ^ Gaussian blur of the field, in cells of the final grid
  , jobMode :: RenderMode
  , jobColouring :: Colouring
  , jobGpu :: Bool
  -- ^ compute the field on the graphics card (when it can)
  }
  deriving (Eq, Show, Read)

-- | What colours the volume: which star each point came closest to
-- (one colour per star, glowing where basins meet, as Jason Rampe did
-- it), or how long each point took to escape.
data Colouring = ByStar | ByEscape
  deriving (Eq, Show, Read, Enum, Bounded)

-- | How the set is drawn: nested iso-surfaces, or a glowing see-through
-- cloud built up from slices of the field (volume rendering).
data RenderMode = Surfaces | Volume
  deriving (Eq, Show, Read, Enum, Bounded)

maxSmoothing :: Double
maxSmoothing = 3

minDetail, maxDetail, maxSurfaces :: Int
minDetail = 16
-- 512 per side is 134 million cells: the GPU makes that a matter of
-- seconds, but memory runs to gigabytes (see the README)
maxDetail = 512
maxSurfaces = 8

-- | Escape-iteration levels for @k@ nested surfaces, outermost first.
-- The innermost sits just under the iteration limit, so it wraps the
-- points that never escape: the set itself. The others are spaced
-- geometrically down towards a couple of iterations, because escape
-- counts change fastest near the stars.
isoLevels :: FieldParms -> Int -> [Double]
isoLevels fp k
  | k <= 0 = []
  | k == 1 = [hi]
  | otherwise = [lo * (hi / lo) ** (fromIntegral i / fromIntegral (k - 1)) | i <- [0 .. k - 1]]
  where
    hi = max 1.5 (fromIntegral (iterLimit fp) - 0.5)
    lo = min hi 2

-- | The grid resolutions to compute in turn: quick coarse passes so the
-- window answers at once, then sharper ones up to the requested detail.
refinements :: Int -> [Int]
refinements detail = takeWhile (< d) [16, 24, 32, 48, 64, 96, 128, 192, 256, 384] ++ [d]
  where
    d = max minDetail (min maxDetail detail)

encodeJob :: RenderJob -> String
encodeJob = show

decodeJob :: String -> Maybe RenderJob
decodeJob = readMaybe
