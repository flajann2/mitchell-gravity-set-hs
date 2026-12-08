-- | Flat cuts through the Mitchell Gravity Set: the escape time of every
-- point on a plane at any angle, computed straight from the gravity at
-- the resolution asked for (not sampled from a 3D grid), so a slice can
-- be as sharp as the window showing it and can be zoomed into on its own.
--
-- The surface window sends a 'SliceJob' (one 'show'n line) to the slice
-- window whenever a slice is taken, or the stars or field change while
-- one is open.
module MGS.Slice
  ( SlicePlane (..)
  , SliceJob (..)
  , SliceWindowState (..)
  , planeFacing
  , planePoint
  , planeCorners
  , zoomPlaneAt
  , panPlane
  , sliceField
  , encodeSliceJob
  , decodeSliceJob
  ) where

import Control.Parallel.Strategies (parList, rdeepseq, withStrategy)
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word8)
import Text.Read (readMaybe)

import MGS.Physics
import MGS.Surface (Colouring (..))
import MGS.Vec

-- | A square patch of a plane: its centre, two unit vectors along it
-- (u to the right, v up, at right angles), and half the side.
data SlicePlane = SlicePlane
  { spCentre :: !V3
  , spU :: !V3
  , spV :: !V3
  , spHalf :: !Double
  }
  deriving (Eq, Show, Read)

data SliceJob = SliceJob
  { sjStars :: [Star]
  , sjParms :: FieldParms
  , sjPlane :: SlicePlane
  , sjColouring :: Colouring
  , sjRamp :: String
  -- ^ the escape-time colour ramp, as 'Palette.showRamp' writes it
  , sjStartAt :: Maybe SliceWindowState
  -- ^ where the slice window should be (its own zoom and pan within the
  -- slice, and colouring), when loading a saved state; normally Nothing
  }
  deriving (Eq, Show, Read)

-- | What the slice window shows beyond the slice it was sent: the part
-- of the plane after its own zooming and panning, and its colouring if
-- switched with M. It writes this to a file for the MGS window to save.
data SliceWindowState = SliceWindowState
  { swPlane :: SlicePlane
  , swColouring :: Maybe Colouring
  }
  deriving (Eq, Show, Read)

-- | The plane through @centre@ facing a viewer at @eye@: u and v are the
-- viewer's right and up (world y up), so the slice comes out the way the
-- set looks from there. Looking straight up or down, u falls back to x.
planeFacing :: V3 -> V3 -> Double -> SlicePlane
planeFacing eye centre half = SlicePlane centre u v half
  where
    fwd = normalize (centre ^-^ eye)
    r = cross fwd (V3 0 1 0)
    u = if norm r < 1e-9 then V3 1 0 0 else normalize r
    v = normalize (cross u fwd)

-- | The world point at plane coordinates (a, b), each -1 .. 1 across the
-- square (a along u, b along v).
planePoint :: SlicePlane -> Double -> Double -> V3
planePoint (SlicePlane c u v h) a b = c ^+^ (a * h) *^ u ^+^ (b * h) *^ v

-- | The four corners, anticlockwise from bottom left.
planeCorners :: SlicePlane -> [V3]
planeCorners p = [planePoint p a b | (a, b) <- [(-1, -1), (1, -1), (1, 1), (-1, 1)]]

-- | Zoom by @factor@ (above 1 is in) keeping the point at plane
-- coordinates (a, b) where it is on screen, as map viewers do.
zoomPlaneAt :: Double -> Double -> Double -> SlicePlane -> SlicePlane
zoomPlaneAt factor a b p =
  p {spCentre = anchor ^-^ (1 / factor) *^ (anchor ^-^ spCentre p), spHalf = spHalf p / factor}
  where
    anchor = planePoint p a b

-- | Move the patch by (da, db) in plane coordinates.
panPlane :: Double -> Double -> SlicePlane -> SlicePlane
panPlane da db p = p {spCentre = planePoint p da db}

-- | Escape times and closest stars for a w x h grid of points across the
-- plane, row 0 at the top (+v), column 0 at the left (-u). The shorter
-- side spans the square; the longer one runs past it, so pixels stay
-- square whatever the window's shape. Rows are computed in parallel.
sliceField :: FieldParms -> [Star] -> SlicePlane -> Int -> Int -> (VU.Vector Float, VU.Vector Word8)
sliceField fp stars plane w h =
  (VU.concat (map fst rows), VU.concat (map snd rows))
  where
    com = centerOfMass stars
    s = fromIntegral (max 1 (min w h)) :: Double
    -- plane coordinate of a pixel centre
    coord m len = (2 * (fromIntegral m + 0.5) - fromIntegral len) / s
    row j =
      VU.unzip . VU.generate w $ \i ->
        let p = planePoint plane (coord i w) (negate (coord j h))
            (t, b) = escapeAndClosest fp stars com (PosVel p zeroV)
         in (realToFrac t, fromIntegral (min 255 b))
    rows = withStrategy (parList rdeepseq) (map row [0 .. h - 1])

encodeSliceJob :: SliceJob -> String
encodeSliceJob = show

decodeSliceJob :: String -> Maybe SliceJob
decodeSliceJob = readMaybe
