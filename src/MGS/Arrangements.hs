-- | Star arrangements on the vertices of the five Platonic solids,
-- ported from the C++ GUI's @sl_make_*@ slots (same vertex order).
module MGS.Arrangements
  ( Arrangement (..)
  , arrangementName
  , arrangementIcon
  , arrangement
  , defaultArrangement
  ) where

import MGS.Config
import MGS.Physics (Star (..))
import MGS.Vec (V3 (..))

data Arrangement
  = Tetrahedron
  | Octahedron
  | Hexahedron
  | Dodecahedron
  | Icosahedron
  deriving (Eq, Show, Enum, Bounded)

arrangementName :: Arrangement -> String
arrangementName Hexahedron = "Cube"
arrangementName a = show a

-- | The SVG icon the Qt GUI used for the arrangement's button.
arrangementIcon :: Arrangement -> FilePath
arrangementIcon a = case a of
  Tetrahedron -> "tetrahedron.svg"
  Octahedron -> "octahedron.svg"
  Hexahedron -> "hexahedron.svg"
  Dodecahedron -> "dodecahedron.svg"
  Icosahedron -> "icosahedron.svg"

-- | Arrangement with the default world range and star mass.
defaultArrangement :: Arrangement -> [Star]
defaultArrangement = arrangement worldRange defaultStarMass

-- | Stars of the given mass on the vertices of a Platonic solid
-- scaled to the given world range.
arrangement :: Double -> Double -> Arrangement -> [Star]
arrangement range mass a = map (Star mass) (vertices a)
  where
    c = range * defaultArrangementFactor
    pn = [-1, 1]
    -- (sqrt 5 - 1) / 2, i.e. 1/φ, exactly as the C++ used it.
    phi = (sqrt 5 - 1) / 2

    vertices Tetrahedron =
      [V3 (-c) (-c) (-c), V3 c (-c) c, V3 (-c) c c, V3 c c (-c)]
    vertices Octahedron =
      [ V3 0 (-c) 0, V3 0 c 0
      , V3 (-c) 0 0, V3 c 0 0
      , V3 0 0 (-c), V3 0 0 c
      ]
    vertices Hexahedron =
      [ V3 (-c) (-c) (-c), V3 c c c
      , V3 c (-c) (-c), V3 (-c) c c
      , V3 (-c) c (-c), V3 c (-c) c
      , V3 (-c) (-c) c, V3 c c (-c)
      ]
    vertices Dodecahedron =
      let r = range * defaultArrangementFactor * 2
          aa = 1 / sqrt 3
          b = aa / phi
          cc = aa * phi
       in concat
            [ [ V3 0 (i * cc * r) (j * b * r)
              , V3 (i * cc * r) (j * b * r) 0
              , V3 (i * b * r) 0 (j * cc * r)
              ]
                ++ [V3 (i * aa * r) (j * aa * r) (k * aa * r) | k <- pn]
            | i <- pn
            , j <- pn
            ]
    vertices Icosahedron =
      let r = c
       in concat
            [ [V3 x y z, V3 y z x, V3 z x y]
            | i <- pn
            , j <- pn
            , let (x, y, z) = (0, i * r, phi * j * r)
            ]
