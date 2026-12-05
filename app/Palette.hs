-- | Pure colour arithmetic for the viewer: linear RGB in 0..1, mixing,
-- and the two ramps used to colour stars (by mass) and free point
-- masses (by speed). Kept free of h-raylib so it stays easy to test.
module Palette
  ( RGB (..)
  , white
  , black
  , mix
  , scale
  , ramp
  , heat
  , starTint
  , negStarTint
  , clamp01
  ) where

data RGB = RGB !Float !Float !Float
  deriving (Eq, Show)

white, black :: RGB
white = RGB 1 1 1
black = RGB 0 0 0

clamp01 :: Float -> Float
clamp01 = max 0 . min 1

-- | @mix t a b@ goes from @a@ (t = 0) to @b@ (t = 1).
mix :: Float -> RGB -> RGB -> RGB
mix t (RGB r g b) (RGB r' g' b') =
  RGB (r + u * (r' - r)) (g + u * (g' - g)) (b + u * (b' - b))
  where
    u = clamp01 t

scale :: Float -> RGB -> RGB
scale k (RGB r g b) = RGB (clamp01 (k * r)) (clamp01 (k * g)) (clamp01 (k * b))

-- | Piecewise-linear ramp through evenly spaced stops, t in 0..1.
ramp :: [RGB] -> Float -> RGB
ramp [] _ = black
ramp [c] _ = c
ramp cs t = mix f (cs !! i) (cs !! (i + 1))
  where
    n = length cs - 1
    x = clamp01 t * fromIntegral n
    i = min (n - 1) (floor x)
    f = x - fromIntegral i

-- | Slow to fast: deep blue, cyan, green, yellow, orange, red.
heat :: Float -> RGB
heat =
  ramp
    [ RGB 0.15 0.25 0.95
    , RGB 0.10 0.80 0.95
    , RGB 0.20 0.90 0.35
    , RGB 0.98 0.90 0.20
    , RGB 1.00 0.55 0.10
    , RGB 0.95 0.15 0.15
    ]

-- | Light to heavy, after stellar temperature: red dwarf, orange,
-- yellow-white, white, blue-white.
starTint :: Float -> RGB
starTint =
  ramp
    [ RGB 1.00 0.35 0.20
    , RGB 1.00 0.62 0.25
    , RGB 1.00 0.90 0.65
    , RGB 0.95 0.96 1.00
    , RGB 0.60 0.75 1.00
    ]

-- | Negative (repelling) mass, light to heavy: lavender, violet,
-- magenta. Clearly apart from the warm-to-blue ramp of real stars.
negStarTint :: Float -> RGB
negStarTint =
  ramp
    [ RGB 0.80 0.65 1.00
    , RGB 0.60 0.30 1.00
    , RGB 0.95 0.20 0.85
    ]
