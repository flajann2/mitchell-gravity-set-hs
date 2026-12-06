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
  , massColour
  , basinColour
  , defaultEscapeRamp
  , showRamp
  , readRamp
  , maxRampStops
  , clamp01
  ) where

import Control.DeepSeq (NFData (..))
import Text.Read (readMaybe)

data RGB = RGB !Float !Float !Float
  deriving (Eq, Show)

instance NFData RGB where
  rnf (RGB {}) = ()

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

-- | A star's colour from its mass: warm to blue-white for positive
-- mass, lavender to magenta for negative (repelling), grey for none.
massColour :: Double -> RGB
massColour m
  | m > 0 = starTint t
  | m < 0 = negStarTint t
  | otherwise = RGB 0.5 0.5 0.55
  where
    t = realToFrac (logBase 500 (max 1 (abs m / 100)))

-- | A distinct colour for star number @i@ and its basin: hues a golden
-- ratio of a turn apart, so neighbouring indices never look alike.
basinColour :: Int -> RGB
basinColour i = hsv (snd (properFraction (fromIntegral i * 0.618034 :: Float) :: (Int, Float))) 0.75 1

-- | Hue, saturation and value, each 0..1, to RGB.
hsv :: Float -> Float -> Float -> RGB
hsv h s v = case sector `mod` 6 of
  0 -> RGB v t p
  1 -> RGB q v p
  2 -> RGB p v t
  3 -> RGB p q v
  4 -> RGB t p v
  _ -> RGB v p q
  where
    (sector, f) = properFraction (h * 6) :: (Int, Float)
    p = v * (1 - s)
    q = v * (1 - s * f)
    t = v * (1 - s * (1 - f))

-- | The escape-time ramp as it starts out: quick escapes (outermost) to
-- none (the set), deep blue, violet, teal, green, amber, gold-white.
-- Editable in the MGS window's colour dialogue.
defaultEscapeRamp :: [RGB]
defaultEscapeRamp =
  [ RGB 0.15 0.20 0.85
  , RGB 0.50 0.25 0.90
  , RGB 0.10 0.70 0.80
  , RGB 0.25 0.85 0.40
  , RGB 1.00 0.65 0.15
  , RGB 1.00 0.92 0.70
  ]

maxRampStops :: Int
maxRampStops = 10

-- | A ramp as one line of text, for the palette file.
showRamp :: [RGB] -> String
showRamp cs = show [(r, g, b) | RGB r g b <- cs]

-- | Read 'showRamp' output back; Nothing unless it is 2 to
-- 'maxRampStops' colours.
readRamp :: String -> Maybe [RGB]
readRamp s = do
  ts <- readMaybe s :: Maybe [(Float, Float, Float)]
  let cs = [RGB (clamp01 r) (clamp01 g) (clamp01 b) | (r, g, b) <- ts]
  if length cs >= 2 && length cs <= maxRampStops then Just cs else Nothing
