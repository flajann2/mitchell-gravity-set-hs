-- | World constants, from the C++ GUI's @mgs.h@.
module MGS.Config
  ( worldRange
  , gridDivision
  , defaultStarMass
  , defaultArrangementFactor
  , defaultFpmCube
  , minFpmCube
  , maxFpmCube
  , assetDir
  ) where

-- | Half-width of the visible cube; the world spans -range .. +range
-- on every axis (the C++ @xRange@, @yRange@, @zRange@).
worldRange :: Double
worldRange = 100

-- | Grid line spacing in the 3D view (C++ @xyzDivision@).
gridDivision :: Double
gridDivision = worldRange / 5

defaultStarMass :: Double
defaultStarMass = 10000

defaultArrangementFactor :: Double
defaultArrangementFactor = 0.25

-- | Free point masses per cube side, minus one; the FPM count is
-- (n + 1)^3, so keep it low. The Qt slider allowed 4 to 16.
defaultFpmCube, minFpmCube, maxFpmCube :: Int
defaultFpmCube = 10
minFpmCube = 4
maxFpmCube = 16

assetDir :: FilePath
assetDir = "assets/"
