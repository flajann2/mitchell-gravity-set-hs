{-# OPTIONS_GHC -Wno-orphans #-}
module Main (main) where

import Data.List (nub, sort)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Test.Hspec
import Test.QuickCheck

import MGS.Arrangements
import MGS.Config
import MGS.Field
import MGS.March
import MGS.Physics
import MGS.Simulation
import MGS.Vec

approx :: Double -> Double -> Bool
approx a b = abs (a - b) <= 1e-9 * max 1 (max (abs a) (abs b))

approxV :: V3 -> V3 -> Bool
approxV a b = norm (a ^-^ b) <= 1e-9 * max 1 (max (norm a) (norm b))

instance Arbitrary V3 where
  arbitrary = V3 <$> c <*> c <*> c
    where
      c = choose (-100, 100)

newtype Unit = Unit V3 deriving (Show)

instance Arbitrary Unit where
  arbitrary = Unit . normalize <$> (arbitrary `suchThat` ((> 1e-3) . norm))

fp0 :: FieldParms
fp0 = fieldParms defaultSimParms

main :: IO ()
main = hspec $ do
  describe "MGS.Vec" $ do
    it "cross product follows the right-hand rule" $
      cross (V3 1 0 0) (V3 0 1 0) `shouldBe` V3 0 0 1
    it "cross product is perpendicular to both inputs" $
      property $ \u v -> let w = cross u v in abs (dot w u) < 1e-6 && abs (dot w v) < 1e-6
    it "normalize gives unit length" $
      property $ \v -> norm v > 1e-6 ==> approx (norm (normalize v)) 1
    it "normalize leaves the zero vector alone" $
      normalize zeroV `shouldBe` zeroV
    it "axisAngleTo rotates `from` onto `to`" $
      property $ \(Unit a) (Unit b) ->
        let (k, th) = axisAngleTo a b in norm (rotateAxisAngle k th a ^-^ b) < 1e-6
    it "axisAngleTo copes with antiparallel vectors" $ do
      let a = V3 0 1 0
          (k, th) = axisAngleTo a (negateV a)
      th `shouldSatisfy` approx pi
      norm (rotateAxisAngle k th a ^-^ negateV a) `shouldSatisfy` (< 1e-9)

  describe "raySphere" $ do
    it "hits the near side of a sphere ahead" $
      raySphere zeroV (V3 1 0 0) (V3 10 0 0) 2 `shouldSatisfy` maybe False (approx 8)
    it "misses a sphere off to the side" $
      raySphere zeroV (V3 1 0 0) (V3 10 5 0) 2 `shouldBe` Nothing
    it "ignores a sphere behind the origin" $
      raySphere zeroV (V3 1 0 0) (V3 (-10) 0 0) 2 `shouldBe` Nothing
    it "hits the far side from inside the sphere" $
      raySphere zeroV (V3 1 0 0) zeroV 2 `shouldSatisfy` maybe False (approx 2)

  describe "MGS.Physics" $ do
    let star = Star 100 (V3 0 0 0)
    it "accelerates towards the star by G m / r^2" $
      acceleration 2 (V3 10 0 0) star `shouldSatisfy` approxV (V3 (-2) 0 0)
    it "gives zero (not NaN) on top of a star" $
      acceleration 1 zeroV star `shouldBe` zeroV
    it "finds the mass-weighted centre" $
      centerOfMass [Star 1 (V3 0 0 0), Star 3 (V3 4 0 0)] `shouldSatisfy` approxV (V3 3 0 0)
    it "puts the centre of an empty system at the origin" $
      centerOfMass [] `shouldBe` zeroV
    it "pushes away from a star of negative mass" $
      acceleration 2 (V3 10 0 0) (Star (-100) zeroV) `shouldSatisfy` approxV (V3 2 0 0)
    it "weights the centre by the size of each mass" $
      centerOfMass [Star (-1) (V3 0 0 0), Star 3 (V3 4 0 0)] `shouldSatisfy` approxV (V3 3 0 0)
    it "keeps the centre finite when signed masses cancel" $
      centerOfMass [Star (-2) (V3 (-5) 0 0), Star 2 (V3 5 0 0)] `shouldSatisfy` approxV zeroV
    it "keeps the centre inside the stars whatever the signs" $
      property $ \ms ->
        let stars = zipWith Star ms [V3 x 0 0 | x <- [0, 10 ..]]
            V3 cx _ _ = centerOfMass stars
            xMax = 10 * fromIntegral (length ms - 1)
         in any (/= 0) ms ==> cx >= -1e-9 && cx <= xMax + 1e-9
    it "eulerStep updates velocity, then position with the new velocity" $ do
      let fp = fp0 {gravConst = 1, deltaT = 0.5}
          PosVel p v = eulerStep fp [Star 100 zeroV] (PosVel (V3 10 0 0) zeroV)
      v `shouldSatisfy` approxV (V3 (-0.5) 0 0)
      p `shouldSatisfy` approxV (V3 9.75 0 0)
    it "runs to the iteration limit when nothing escapes" $
      escapeIterations fp0 [] zeroV (PosVel zeroV zeroV) `shouldBe` iterLimit fp0
    it "returns 0 when the point starts outside the escape radius" $
      escapeIterations fp0 [] zeroV (PosVel (V3 500 0 0) zeroV) `shouldBe` 0
    it "counts the steps taken before escaping" $ do
      let fp = fp0 {deltaT = 1, escapeRadius = 10}
      escapeIterations fp [] zeroV (PosVel zeroV (V3 3 0 0)) `shouldBe` 4
    it "trajectory starts at the initial state" $
      head (trajectory fp0 [star] (PosVel (V3 1 2 3) zeroV)) `shouldBe` PosVel (V3 1 2 3) zeroV

  describe "MGS.Arrangements" $ do
    it "has the right number of stars per solid" $
      map (length . defaultArrangement) [minBound .. maxBound] `shouldBe` [4, 6, 8, 20, 12]
    it "puts every star of a solid the same distance from the origin" $
      mapM_
        ( \a ->
            let rs = map (norm . starPos) (defaultArrangement a)
             in all (approx (head rs)) rs `shouldBe` True
        )
        [minBound .. maxBound :: Arrangement]
    it "has no duplicate vertices" $
      mapM_
        (\a -> let ps = map starPos (defaultArrangement a) in length (nub ps) `shouldBe` length ps)
        [minBound .. maxBound :: Arrangement]
    it "centres every solid on the origin" $
      mapM_
        (\a -> centerOfMass (defaultArrangement a) `shouldSatisfy` approxV zeroV)
        [minBound .. maxBound :: Arrangement]
    it "gives icosahedron vertices exactly five nearest neighbours" $ do
      let ps = map starPos (defaultArrangement Icosahedron)
          ds p = sort [norm (p ^-^ q) | q <- ps, q /= p]
          edge = head (ds (head ps))
      mapM_ (\p -> length (filter (approx edge) (ds p)) `shouldBe` 5) ps
    it "gives dodecahedron vertices exactly three nearest neighbours" $ do
      let ps = map starPos (defaultArrangement Dodecahedron)
          ds p = sort [norm (p ^-^ q) | q <- ps, q /= p]
          edge = head (ds (head ps))
      mapM_ (\p -> length (filter (approx edge) (ds p)) `shouldBe` 3) ps

  describe "MGS.Simulation" $ do
    it "builds an (n+1)^3 cube of resting FPMs spanning the world" $ do
      let fs = initialFpms worldRange 4
      V.length fs `shouldBe` 125
      pvPos (V.head fs) `shouldBe` V3 (-100) (-100) (-100)
      pvPos (V.last fs) `shouldBe` V3 100 100 100
      V.all ((== zeroV) . pvVel) fs `shouldBe` True
    it "stepSim matches stepping each FPM on its own" $ do
      let s = newSim
          s' = stepSim s
          fp = fieldParms (simParms s)
      simFpms s' `shouldBe` V.map (eulerStep fp (simStars s)) (simFpms s)
    it "clamps the FPM cube to the slider range" $ do
      simCube (setFpmCube 99 newSim) `shouldBe` maxFpmCube
      simCube (setFpmCube 0 newSim) `shouldBe` minFpmCube
    it "editing all stars changes only their masses" $ do
      let s = updateStar AllStars (Star 5 (V3 9 9 9)) newSim
      map starMass (simStars s) `shouldBe` replicate 4 5
      map starPos (simStars s) `shouldBe` map starPos (simStars newSim)
    it "picks the star under the ray" $
      pickStar (V3 0 0 (-100), V3 0 0 1) [Star 1 (V3 50 0 0), Star 1 (V3 1 1 0)]
        `shouldBe` Just 1
    it "picks the nearer of two stars in line" $
      pickStar (V3 0 0 (-100), V3 0 0 1) [Star 1 (V3 0 0 20), Star 1 (V3 0 0 (-20))]
        `shouldBe` Just 1
    it "picks nothing when the ray misses every star" $
      pickStar (V3 0 0 (-100), V3 0 0 1) [Star 1 (V3 50 0 0)] `shouldBe` Nothing
    it "lets all stars take a negative mass" $
      map starMass (simStars (updateStar AllStars (Star (-500) zeroV) newSim))
        `shouldBe` replicate 4 (-500)
    it "editing one star replaces just that star" $ do
      let st = Star 1 (V3 1 2 3)
          s = updateStar (OneStar 2) st newSim
      simStars s !! 2 `shouldBe` st
      length (filter (== st) (simStars s)) `shouldBe` 1

  describe "MGS.Field" $ do
    let box = cubeBounds 16
    it "lays memory out like the C++ (i fastest)" $ do
      linearIndex 3 (1, 0, 0) `shouldBe` 1
      linearIndex 3 (0, 1, 0) `shouldBe` 3
      linearIndex 3 (0, 0, 1) `shouldBe` 9
    it "maps the corner indices to the box corners" $ do
      index2coord box 3 (0, 0, 0) `shouldBe` V3 (-16) (-16) (-16)
      index2coord box 3 (2, 2, 2) `shouldBe` V3 16 16 16
      index2coord box 3 (1, 1, 1) `shouldBe` zeroV
    it "round-trips index -> coordinate -> index" $
      property $ forAll ((,,) <$> choose (0, 9) <*> choose (0, 9) <*> choose (0, 9)) $ \idx ->
        coord2index box 10 (index2coord box 10 idx) == Just idx
    it "rejects coordinates outside the box" $
      coord2index box 10 (V3 17 0 0) `shouldBe` Nothing
    it "renders a field consistent with escapeIterations" $ do
      let stars = defaultArrangement Tetrahedron
          b = cubeBounds 60
          f = renderField fp0 stars b 5
          com = centerOfMass stars
      VU.length (fieldIters f) `shouldBe` 125
      mapM_
        ( \idx ->
            fieldAt f idx
              `shouldBe` Just (escapeIterations fp0 stars com (PosVel (index2coord b 5 idx) zeroV))
        )
        [(0, 0, 0), (4, 1, 2), (2, 2, 2), (4, 4, 4)]
      fieldAt f (5, 0, 0) `shouldBe` Nothing

  describe "MGS.March" $ do
    let box = cubeBounds 16
    it "dices a cube into six tetrahedra of four corners" $
      map length (tessellateCube box 3 (0, 0, 0)) `shouldBe` replicate 6 4
    it "shares the 000-111 diagonal across all six" $
      mapM_
        ( \t -> do
            head t `shouldBe` V3 (-16) (-16) (-16)
            last t `shouldBe` V3 0 0 0
        )
        (tessellateCube box 3 (0, 0, 0))
    it "uses every corner of the cube" $
      length (nub (concat (tessellateCube box 3 (0, 0, 0)))) `shouldBe` 8
    it "decodes corner bits i, j, k from bits 0, 1, 2" $
      map (`cornerOffset` (0, 0, 0)) [0b001, 0b010, 0b100] `shouldBe` [(1, 0, 0), (0, 1, 0), (0, 0, 1)]
