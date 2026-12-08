{-# OPTIONS_GHC -Wno-orphans #-}
module Main (main) where

import qualified Data.ByteString.Char8 as BC
import Data.List (nub, sort)
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Test.Hspec
import Test.QuickCheck

import MGS.Arrangements
import MGS.Config
import MGS.Field
import MGS.March
import MGS.Physics
import MGS.Simulation
import MGS.Rotation
import MGS.Slice
import MGS.State
import MGS.Surface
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

-- | Round to single precision, as the field stores its values.
single :: Double -> Double
single x = realToFrac (realToFrac x :: Float)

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

  describe "smoothField" $ do
    let n = 9
        box = cubeBounds 10
        mk g = Field box n (VU.fromList [g i j k | k <- [0 .. n - 1], j <- [0 .. n - 1], i <- [0 .. n - 1]]) (VU.replicate (n * n * n) 0)
    it "leaves a constant field constant" $ do
      let f = smoothField 1.5 (mk (\_ _ _ -> 42))
      VU.all (\x -> abs (x - 42) < 1e-3) (fieldIters f) `shouldBe` True
    it "is the identity for a tiny sigma" $
      fieldIters (smoothField 0 (mk (\i j k -> fromIntegral (i + 2 * j + 3 * k))))
        `shouldBe` fieldIters (mk (\i j k -> fromIntegral (i + 2 * j + 3 * k)))
    it "spreads a spike symmetrically and keeps its total away from the edges" $ do
      let spike = mk (\i j k -> if (i, j, k) == (4, 4, 4) then 1000 else 0)
          s = smoothField 1 spike
          at = fieldAt s
      VU.sum (fieldIters s) `shouldSatisfy` (\t -> abs (t - 1000) < 1)
      at (3, 4, 4) `shouldBe` at (5, 4, 4)
      at (4, 3, 4) `shouldBe` at (4, 5, 4)
      at (4, 4, 3) `shouldBe` at (4, 4, 5)
      fmap (< 1000) (at (4, 4, 4)) `shouldBe` Just True

  describe "isoSurface" $ do
    -- a test field: 1000 at the centre, falling by 100 per unit distance,
    -- so the level 500 is a sphere of radius 5
    let n = 21
        box = cubeBounds 10
        ball =
          flip (Field box n) (VU.replicate (n * n * n) 0) . VU.fromList $
            [ realToFrac (1000 - 100 * norm (index2coord box n (i, j, k)))
            | k <- [0 .. n - 1], j <- [0 .. n - 1], i <- [0 .. n - 1]
            ]
        corners (Tri a na b nb c nc) = [(a, na), (b, nb), (c, nc)]
        surf = concatMap corners (isoSurface ball 500)
    it "puts every vertex on the sphere" $ do
      surf `shouldSatisfy` (not . null)
      all (\(p, _) -> abs (norm p - 5) < 0.15) surf `shouldBe` True
    it "points every normal outwards, away from higher values" $
      all (\(p, nv) -> dot nv (normalize p) > 0.9) surf `shouldBe` True
    it "gives unit normals" $
      all (\(_, nv) -> approx (norm nv) 1) surf `shouldBe` True
    it "is empty when the level is above every value" $
      isoSurface ball 5000 `shouldBe` []
    it "packs the same triangles, in the same order, with isoSurfaceWith" $ do
      let enc (Tri a na b _ c _) = [x | V3 px py pz <- [a, na, b, c], x <- [px, py, pz]]
      VS.toList (isoSurfaceWith enc ball 500) `shouldBe` concatMap enc (isoSurface ball 500)

  describe "MGS.Surface" $ do
    let fp = fieldParms defaultSimParms
    it "puts the innermost level just under the iteration limit" $
      last (isoLevels fp 4) `shouldSatisfy` approx (fromIntegral (iterLimit fp) - 0.5)
    it "gives as many levels as surfaces, rising inwards" $ do
      let ls = isoLevels fp 5
      length ls `shouldBe` 5
      and (zipWith (<) ls (drop 1 ls)) `shouldBe` True
    it "refines coarse to fine, ending at the requested detail" $ do
      refinements 64 `shouldBe` [16, 24, 32, 48, 64]
      refinements 20 `shouldBe` [16, 20]
      refinements 1000 `shouldBe` [16, 24, 32, 48, 64, 96, 128, 192, 256, 384, maxDetail]
    it "round-trips a job through its wire format" $ do
      let job = RenderJob [Star (-300) (V3 1 2 3), Star 5000 zeroV] fp 3 48 1.25 Volume ByStar True
      decodeJob (encodeJob job) `shouldBe` Just job
    it "rejects garbage on the wire" $
      decodeJob "not a job" `shouldBe` Nothing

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
    it "interpolates where in the last step the point escaped" $ do
      -- at 9 after step 3, at 12 after step 4: radius 10 is a third of the way
      let fp = fp0 {deltaT = 1, escapeRadius = 10}
      escapeTime fp [] zeroV (PosVel zeroV (V3 3 0 0)) `shouldSatisfy` approx (3 + 1 / 3)
    it "finds the star the trajectory comes closest to" $
      withMaxSuccess 40 $ \(p :: V3) ->
        let stars = defaultArrangement Tetrahedron
            com = centerOfMass stars
            pv = PosVel p zeroV
            -- every state up to and including the escaping one (or the
            -- last, at the limit), each checked against every star
            states = take (escapeIterations fp0 stars com pv + 1) (trajectory fp0 stars pv)
            dists = [(norm (pvPos s ^-^ sp), ix) | s <- states, (ix, Star _ sp) <- zip [0 ..] stars]
            nearest = snd (foldl1 (\a b -> if fst b < fst a then b else a) dists)
         in snd (escapeAndClosest fp0 stars com pv) == nearest
    it "counts the starting point as the closest when it escapes at once" $
      escapeAndClosest fp0 [Star 1 (V3 300 0 0), Star 1 (V3 (-300) 0 0)] zeroV (PosVel (V3 500 0 0) zeroV)
        `shouldBe` (0, 0)
    it "gives the limit or 0 at the extremes, like escapeIterations" $ do
      escapeTime fp0 [] zeroV (PosVel zeroV zeroV) `shouldBe` fromIntegral (iterLimit fp0)
      escapeTime fp0 [] zeroV (PosVel (V3 500 0 0) zeroV) `shouldBe` 0
    it "lies within the last whole step counted" $
      property $ \(p :: V3) ->
        let stars = defaultArrangement Tetrahedron
            com = centerOfMass stars
            n = escapeIterations fp0 stars com (PosVel p zeroV)
            t = escapeTime fp0 stars com (PosVel p zeroV)
         in if n == 0 then t == 0 else t > fromIntegral n - 1 && t <= fromIntegral n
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
    it "renders a field consistent with escapeTime" $ do
      let stars = defaultArrangement Tetrahedron
          b = cubeBounds 60
          f = renderField fp0 stars b 5
          com = centerOfMass stars
      VU.length (fieldIters f) `shouldBe` 125
      VU.length (fieldBasins f) `shouldBe` 125
      fieldBasins f VU.! linearIndex 5 (4, 1, 2)
        `shouldBe` fromIntegral (snd (escapeAndClosest fp0 stars com (PosVel (index2coord b 5 (4, 1, 2)) zeroV)))
      mapM_
        ( \idx ->
            fieldAt f idx
              `shouldBe` Just (single (escapeTime fp0 stars com (PosVel (index2coord b 5 idx) zeroV)))
        )
        [(0, 0, 0), (4, 1, 2), (2, 2, 2), (4, 4, 4)]
      fieldAt f (5, 0, 0) `shouldBe` Nothing

  describe "MGS.Rotation" $ do
    let r = orthonormalize (compose (axisRot (normalize (V3 1 2 3)) 0.7) (axisRot (V3 0 1 0) (-1.3)))
    it "undoes itself" $
      property $ \(x, y, z) ->
        let p = V3 x y z in approxV (unrotate r (rotate r p)) p && approxV (rotate r (unrotate r p)) p
    it "keeps lengths and handedness" $ do
      let Rot a b c = r
      norm a `shouldSatisfy` approx 1
      dot a b `shouldSatisfy` approx 0
      approxV (cross a b) c `shouldBe` True
    it "turns a quarter about z as expected" $
      approxV (rotate (axisRot (V3 0 0 1) (pi / 2)) (V3 1 0 0)) (V3 0 1 0) `shouldBe` True
    it "gives the same escape when the stars are turned instead of the region" $ do
      -- a quarter turn about z, written exactly: only swaps and sign
      -- changes, so the trajectories match to rounding (the sums come in
      -- a different order)
      let q = Rot (V3 0 1 0) (V3 (-1) 0 0) (V3 0 0 1)
          c = V3 3 (-2) 5
          toLoc p = c ^+^ unrotate q (p ^-^ c)
          stars = defaultArrangement Tetrahedron
          turned = [Star m (toLoc p) | Star m p <- stars]
          escape ss p = escapeAndClosest fp0 ss (centerOfMass ss) (PosVel p zeroV)
      mapM_
        ( \p -> do
            let (t1, b1) = escape turned (toLoc p)
                (t0, b0) = escape stars p
            b1 `shouldBe` b0
            abs (t1 - t0) `shouldSatisfy` (< 1e-9 * max 1 t0)
        )
        [V3 10 20 30, V3 (-40) 5 12, V3 0 0 0, V3 55 (-60) 1]

  describe "MGS.State" $ do
    let st =
          MgsState
            { msStars = defaultArrangement Tetrahedron
            , msField = fp0
            , msSimSpeed = 1.5
            , msRunning = False
            , msFpmCube = 8
            , msRender = RenderSettings Surfaces ByStar 5 128 0.5 False
            , msConfigView = ConfigView (CamState 0.7 0.4 380) True False (Just 2)
            , msWindow =
                Just
                  WindowView
                    { wvCamera = CamState 0.1 (-0.2) 42.5
                    , wvCentre = V3 1 2 3
                    , wvZoom =
                        [ RegionState (V3 0 0 0) 52.5 identityRot
                        , RegionState (V3 10 (-5) 3) 13 (Rot (V3 0 1 0) (V3 (-1) 0 0) (V3 0 0 1))
                        ]
                    , wvZoomBox = Just (V3 11 (-4) 2)
                    , wvZoomBoxAxes = identityRot
                    , wvZoomFactor = 4
                    , wvBrightness = 1.25
                    , wvShowBox = False
                    , wvShowStars = True
                    , wvRamp = [(0, 0, 0.2), (1, 0.5, 0.25), (1, 1, 1)]
                    , wvSlice = Just (SlicePlane (V3 1 1 1) (V3 1 0 0) (V3 0 1 0) 7)
                    , wvSliceWindow = Just (SliceWindowState (SlicePlane (V3 2 1 1) (V3 1 0 0) (V3 0 1 0) 0.5) (Just ByStar))
                    }
            }
    it "comes back the same through YAML" $
      decodeState (encodeState st) `shouldBe` Right st
    it "comes back the same without the MGS window" $
      decodeState (encodeState st {msWindow = Nothing}) `shouldBe` Right st {msWindow = Nothing}
    it "refuses a file from a newer version" $
      decodeState (BC.pack "mgs-state: 99\nstars: []\n") `shouldSatisfy` either (const True) (const False)
    it "passes messages to the MGS window intact" $
      fmap (decodeToRenderer . encodeToRenderer) [RSaveView "/tmp/x.view", RLoadView (maybe undefined id (msWindow st))]
        `shouldBe` map Just [RSaveView "/tmp/x.view", RLoadView (maybe undefined id (msWindow st))]

  describe "MGS.Slice" $ do
    let stars = defaultArrangement Tetrahedron
        com = centerOfMass stars
        plane = planeFacing (V3 300 200 100) (V3 5 (-3) 2) 40
        escapeAt p = escapeAndClosest fp0 stars com (PosVel p zeroV)
    it "faces the viewer with right-angled unit axes" $ do
      norm (spU plane) `shouldSatisfy` approx 1
      norm (spV plane) `shouldSatisfy` approx 1
      dot (spU plane) (spV plane) `shouldSatisfy` approx 0
      -- both axes lie across the line of sight
      let look = normalize (V3 5 (-3) 2 ^-^ V3 300 200 100)
      dot look (spU plane) `shouldSatisfy` approx 0
      dot look (spV plane) `shouldSatisfy` approx 0
      -- v points up, u to the viewer's right
      let V3 _ vy _ = spV plane in vy `shouldSatisfy` (> 0)
    it "computes each pixel at its point on the plane" $ do
      let (its, bs) = sliceField fp0 stars plane 4 2
          -- 4 x 2 pixels: the shorter side (2) spans the square, so pixel
          -- (i, j) sits at plane coordinates ((2i + 1 - 4) / 2, (2 - 2j - 1) / 2)
          at i j = planePoint plane ((2 * fromIntegral i + 1 - 4) / 2) ((2 - 2 * fromIntegral j - 1) / 2)
      VU.length its `shouldBe` 8
      mapM_
        ( \(i, j) -> do
            let (t, s) = escapeAt (at (i :: Int) (j :: Int))
            realToFrac (its VU.! (j * 4 + i)) `shouldBe` single t
            bs VU.! (j * 4 + i) `shouldBe` fromIntegral s
        )
        [(0, 0), (3, 0), (1, 1), (2, 1)]
    it "zooms about a point that stays put" $
      property $ \(a0, b0) ->
        let a = max (-1) (min 1 a0)
            b = max (-1) (min 1 b0)
            z = zoomPlaneAt 8 a b plane
         in approxV (planePoint z a b) (planePoint plane a b) && approx (spHalf z) 5
    it "round-trips through its text form" $ do
      let job = SliceJob stars fp0 plane ByStar "x" (Just (SliceWindowState plane Nothing))
      decodeSliceJob (encodeSliceJob job) `shouldBe` Just job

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
