{-# LANGUAGE OverloadedStrings #-}

-- | The whole state of a Mitchell Gravity Set session, saved to and
-- loaded from a YAML file: the stars and field, the render settings,
-- the config window's view, and (when it is open) the MGS window's view
-- with its zoom regions, zoom box, colours and 2D slice.
--
-- The config window owns the file. It asks the MGS window for its part
-- ('WindowView', over the same pipe as the render jobs: 'ToRenderer'),
-- and on loading sends that part back to it.
module MGS.State
  ( MgsState (..)
  , RenderSettings (..)
  , CamState (..)
  , ConfigView (..)
  , RegionState (..)
  , WindowView (..)
  , ToRenderer (..)
  , stateVersion
  , fromFloat
  , saveState
  , loadState
  , encodeState
  , decodeState
  , encodeToRenderer
  , decodeToRenderer
  ) where

import Data.Aeson
import Data.Aeson.Types (Parser)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.List (elemIndex, intercalate)
import qualified Data.Text as T
import qualified Data.Yaml as Y
import qualified Data.Yaml.Pretty as YP
import Text.Read (readMaybe)

import MGS.Physics
import MGS.Rotation
import MGS.Slice
import MGS.Surface
import MGS.Vec

-- | A single-precision value as the double it reads as (0.6, not
-- 0.6000000238418579), for the camera angles and colours, so the file
-- shows what was set.
fromFloat :: Float -> Double
fromFloat f = maybe (realToFrac f) id (readMaybe (show f))

-- | The file format's version, written as @mgs-state@.
stateVersion :: Int
stateVersion = 1

data MgsState = MgsState
  { msStars :: [Star]
  , msField :: FieldParms
  , msSimSpeed :: Double
  , msRunning :: Bool
  , msFpmCube :: Int
  , msRender :: RenderSettings
  , msConfigView :: ConfigView
  , msWindow :: Maybe WindowView
  -- ^ absent when the MGS window wasn't open
  }
  deriving (Eq, Show)

data RenderSettings = RenderSettings
  { rsMode :: RenderMode
  , rsColouring :: Colouring
  , rsSurfaces :: Int
  , rsDetail :: Int
  , rsSmoothing :: Double
  , rsGpu :: Bool
  }
  deriving (Eq, Show)

-- | An orbit camera: angles in radians, distance in world units.
data CamState = CamState
  { csYaw :: Double
  , csPitch :: Double
  , csDistance :: Double
  }
  deriving (Eq, Show, Read)

data ConfigView = ConfigView
  { cvCamera :: CamState
  , cvShowCentre :: Bool
  , cvShowArrows :: Bool
  , cvSelected :: Maybe Int
  -- ^ the selected star, or all of them
  }
  deriving (Eq, Show)

-- | A zoom region: centre, half its side, and its axes.
data RegionState = RegionState
  { rgsCentre :: V3
  , rgsHalf :: Double
  , rgsAxes :: Rot
  }
  deriving (Eq, Show, Read)

-- | The MGS window's own state.
data WindowView = WindowView
  { wvCamera :: CamState
  , wvCentre :: V3
  -- ^ the world point the camera orbits
  , wvZoom :: [RegionState]
  -- ^ the zoom regions entered, outermost first
  , wvZoomBox :: Maybe V3
  -- ^ where the zoom box is placed, if it is
  , wvZoomBoxAxes :: Rot
  , wvZoomFactor :: Double
  , wvBrightness :: Double
  , wvShowBox :: Bool
  , wvShowStars :: Bool
  , wvRamp :: [(Double, Double, Double)]
  -- ^ the escape-time colour ramp, red green blue 0 .. 1
  , wvSlice :: Maybe SlicePlane
  , wvSliceWindow :: Maybe SliceWindowState
  -- ^ the slice window's own zoom, pan and colouring, if it was open
  }
  deriving (Eq, Show, Read)

-- | Messages from the config window to the MGS window, one per line.
data ToRenderer
  = RJob RenderJob
  | RSaveView FilePath
  -- ^ write your 'WindowView' to this file
  | RLoadView WindowView
  -- ^ take on this view
  deriving (Eq, Show, Read)

encodeToRenderer :: ToRenderer -> String
encodeToRenderer = show

decodeToRenderer :: String -> Maybe ToRenderer
decodeToRenderer = readMaybe

-- * YAML ---------------------------------------------------------------

saveState :: FilePath -> MgsState -> IO ()
saveState path = BS.writeFile path . encodeState

loadState :: FilePath -> IO (Either String MgsState)
loadState path = decodeState <$> BS.readFile path

encodeState :: MgsState -> BS.ByteString
encodeState st =
  BC.pack "# Mitchell Gravity Set state (mgs). Load it with Load state, or: mgs FILE\n"
    <> BC.unlines (map BC.pack (flowVectors (lines (BC.unpack (YP.encodePretty conf st)))))
  where
    conf = YP.setConfCompare order YP.defConfig
    -- keys in a sensible reading order; anything unlisted goes last,
    -- alphabetically
    order a b = compare (rank a, a) (rank b, b)
    rank k = maybe (length keyOrder) id (elemIndex k keyOrder)

keyOrder :: [T.Text]
keyOrder =
  [ "mgs-state"
  , "stars"
  , "mass"
  , "position"
  , "field"
  , "gravity"
  , "time-step"
  , "iteration-limit"
  , "escape-radius"
  , "simulation"
  , "running"
  , "speed"
  , "free-point-masses"
  , "render"
  , "mode"
  , "colouring"
  , "surfaces"
  , "detail"
  , "smoothing"
  , "gpu"
  , "config-window"
  , "mgs-window"
  , "camera"
  , "yaw"
  , "pitch"
  , "distance"
  , "centre"
  , "half-side"
  , "axes"
  , "show-centre"
  , "show-arrows"
  , "selected-star"
  , "zoom"
  , "zoom-box"
  , "zoom-box-axes"
  , "zoom-factor"
  , "brightness"
  , "show-box"
  , "show-stars"
  , "colour-ramp"
  , "slice"
  , "slice-window"
  , "view"
  , "u"
  , "v"
  ]

-- | Write three-number lists (vectors, colours, axes) on one line,
-- @[x, y, z]@, instead of one number per line: same YAML, easier to
-- read and edit.
flowVectors :: [String] -> [String]
flowVectors ls = case ls of
  -- key:
  --   - a
  --   - b
  --   - c
  (k : a : b : c : rest)
    | isKey k
    , Just (ind, xs) <- triple (a, b, c)
    , length (takeWhile (== ' ') k) <= ind
    , not (startsItem ind rest) ->
        (k ++ " " ++ flow xs) : flowVectors rest
  -- - - a
  --   - b
  --   - c
  (a : b : c : rest)
    | (pre, '-' : ' ' : '-' : ' ' : n1) <- span (== ' ') a
    , isNumber n1
    , Just n2 <- item (length pre + 2) b
    , Just n3 <- item (length pre + 2) c
    , not (startsItem (length pre + 2) rest) ->
        (pre ++ "- " ++ flow [n1, n2, n3]) : flowVectors rest
  (l : rest) -> l : flowVectors rest
  [] -> []
  where
    isKey l = not (null l) && last l == ':'
    flow xs = "[" ++ intercalate ", " xs ++ "]"
    item ind l = case splitAt ind l of
      (sp, '-' : ' ' : n) | all (== ' ') sp, isNumber n -> Just n
      _ -> Nothing
    triple (a, b, c) = do
      let ind = length (takeWhile (== ' ') a)
      xs <- mapM (item ind) [a, b, c]
      pure (ind, xs)
    startsItem ind rest = case rest of
      (l : _) -> maybe False (const True) (item ind l) || take (ind + 2) l == replicate ind ' ' ++ "- "
      [] -> False
    isNumber n = not (null n) && all (`elem` ("0123456789.-+eE" :: String)) n

decodeState :: BS.ByteString -> Either String MgsState
decodeState bytes = case Y.decodeEither' bytes of
  Left err -> Left (Y.prettyPrintParseException err)
  Right st -> Right st

-- Vectors as [x, y, z]; rotations as their three axes.

v3J :: V3 -> Value
v3J (V3 x y z) = toJSON [x, y, z]

parseV3 :: Value -> Parser V3
parseV3 v = do
  xs <- parseJSON v
  case xs of
    [x, y, z] -> pure (V3 x y z)
    _ -> fail "a vector needs three numbers: [x, y, z]"

rotJ :: Rot -> Value
rotJ (Rot a b c) = toJSON (map v3J [a, b, c])

parseRot :: Value -> Parser Rot
parseRot v = do
  axes <- parseJSON v >>= mapM parseV3
  case axes of
    [a, b, c] -> pure (orthonormalize (Rot a b c))
    _ -> fail "axes need three vectors"

instance ToJSON MgsState where
  toJSON st =
    object $
      [ "mgs-state" .= stateVersion
      , "stars" .= [object ["mass" .= m, "position" .= v3J p] | Star m p <- msStars st]
      , "field" .= fieldJ (msField st)
      , "simulation"
          .= object
            [ "running" .= msRunning st
            , "speed" .= msSimSpeed st
            , "free-point-masses" .= msFpmCube st
            ]
      , "render" .= msRender st
      , "config-window" .= msConfigView st
      ]
        ++ maybe [] (\w -> ["mgs-window" .= w]) (msWindow st)
    where
      fieldJ fp =
        object
          [ "gravity" .= gravConst fp
          , "time-step" .= deltaT fp
          , "iteration-limit" .= iterLimit fp
          , "escape-radius" .= escapeRadius fp
          ]

instance FromJSON MgsState where
  parseJSON = withObject "MGS state" $ \o -> do
    ver <- o .:? "mgs-state" .!= stateVersion
    if ver > stateVersion
      then fail ("this file is from a newer mgs (state version " ++ show ver ++ ")")
      else do
        stars <- o .: "stars" >>= mapM star
        fp <- o .: "field" >>= withObject "field" fieldP
        (running, speed, cube) <-
          o .: "simulation" >>= withObject "simulation" (\s ->
            (,,) <$> s .:? "running" .!= True <*> s .:? "speed" .!= 1 <*> s .:? "free-point-masses" .!= 10)
        MgsState stars fp speed running cube
          <$> o .: "render"
          <*> o .: "config-window"
          <*> o .:? "mgs-window"
    where
      star = withObject "star" $ \s -> Star <$> s .: "mass" <*> (s .: "position" >>= parseV3)
      fieldP f =
        FieldParms
          <$> f .: "gravity"
          <*> f .: "time-step"
          <*> f .: "iteration-limit"
          <*> f .: "escape-radius"

instance ToJSON RenderSettings where
  toJSON r =
    object
      [ "mode" .= (if rsMode r == Volume then "volume" else "surfaces" :: T.Text)
      , "colouring" .= colouringName (rsColouring r)
      , "surfaces" .= rsSurfaces r
      , "detail" .= rsDetail r
      , "smoothing" .= rsSmoothing r
      , "gpu" .= rsGpu r
      ]

instance FromJSON RenderSettings where
  parseJSON = withObject "render" $ \o ->
    RenderSettings
      <$> (o .: "mode" >>= modeP)
      <*> (o .: "colouring" >>= parseColouring)
      <*> o .: "surfaces"
      <*> o .: "detail"
      <*> o .: "smoothing"
      <*> o .:? "gpu" .!= True
    where
      modeP :: T.Text -> Parser RenderMode
      modeP "volume" = pure Volume
      modeP "surfaces" = pure Surfaces
      modeP m = fail ("unknown mode " ++ show m ++ " (volume or surfaces)")

colouringName :: Colouring -> T.Text
colouringName ByEscape = "escape-time"
colouringName ByStar = "closest-star"

parseColouring :: T.Text -> Parser Colouring
parseColouring "escape-time" = pure ByEscape
parseColouring "closest-star" = pure ByStar
parseColouring c = fail ("unknown colouring " ++ show c ++ " (escape-time or closest-star)")

instance ToJSON CamState where
  toJSON c = object ["yaw" .= csYaw c, "pitch" .= csPitch c, "distance" .= csDistance c]

instance FromJSON CamState where
  parseJSON = withObject "camera" $ \o ->
    CamState <$> o .: "yaw" <*> o .: "pitch" <*> o .: "distance"

instance ToJSON ConfigView where
  toJSON c =
    object
      [ "camera" .= cvCamera c
      , "show-centre" .= cvShowCentre c
      , "show-arrows" .= cvShowArrows c
      , "selected-star" .= cvSelected c
      ]

instance FromJSON ConfigView where
  parseJSON = withObject "config window" $ \o ->
    ConfigView
      <$> o .: "camera"
      <*> o .:? "show-centre" .!= True
      <*> o .:? "show-arrows" .!= True
      <*> o .:? "selected-star"

instance ToJSON RegionState where
  toJSON r = object ["centre" .= v3J (rgsCentre r), "half-side" .= rgsHalf r, "axes" .= rotJ (rgsAxes r)]

instance FromJSON RegionState where
  parseJSON = withObject "zoom region" $ \o ->
    RegionState
      <$> (o .: "centre" >>= parseV3)
      <*> o .: "half-side"
      <*> (maybe (pure identityRot) parseRot =<< o .:? "axes")

instance ToJSON WindowView where
  toJSON w =
    object
      [ "camera" .= wvCamera w
      , "centre" .= v3J (wvCentre w)
      , "zoom" .= wvZoom w
      , "zoom-box" .= fmap v3J (wvZoomBox w)
      , "zoom-box-axes" .= rotJ (wvZoomBoxAxes w)
      , "zoom-factor" .= wvZoomFactor w
      , "brightness" .= wvBrightness w
      , "show-box" .= wvShowBox w
      , "show-stars" .= wvShowStars w
      , "colour-ramp" .= [[r, g, b] | (r, g, b) <- wvRamp w]
      , "slice" .= fmap sliceJ (wvSlice w)
      , "slice-window" .= fmap sliceWindowJ (wvSliceWindow w)
      ]
    where
      sliceJ p =
        object
          [ "centre" .= v3J (spCentre p)
          , "u" .= v3J (spU p)
          , "v" .= v3J (spV p)
          , "half-side" .= spHalf p
          ]
      sliceWindowJ s =
        object
          [ "view" .= sliceJ (swPlane s)
          , "colouring" .= fmap colouringName (swColouring s)
          ]

instance FromJSON WindowView where
  parseJSON = withObject "MGS window" $ \o ->
    WindowView
      <$> o .: "camera"
      <*> (o .: "centre" >>= parseV3)
      <*> o .:? "zoom" .!= []
      <*> (traverse parseV3 =<< o .:? "zoom-box")
      <*> (maybe (pure identityRot) parseRot =<< o .:? "zoom-box-axes")
      <*> o .:? "zoom-factor" .!= 4
      <*> o .:? "brightness" .!= 1
      <*> o .:? "show-box" .!= True
      <*> o .:? "show-stars" .!= True
      <*> (o .:? "colour-ramp" .!= [] >>= mapM rgb)
      <*> (traverse sliceP =<< o .:? "slice")
      <*> (traverse sliceWindowP =<< o .:? "slice-window")
    where
      sliceWindowP = withObject "slice window" $ \s ->
        SliceWindowState
          <$> (s .: "view" >>= sliceP)
          <*> (traverse parseColouring =<< s .:? "colouring")
      rgb :: [Double] -> Parser (Double, Double, Double)
      rgb [r, g, b] = pure (r, g, b)
      rgb _ = fail "a colour needs three numbers: [red, green, blue], each 0 to 1"
      sliceP = withObject "slice" $ \s -> do
        c <- s .: "centre" >>= parseV3
        u <- s .: "u" >>= parseV3
        v <- s .: "v" >>= parseV3
        h <- s .: "half-side"
        -- keep the axes square and unit, whatever was typed in
        let Rot u' v' _ = orthonormalize (Rot u v zeroV)
        pure (SlicePlane c u' v' h)
