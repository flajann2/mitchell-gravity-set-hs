-- Renders the slice used for the app icon (not part of the package build).
-- Render a 2D slice of the MGS for the app icon: colour by closest
-- star, shaded by escape time. Writes a binary PPM.
import qualified Data.ByteString as BS
import qualified Data.Vector.Unboxed as VU
import System.Environment (getArgs)
import MGS.Arrangements
import MGS.Physics
import MGS.Slice
import MGS.Vec

main :: IO ()
main = do
  [out, arr, ex, ey, ez, half, size, lim] <- getArgs
  let stars = defaultArrangement (head [a | a <- [minBound .. maxBound], show a == arr])
      com = centerOfMass stars
      fp = (fieldParms defaultSimParms) {iterLimit = read lim}
      n = read size
      plane = planeFacing (com ^+^ V3 (read ex) (read ey) (read ez)) com (read half)
      (its, bs) = sliceField fp stars plane n n
      l = fromIntegral (iterLimit fp) :: Double
      px o =
        let t = log (1 + max 0 (realToFrac (its VU.! o))) / log (1 + l)
            (r, g, b) = hue (fromIntegral (bs VU.! o))
            k = 0.10 + 0.90 * t ** 0.6
         in map (\c -> fromIntegral (round (255 * min 1 (c * k)) :: Int)) [r, g, b]
      bytes = concatMap px [0 .. n * n - 1]
  BS.writeFile out (BS.pack (map (fromIntegral . fromEnum) ("P6\n" ++ show n ++ " " ++ show n ++ "\n255\n")) <> BS.pack bytes)
  where
    -- warm/cool set echoing the default escape ramp
    hue i = [(1.0, 0.62, 0.15), (0.25, 0.55, 1.0), (0.95, 0.25, 0.55), (0.35, 0.9, 0.75), (0.7, 0.4, 1.0), (1.0, 0.9, 0.3), (0.3, 0.85, 0.35), (1.0, 0.45, 0.3)] !! (i `mod` 8)

-- The icon was made from:
--   render big.ppm Tetrahedron 0 0 300 120 1024 400 +RTS -N
-- (a slice through the tetrahedral set's centre of mass, facing down
-- the z axis, 240 units across, 400 iterations), scaled to 472 pixels,
-- cut to a disc on a 512 transparent square with a dark rim and a faint
-- inner highlight, then scaled down to each size (ImageMagick, Lanczos).
-- Build it against the library: cabal exec -- ghc -O2 -threaded
--   -package mitchell-gravity-set -package bytestring -package vector
