module GUI.Text.Raster
  ( GlyphBitmap (..)
  , emptyBitmap
  , rasterizeGlyph
  ) where

import Data.Array.Unboxed (UArray, listArray, (!))
import qualified Data.ByteString as B
import GUI.Text.Ttf

data GlyphBitmap = GlyphBitmap
  { gbLeft :: !Int
  , gbTop :: !Int
  , gbWidth :: !Int
  , gbHeight :: !Int
  , gbAdvance :: !Int
  , gbPixels :: !B.ByteString
  }
  deriving (Eq, Show)

emptyBitmap :: Int -> GlyphBitmap
emptyBitmap adv = GlyphBitmap 0 0 0 0 adv B.empty

-- Coverage mask at `size` pixels per em. Bitmap y grows downward.
rasterizeGlyph :: Ttf -> Int -> Int -> GlyphBitmap
rasterizeGlyph ttf size gid
  | size <= 0 = emptyBitmap 0
  | otherwise =
      let units = max 1 (ttfUnitsPerEm ttf)
          adv = scale units size (ttfAdvance ttf gid)
      in case ttfOutline ttf gid of
           Nothing -> emptyBitmap adv
           Just contours
             | all null contours -> emptyBitmap adv
             | otherwise -> raster units size adv contours

raster :: Int -> Int -> Int -> [[Pt]] -> GlyphBitmap
raster units size adv contours =
  let sc = fromIntegral size / fromIntegral units
      xs = [x | c <- contours, Pt x _ _ <- c]
      ys = [y | c <- contours, Pt _ y _ <- c]
      xMin = minimum xs
      xMax = maximum xs
      yMin = minimum ys
      yMax = maximum ys
      left = floor (xMin * sc)
      right = ceiling (xMax * sc)
      bottom = floor (yMin * sc)
      top = ceiling (yMax * sc)
      w = right - left + 1
      h = top - bottom + 1
  in if w < 1 || h < 1 || w > 4096 || h > 4096
       then emptyBitmap adv
       else rasterGrid units size adv contours left top w h sc

-- A broken outline must not allocate a partial picture. 4096 is only that guard.
rasterGrid :: Int -> Int -> Int -> [[Pt]] -> Int -> Int -> Int -> Int -> Double -> GlyphBitmap
rasterGrid _ _ adv contours left top w h sc =
  let toHi (Pt x y on) =
        Pt ((x * sc - fromIntegral left) * 4) ((fromIntegral top - y * sc) * 4) on
      polys = [polyline (map toHi c) | c <- contours, not (null c)]
      edges = concatMap polyEdges polys
      sw = w * 4
      sh = h * 4
      hi = fillMask sw sh edges
      cov = downsample w h hi
  in GlyphBitmap left top w h adv cov

scale :: Int -> Int -> Int -> Int
scale units size v =
  round (fromIntegral v * fromIntegral size / fromIntegral units :: Double)

-- Quadratic outlines become a closed polyline in the 4x coverage grid.
polyline :: [Pt] -> [(Double, Double)]
polyline raw = case normalize raw of
  [] -> []
  start : rest ->
    let segs = segments (xy start) rest (xy start)
    in joinSegs segs
  where
    xy (Pt x y _) = (x, y)

normalize :: [Pt] -> [Pt]
normalize [] = []
normalize (p : ps) = case break on (p : ps) of
  (_, []) ->
    let end = foldl (\_ x -> x) p ps
    in midPt end p : p : ps
  (pre, onPt : post) -> onPt : post ++ pre
  where
    on (Pt _ _ o) = o

segments
  :: (Double, Double)
  -> [Pt]
  -> (Double, Double)
  -> [[(Double, Double)]]
segments cur [] start = [line cur start]
segments cur (p : ps) start
  | on p = line cur (xy p) : segments (xy p) ps start
  | otherwise = case ps of
      [] -> [quad cur (xy p) start]
      n : ns
        | on n -> quad cur (xy p) (xy n) : segments (xy n) ns start
        | otherwise ->
            let m = mid cur' (xy n)
                cur' = xy p
            in quad cur cur' m : segments m (n : ns) start
  where
    on (Pt _ _ o) = o
    xy (Pt x y _) = (x, y)

joinSegs :: [[(Double, Double)]] -> [(Double, Double)]
joinSegs [] = []
joinSegs (s : ss) = s ++ concatMap (drop 1) ss

line :: (Double, Double) -> (Double, Double) -> [(Double, Double)]
line a b = [a, b]

quad :: (Double, Double) -> (Double, Double) -> (Double, Double) -> [(Double, Double)]
quad p0 p1 p2 = p0 : flatten p0 p1 p2

flatten
  :: (Double, Double) -> (Double, Double) -> (Double, Double) -> [(Double, Double)]
flatten p0 p1 p2
  | flatEnough p0 p1 p2 = [p2]
  | otherwise =
      let p01 = mid p0 p1
          p12 = mid p1 p2
          c = mid p01 p12
      in flatten p0 p01 c ++ flatten c p12 p2

flatEnough :: (Double, Double) -> (Double, Double) -> (Double, Double) -> Bool
flatEnough (x0, y0) (x1, y1) (x2, y2) =
  let dx = x2 - x0
      dy = y2 - y0
      dist2 = (dx * (y0 - y1) + dy * (x1 - x0)) ^ (2 :: Int)
      len2 = dx * dx + dy * dy
  in len2 < 1e-4 || dist2 <= 0.35 * 0.35 * len2

mid :: (Double, Double) -> (Double, Double) -> (Double, Double)
mid (x0, y0) (x1, y1) = ((x0 + x1) / 2, (y0 + y1) / 2)

midPt :: Pt -> Pt -> Pt
midPt (Pt x0 y0 _) (Pt x1 y1 _) = Pt ((x0 + x1) / 2) ((y0 + y1) / 2) True

polyEdges :: [(Double, Double)] -> [((Double, Double), (Double, Double))]
polyEdges pts = zip pts (drop 1 pts)

fillMask :: Int -> Int -> [((Double, Double), (Double, Double))] -> UArray Int Int
fillMask w h edges = listArray (0, w * h - 1)
  [ if covered (fromIntegral x + 0.5) (fromIntegral y + 0.5) then 1 else 0
  | y <- [0 .. h - 1]
  , x <- [0 .. w - 1]
  ]
  where
    covered px py = winding px py /= (0 :: Int)
    winding px py = sum (map (cross px py) edges)
    cross px py ((x0, y0), (x1, y1))
      | (y0 > py) == (y1 > py) = 0
      | otherwise =
          let xint = x0 + (py - y0) / (y1 - y0) * (x1 - x0)
          in if px < xint then if y1 > y0 then 1 else -1 else 0

downsample :: Int -> Int -> UArray Int Int -> B.ByteString
downsample w h samples = B.pack
  [ fromIntegral (min 255 (block x y * 255 `div` 16))
  | y <- [0 .. h - 1]
  , x <- [0 .. w - 1]
  ]
  where
    sw = w * 4
    block x y = sum
      [ samples ! ((y * 4 + sy) * sw + (x * 4 + sx))
      | sy <- [0 .. 3]
      , sx <- [0 .. 3]
      ]
