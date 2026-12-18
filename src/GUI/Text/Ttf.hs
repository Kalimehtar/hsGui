-- TrueType reader: glyf outlines, cmap format 4 and 12, hmtx, kern and GPOS pair kerning.
-- CFF (PostScript) outlines are rejected. Hinting is ignored.
-- A .ttc collection yields its first face.
module GUI.Text.Ttf
  ( Ttf
  , Pt (..)
  , parseTtf
  , ttfUnitsPerEm
  , ttfAscent
  , ttfDescent
  , ttfLineGap
  , ttfGlyphId
  , ttfHasGlyph
  , ttfAdvance
  , ttfKern
  , ttfOutline
  , FaceStyle (..)
  , faceStyle
  , ttfFaceStyle
  , readFaceStyle
  , readCmapCount
  , readCmapStats
  ) where

import Control.Exception (IOException, catch)
import Data.Bits
import qualified Data.ByteString as B
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf16BEWith)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word
import System.IO
  ( IOMode (..)
  , SeekMode (..)
  , hSeek
  , withBinaryFile
  )

data Pt = Pt !Double !Double !Bool
  deriving (Eq, Show)

data Ttf = Ttf
  { ttfBytes :: !B.ByteString
  , ttfUnitsPerEm :: !Int
  , ttfAscent :: !Int
  , ttfDescent :: !Int
  , ttfLineGap :: !Int
  , ttfNumGlyphs :: !Int
  , ttfNumHMetrics :: !Int
  , ttfLocaLong :: !Bool
  , ttfLocaOff :: !Int
  , ttfGlyfOff :: !Int
  , ttfHmtxOff :: !Int
  , ttfCmap :: !(Char -> Maybe Int)
  , ttfKernMap :: !(Map (Int, Int) Int)
  }

data Table = Table !Int !Int

parseTtf :: B.ByteString -> Either String Ttf
parseTtf bs
  | B.length bs < 4 = Left "truncated file header"
  | tagAt bs 0 == "ttcf" = parseTtc bs
  | tagAt bs 0 == "OTTO" = Left "CFF outlines are not supported"
  | otherwise = parseSfnt bs 0

parseTtc :: B.ByteString -> Either String Ttf
parseTtc bs = do
  whenLen bs 16 "ttc header"
  let n = u32 bs 8
  if n < 1
    then Left "ttc: no faces"
    else do
      let face = u32 bs 12
      whenLen bs (face + 12) "ttc face"
      if tagAt bs face == "OTTO"
        then Left "CFF outlines are not supported"
        else parseSfnt bs face

parseSfnt :: B.ByteString -> Int -> Either String Ttf
parseSfnt bs origin = do
  whenLen bs (origin + 12) "file header"
  let nTables = u16 bs (origin + 4)
  tables <- readTables bs (origin + 12) nTables
  headT <- need tables "head"
  maxpT <- need tables "maxp"
  cmapT <- need tables "cmap"
  locaT <- need tables "loca"
  glyfT <- need tables "glyf"
  hheaT <- need tables "hhea"
  hmtxT <- need tables "hmtx"
  let units = u16 bs (tableOff headT + 18)
      locaLong = u16 bs (tableOff headT + 50) == 1
      nGlyphs = u16 bs (tableOff maxpT + 4)
      ascent = i16 bs (tableOff hheaT + 4)
      descent = i16 bs (tableOff hheaT + 6)
      lineGap = i16 bs (tableOff hheaT + 8)
      nHMetrics = u16 bs (tableOff hheaT + 34)
  cmap <- parseCmap bs (tableOff cmapT)
  let kernMap0 = case lookupTable tables "kern" of
        Nothing -> Map.empty
        Just t -> parseKern bs (tableOff t)
      gposMap = case lookupTable tables "GPOS" of
        Nothing -> Map.empty
        Just t -> parseGpos bs (tableOff t) nGlyphs
      -- GPOS wins when the same pair is also in the legacy kern table.
      kernMap = Map.union gposMap kernMap0
  pure Ttf
    { ttfBytes = bs
    , ttfUnitsPerEm = max 1 units
    , ttfAscent = ascent
    , ttfDescent = descent
    , ttfLineGap = lineGap
    , ttfNumGlyphs = nGlyphs
    , ttfNumHMetrics = max 1 nHMetrics
    , ttfLocaLong = locaLong
    , ttfLocaOff = tableOff locaT
    , ttfGlyfOff = tableOff glyfT
    , ttfHmtxOff = tableOff hmtxT
    , ttfCmap = cmap
    , ttfKernMap = kernMap
    }

-- Glyph 0 is .notdef, the box with a question mark. It is not a real hit.
ttfGlyphId :: Ttf -> Char -> Int
ttfGlyphId t c = case ttfCmap t c of
  Just g | g > 0 -> g
  _ -> 0

ttfHasGlyph :: Ttf -> Char -> Bool
ttfHasGlyph t c = ttfGlyphId t c > 0

-- A composite with USE_MY_METRICS reports that component's advance.
ttfAdvance :: Ttf -> Int -> Int
ttfAdvance t gid
  | gid < 0 || gid >= ttfNumGlyphs t = hAdvance t 0
  | otherwise = hAdvance t (metricsGlyph t gid 0)

hAdvance :: Ttf -> Int -> Int
hAdvance t gid =
  let n = ttfNumHMetrics t
      off0 = ttfHmtxOff t
      i = if gid < n then gid else n - 1
      at = off0 + i * 4
  in if at + 2 <= B.length (ttfBytes t) then u16 (ttfBytes t) at else 0

metricsGlyph :: Ttf -> Int -> Int -> Int
metricsGlyph t gid depth
  | depth > 8 = gid
  | otherwise = case ownedMetrics t gid of
      Just child | child /= gid -> metricsGlyph t child (depth + 1)
      _ -> gid

ownedMetrics :: Ttf -> Int -> Maybe Int
ownedMetrics t gid =
  let bs = ttfBytes t
      start = loca t gid
      end = loca t (gid + 1)
      at = ttfGlyfOff t + start
  in if end <= start || at + 10 > B.length bs || i16 bs at >= 0
       then Nothing
       else findOwned bs (at + 10)

findOwned :: B.ByteString -> Int -> Maybe Int
findOwned bs p
  | p + 4 > B.length bs = Nothing
  | otherwise =
      let flags = u16 bs p
          child = u16 bs (p + 2)
          p2 = skipComponent bs flags (p + 4)
      in if flags .&. 0x200 /= 0
           then Just child
           else if flags .&. 32 /= 0 then findOwned bs p2 else Nothing

ttfKern :: Ttf -> Int -> Int -> Int
ttfKern t left right = Map.findWithDefault 0 (left, right) (ttfKernMap t)

-- Contours in font units. Nothing means an empty glyph (for example space).
ttfOutline :: Ttf -> Int -> Maybe [ [Pt] ]
ttfOutline t gid
  | gid < 0 || gid >= ttfNumGlyphs t = Nothing
  | otherwise =
      let start = loca t gid
          end = loca t (gid + 1)
      in if end <= start
           then Nothing
           else case readGlyph t (ttfGlyfOff t + start) 0 of
                  [] -> Nothing
                  cs -> Just cs

loca :: Ttf -> Int -> Int
loca t i =
  let bs = ttfBytes t
      base = ttfLocaOff t
  in if ttfLocaLong t
       then u32 bs (base + i * 4)
       else u16 bs (base + i * 2) * 2

readGlyph :: Ttf -> Int -> Int -> [ [Pt] ]
readGlyph t at depth
  | depth > 8 = []
  | at + 10 > B.length (ttfBytes t) = []
  | otherwise =
      let bs = ttfBytes t
          nContours = i16 bs at
      in if nContours >= 0
           then readSimple bs at nContours
           else readComposite t at depth

readSimple :: B.ByteString -> Int -> Int -> [ [Pt] ]
readSimple bs at nContours
  | nContours <= 0 = []
  | otherwise =
      let endsAt = at + 10
          nPoints = u16 bs (endsAt + (nContours - 1) * 2) + 1
          instrAt = endsAt + nContours * 2
          instrLen = u16 bs instrAt
          flagAt = instrAt + 2 + instrLen
          (flags, coordAt) = readFlags bs flagAt nPoints
          (xs, yAt) = readCoords bs coordAt flags True
          (ys, _) = readCoords bs yAt flags False
          pts = zipWith3 (\x y f -> Pt (fromIntegral x) (fromIntegral y) f) xs ys (map onCurve flags)
          ends = [u16 bs (endsAt + i * 2) | i <- [0 .. nContours - 1]]
      in splitContours pts ends 0

onCurve :: Word8 -> Bool
onCurve f = f .&. 1 /= 0

readFlags :: B.ByteString -> Int -> Int -> ([Word8], Int)
readFlags bs at n = go at 0 []
  where
    go p have acc
      | have >= n = (reverse acc, p)
      | p >= B.length bs = (reverse acc, p)
      | otherwise =
          let f = B.index bs p
          in if f .&. 8 /= 0 && p + 1 < B.length bs
               then
                 let rep = fromIntegral (B.index bs (p + 1))
                     chunk = replicate (1 + rep) f
                 in go (p + 2) (have + 1 + rep) (reverse chunk ++ acc)
               else go (p + 1) (have + 1) (f : acc)

readCoords :: B.ByteString -> Int -> [Word8] -> Bool -> ([Int], Int)
readCoords bs at0 flags isX = go at0 0 flags []
  where
    shortBit = if isX then 2 else 4 :: Word8
    sameBit = if isX then 16 else 32 :: Word8
    go p _ [] acc = (reverse acc, p)
    go p prev (f : fs) acc
      | f .&. shortBit /= 0 =
          let v = fromIntegral (B.index bs p) :: Int
              d = if f .&. sameBit /= 0 then v else negate v
              x = prev + d
          in go (p + 1) x fs (x : acc)
      | f .&. sameBit /= 0 = go p prev fs (prev : acc)
      | otherwise =
          let d = i16 bs p
              x = prev + d
          in go (p + 2) x fs (x : acc)

splitContours :: [Pt] -> [Int] -> Int -> [ [Pt] ]
splitContours pts ends from = case ends of
  [] -> []
  e : es ->
    let count = e - from + 1
        (c, rest) = splitAt count pts
    in c : splitContours rest es (e + 1)

data CompArg = ArgXY !Double !Double | ArgPt !Int !Int

readComposite :: Ttf -> Int -> Int -> [ [Pt] ]
readComposite t at depth = go (at + 10) [] []
  where
    bs = ttfBytes t
    go p accPts accCs
      | p + 4 > B.length bs = accCs
      | otherwise =
          let flags = u16 bs p
              gid = u16 bs (p + 2)
              (args, p1) = readArgs bs flags (p + 4)
              (a, b, c, d, p2) = readXform bs flags p1
              child = case ttfOutlineChild t gid depth of
                Nothing -> []
                Just cs -> map (map (apply a b c d 0 0)) cs
              childPts = concat child
              (dx0, dy0) = compDelta flags args a b c d accPts childPts
              dx = if flags .&. 4 /= 0 then fromIntegral (round dx0 :: Int) else dx0
              dy = if flags .&. 4 /= 0 then fromIntegral (round dy0 :: Int) else dy0
              placed = map (map (shiftPt dx dy)) child
              accPts' = accPts ++ concat placed
              accCs' = accCs ++ placed
              more = flags .&. 32 /= 0
          in if more then go p2 accPts' accCs' else accCs'

ttfOutlineChild :: Ttf -> Int -> Int -> Maybe [ [Pt] ]
ttfOutlineChild t gid depth
  | gid < 0 || gid >= ttfNumGlyphs t = Nothing
  | otherwise =
      let start = loca t gid
          end = loca t (gid + 1)
      in if end <= start
           then Nothing
           else Just (readGlyph t (ttfGlyfOff t + start) (depth + 1))

apply :: Double -> Double -> Double -> Double -> Double -> Double -> Pt -> Pt
apply a b c d dx dy (Pt x y on) =
  Pt (a * x + b * y + dx) (c * x + d * y + dy) on

shiftPt :: Double -> Double -> Pt -> Pt
shiftPt dx dy (Pt x y on) = Pt (x + dx) (y + dy) on

-- Point numbers match a point already placed on the parent to a point of this
-- component. The component point is taken after the 2x2 transform.
compDelta
  :: Int -> CompArg -> Double -> Double -> Double -> Double -> [Pt] -> [Pt]
  -> (Double, Double)
compDelta flags args a b c d parent child = case args of
  ArgXY x y
    | flags .&. 0x800 /= 0 && flags .&. 0x1000 == 0 -> (a * x + b * y, c * x + d * y)
    | otherwise -> (x, y)
  ArgPt i j -> case (ptAt parent i, ptAt child j) of
    (Just (Pt px py _), Just (Pt cx cy _)) -> (px - cx, py - cy)
    _ -> (0, 0)

ptAt :: [Pt] -> Int -> Maybe Pt
ptAt ps i
  | i < 0 = Nothing
  | otherwise = go ps i
  where
    go [] _ = Nothing
    go (x : _) 0 = Just x
    go (_ : xs) n = go xs (n - 1)

-- ARGS_ARE_XY is flag bit 1. Otherwise the arguments are point indices.
readArgs :: B.ByteString -> Int -> Int -> (CompArg, Int)
readArgs bs flags p
  | flags .&. 2 == 0 =
      if flags .&. 1 /= 0
        then (ArgPt (u16 bs p) (u16 bs (p + 2)), p + 4)
        else
          ( ArgPt (fromIntegral (B.index bs p)) (fromIntegral (B.index bs (p + 1)))
          , p + 2
          )
  | flags .&. 1 /= 0 =
      (ArgXY (fromIntegral (i16 bs p)) (fromIntegral (i16 bs (p + 2))), p + 4)
  | otherwise =
      (ArgXY (fromIntegral (s8 bs p)) (fromIntegral (s8 bs (p + 1))), p + 2)

skipComponent :: B.ByteString -> Int -> Int -> Int
skipComponent bs flags p =
  let (_, p1) = readArgs bs flags p
      (_, _, _, _, p2) = readXform bs flags p1
  in p2


readXform :: B.ByteString -> Int -> Int -> (Double, Double, Double, Double, Int)
readXform bs flags p
  | flags .&. 8 /= 0 =
      let s = f2dot14 bs p in (s, 0, 0, s, p + 2)
  | flags .&. 64 /= 0 =
      let sx = f2dot14 bs p
          sy = f2dot14 bs (p + 2)
      in (sx, 0, 0, sy, p + 4)
  | flags .&. 128 /= 0 =
      let a = f2dot14 bs p
          b = f2dot14 bs (p + 2)
          c = f2dot14 bs (p + 4)
          d = f2dot14 bs (p + 6)
      in (a, b, c, d, p + 8)
  | otherwise = (1, 0, 0, 1, p)

f2dot14 :: B.ByteString -> Int -> Double
f2dot14 bs p = fromIntegral (i16 bs p) / 16384

s8 :: B.ByteString -> Int -> Int
s8 bs p =
  let v = fromIntegral (B.index bs p) :: Int
  in if v >= 128 then v - 256 else v


parseCmap :: B.ByteString -> Int -> Either String (Char -> Maybe Int)
parseCmap bs off = do
  whenLen bs (off + 4) "cmap header"
  let n = u16 bs (off + 2)
      recs = [cmapRec i | i <- [0 .. n - 1]]
      best = chooseCmap recs
  case best of
    Nothing -> Left "cmap: no Unicode subtable"
    Just (fmt, sub) -> case fmt of
      4 -> Right (lookup4 bs sub)
      12 -> Right (lookup12 bs sub)
      _ -> Left "cmap: unsupported format"
  where
    cmapRec i =
      let p = off + 4 + i * 8
      in (u16 bs p, u16 bs (p + 2), u16 bs (off + u32 bs (p + 4)), off + u32 bs (p + 4))
      -- platform, encoding, format, absolute offset

chooseCmap :: [(Int, Int, Int, Int)] -> Maybe (Int, Int)
chooseCmap recs =
  let score :: (Int, Int, Int, Int) -> Int
      score (plat, enc, fmt, _)
        | fmt /= 4 && fmt /= 12 = 0
        | plat == 3 && enc == 10 && fmt == 12 = 100
        | plat == 0 && fmt == 12 = 90
        | plat == 3 && enc == 1 && fmt == 4 = 80
        | plat == 0 && fmt == 4 = 70
        | fmt == 12 = 60
        | fmt == 4 = 50
        | otherwise = 0
      ranked = filter (\r -> score r > (0 :: Int)) recs
  in case ranked of
       [] -> Nothing
       xs ->
         let (_, _, fmt, at) = foldl1 better xs
             better a b = if score a >= score b then a else b
         in Just (fmt, at)

lookup4 :: B.ByteString -> Int -> Char -> Maybe Int
lookup4 bs off ch =
  let c = fromEnum ch
      segX2 = u16 bs (off + 6)
      segCount = segX2 `div` 2
      end0 = off + 14
      start0 = end0 + segCount * 2 + 2
      delta0 = start0 + segCount * 2
      range0 = delta0 + segCount * 2
      go i
        | i >= segCount = Nothing
        | c > u16 bs (end0 + i * 2) = go (i + 1)
        | c < u16 bs (start0 + i * 2) = Nothing
        | otherwise =
            let roff = u16 bs (range0 + i * 2)
                delta = i16 bs (delta0 + i * 2)
                start = u16 bs (start0 + i * 2)
            in if roff == 0
                 then realGlyph ((c + delta) .&. 0xFFFF)
                 else
                   let pos = range0 + i * 2 + roff + (c - start) * 2
                       g = if pos + 1 < B.length bs then u16 bs pos else 0
                   in if g == 0 then Nothing else realGlyph ((g + delta) .&. 0xFFFF)
  in if c < 0 || c > 0xFFFF then Nothing else go 0

realGlyph :: Int -> Maybe Int
realGlyph gid = if gid > 0 then Just gid else Nothing

lookup12 :: B.ByteString -> Int -> Char -> Maybe Int
lookup12 bs off ch =
  let c = fromIntegral (fromEnum ch) :: Int
      n = u32 bs (off + 12)
      go i
        | i >= n = Nothing
        | otherwise =
            let p = off + 16 + i * 12
                start = u32 bs p
                end = u32 bs (p + 4)
                glyph = u32 bs (p + 8)
            in if c < start
                 then Nothing
                 else if c <= end
                   then realGlyph (glyph + (c - start))
                   else go (i + 1)
  in go 0

parseKern :: B.ByteString -> Int -> Map (Int, Int) Int
parseKern bs off
  | off + 4 > B.length bs = Map.empty
  | otherwise =
      let nTables = u16 bs (off + 2)
      in go (off + 4) nTables Map.empty
  where
    go _ 0 acc = acc
    go p n acc
      | p + 6 > B.length bs = acc
      | otherwise =
          let len = u16 bs (p + 2)
              coverage = u16 bs (p + 4)
              fmt = coverage .&. 0xFF
              horizontal = coverage .&. 1 /= 0
              acc' =
                if fmt == 0 && horizontal
                  then parseKern0 bs p acc
                  else acc
          in go (p + len) (n - 1) acc'

parseKern0 :: B.ByteString -> Int -> Map (Int, Int) Int -> Map (Int, Int) Int
parseKern0 bs p acc
  | p + 14 > B.length bs = acc
  | otherwise =
      let nPairs = u16 bs (p + 6)
          base = p + 14
          step i m
            | i >= nPairs = m
            | otherwise =
                let q = base + i * 6
                    left = u16 bs q
                    right = u16 bs (q + 2)
                    val = i16 bs (q + 4)
                in step (i + 1) (Map.insert (left, right) val m)
      in if base + nPairs * 6 > B.length bs then acc else step 0 acc

-- Pair kerning from the 'kern' feature of DFLT/dflt and latn/dflt.
-- Lookup type 2 (formats 1 and 2) and type 9 when it points at type 2.
-- The stored value is the first glyph's XAdvance.
parseGpos :: B.ByteString -> Int -> Int -> Map (Int, Int) Int
parseGpos bs off nGlyphs
  | not (has bs off 10) || u16 bs off /= 1 = Map.empty
  | otherwise =
      let scriptList = off + u16 bs (off + 4)
          featureList = off + u16 bs (off + 6)
          lookupList = off + u16 bs (off + 8)
          idxs = kernLookups bs scriptList featureList
      in foldl (\m i -> Map.union (readLookup bs lookupList i nGlyphs) m) Map.empty idxs

kernLookups :: B.ByteString -> Int -> Int -> [Int]
kernLookups bs scriptList featureList
  | not (has bs scriptList 2) = []
  | otherwise =
      let n = u16 bs scriptList
          featIdxs = concat
            [ langFeatures bs (scriptList + rel)
            | i <- [0 .. n - 1]
            , let p = scriptList + 2 + i * 6
            , has bs p 6
            , let name = tagAt bs p
            , name == "DFLT" || name == "latn"
            , let rel = u16 bs (p + 4)
            ]
      in concat
           [ featureLookups bs featureList fi
           | fi <- featIdxs
           , featureTag bs featureList fi == Just "kern"
           ]

langFeatures :: B.ByteString -> Int -> [Int]
langFeatures bs scriptOff
  | not (has bs scriptOff 4) = []
  | otherwise =
      let def = u16 bs scriptOff
          n = u16 bs (scriptOff + 2)
          defFeats = if def == 0 then [] else langSysFeats bs (scriptOff + def)
          named =
            [ langSysFeats bs (scriptOff + u16 bs (p + 4))
            | i <- [0 .. n - 1]
            , let p = scriptOff + 4 + i * 6
            , has bs p 6
            , tagAt bs p == "dflt"
            ]
      in defFeats ++ concat named

langSysFeats :: B.ByteString -> Int -> [Int]
langSysFeats bs p
  | not (has bs p 6) = []
  | otherwise =
      let req = u16 bs (p + 2)
          n = u16 bs (p + 4)
          xs =
            [ u16 bs (p + 6 + i * 2)
            | i <- [0 .. n - 1]
            , has bs (p + 6 + i * 2) 2
            ]
      in [req | req /= 0xFFFF] ++ xs

featureTag :: B.ByteString -> Int -> Int -> Maybe String
featureTag bs featureList fi
  | not (has bs (featureList + 2 + fi * 6) 4) = Nothing
  | otherwise = Just (tagAt bs (featureList + 2 + fi * 6))

featureLookups :: B.ByteString -> Int -> Int -> [Int]
featureLookups bs featureList fi
  | not (has bs (featureList + 2 + fi * 6) 6) = []
  | otherwise =
      let fo = featureList + u16 bs (featureList + 2 + fi * 6 + 4)
      in if not (has bs fo 4)
           then []
           else
             let n = u16 bs (fo + 2)
             in [u16 bs (fo + 4 + i * 2) | i <- [0 .. n - 1], has bs (fo + 4 + i * 2) 2]

readLookup :: B.ByteString -> Int -> Int -> Int -> Map (Int, Int) Int
readLookup bs lookupList li nGlyphs
  | not (has bs (lookupList + 2 + li * 2) 2) = Map.empty
  | otherwise =
      let lo = lookupList + u16 bs (lookupList + 2 + li * 2)
      in if not (has bs lo 6)
           then Map.empty
           else
             let lt = u16 bs lo
                 flag = u16 bs (lo + 2)
                 nsub = u16 bs (lo + 4)
                 extra = if flag .&. 0x10 /= 0 then 2 else 0
                 base = lo + 6 + extra
             in foldl
                  (\m i -> Map.union (readSub bs lo lt (base + i * 2) nGlyphs) m)
                  Map.empty
                  [0 .. nsub - 1]

readSub :: B.ByteString -> Int -> Int -> Int -> Int -> Map (Int, Int) Int
readSub bs lo lt offAt nGlyphs
  | not (has bs offAt 2) = Map.empty
  | otherwise =
      let sub = lo + u16 bs offAt
      in case lt of
           2 -> readPair bs sub nGlyphs
           9 -> readExt bs sub nGlyphs
           _ -> Map.empty

readExt :: B.ByteString -> Int -> Int -> Map (Int, Int) Int
readExt bs sub nGlyphs
  | not (has bs sub 8) || u16 bs sub /= 1 = Map.empty
  | u16 bs (sub + 2) == 2 = readPair bs (sub + u32 bs (sub + 4)) nGlyphs
  | otherwise = Map.empty

readPair :: B.ByteString -> Int -> Int -> Map (Int, Int) Int
readPair bs sub nGlyphs
  | not (has bs sub 8) = Map.empty
  | otherwise =
      let pf = u16 bs sub
          cov = sub + u16 bs (sub + 2)
          vf1 = u16 bs (sub + 4)
          vf2 = u16 bs (sub + 6)
          glyphs = coverageGlyphs bs cov
      in case pf of
           1 -> pairFmt1 bs sub vf1 vf2 glyphs
           2 -> pairFmt2 bs sub vf1 vf2 glyphs nGlyphs
           _ -> Map.empty

pairFmt1 :: B.ByteString -> Int -> Int -> Int -> [Int] -> Map (Int, Int) Int
pairFmt1 bs sub vf1 vf2 glyphs
  | not (has bs sub 10) = Map.empty
  | otherwise =
      let n = u16 bs (sub + 8)
          stride = 2 + valueSize vf1 + valueSize vf2
          add m (g1, oi)
            | not (has bs (sub + 10 + oi * 2) 2) = m
            | otherwise =
                let ps = sub + u16 bs (sub + 10 + oi * 2)
                in if not (has bs ps 2)
                     then m
                     else addPairs ps g1 m
          addPairs ps g1 m =
            let pvc = u16 bs ps
                step k acc
                  | k >= pvc = acc
                  | otherwise =
                      let q = ps + 2 + k * stride
                      in if not (has bs q stride)
                           then acc
                           else
                             let g2 = u16 bs q
                                 xa = xAdvance bs (q + 2) vf1
                             in step (k + 1) (Map.insert (g1, g2) xa acc)
            in step 0 m
      in foldl add Map.empty (zip glyphs [0 .. n - 1])

pairFmt2 :: B.ByteString -> Int -> Int -> Int -> [Int] -> Int -> Map (Int, Int) Int
pairFmt2 bs sub vf1 vf2 glyphs nGlyphs
  | not (has bs sub 16) = Map.empty
  | otherwise =
      let cd1 = sub + u16 bs (sub + 8)
          cd2 = sub + u16 bs (sub + 10)
          c1n = u16 bs (sub + 12)
          c2n = u16 bs (sub + 14)
          cls1 = classOf bs cd1
          groups2 = classGroups bs cd2
          listed2 = classListed bs cd2
          stride = valueSize vf1 + valueSize vf2
          base = sub + 16
          g1s c = [g | g <- glyphs, cls1 g == c]
          g2s c
            | c == 0 =
                if nGlyphs <= 0 || nGlyphs > 8192
                  then []
                  else [g | g <- [0 .. nGlyphs - 1], g `notElem` listed2]
            | otherwise = findClass groups2 c
          add m (c1, c2)
            | c1 >= c1n || c2 >= c2n = m
            | otherwise =
                let rec = base + (c1 * c2n + c2) * stride
                    xa = if has bs rec (valueSize vf1) then xAdvance bs rec vf1 else 0
                    lefts = g1s c1
                    rights = g2s c2
                in if xa == 0 || null lefts || null rights
                     then m
                     else
                       if c2 == 0 && length lefts * length rights > 200000
                         then m
                         else foldl (\acc (a, b) -> Map.insert (a, b) xa acc) m
                              [(a, b) | a <- lefts, b <- rights]
      in foldl add Map.empty [(c1, c2) | c1 <- [0 .. c1n - 1], c2 <- [0 .. c2n - 1]]

findClass :: [(Int, [Int])] -> Int -> [Int]
findClass [] _ = []
findClass ((c, gs) : rest) want
  | c == want = gs
  | otherwise = findClass rest want

coverageGlyphs :: B.ByteString -> Int -> [Int]
coverageGlyphs bs cov
  | not (has bs cov 4) = []
  | otherwise =
      let fmt = u16 bs cov
          n = u16 bs (cov + 2)
      in case fmt of
           1 ->
             [u16 bs (cov + 4 + i * 2) | i <- [0 .. n - 1], has bs (cov + 4 + i * 2) 2]
           2 ->
             concat
               [ rangeGlyphs bs (cov + 4 + i * 6)
               | i <- [0 .. n - 1]
               , has bs (cov + 4 + i * 6) 6
               ]
           _ -> []

rangeGlyphs :: B.ByteString -> Int -> [Int]
rangeGlyphs bs p =
  let s = u16 bs p
      e = u16 bs (p + 2)
  in if e < s || e - s > 4096 then [] else [s .. e]

classOf :: B.ByteString -> Int -> Int -> Int
classOf bs off g
  | not (has bs off 4) = 0
  | u16 bs off == 1 =
      let start = u16 bs (off + 2)
          n = u16 bs (off + 4)
          i = g - start
      in if i < 0 || i >= n || not (has bs (off + 6 + i * 2) 2)
           then 0
           else u16 bs (off + 6 + i * 2)
  | u16 bs off == 2 =
      let n = u16 bs (off + 2)
          go i
            | i >= n = 0
            | not (has bs (off + 4 + i * 6) 6) = 0
            | otherwise =
                let s = u16 bs (off + 4 + i * 6)
                    e = u16 bs (off + 4 + i * 6 + 2)
                    c = u16 bs (off + 4 + i * 6 + 4)
                in if g >= s && g <= e then c else go (i + 1)
      in go 0
  | otherwise = 0

classGroups :: B.ByteString -> Int -> [(Int, [Int])]
classGroups bs off
  | not (has bs off 4) = []
  | u16 bs off == 1 =
      let start = u16 bs (off + 2)
          n = u16 bs (off + 4)
          step i acc
            | i >= n || not (has bs (off + 6 + i * 2) 2) = acc
            | otherwise =
                let c = u16 bs (off + 6 + i * 2)
                    acc' = if c == 0 then acc else insertGlyph acc c (start + i)
                in step (i + 1) acc'
      in step 0 []
  | u16 bs off == 2 =
      let n = u16 bs (off + 2)
          step i acc
            | i >= n || not (has bs (off + 4 + i * 6) 6) = acc
            | otherwise =
                let s = u16 bs (off + 4 + i * 6)
                    e = u16 bs (off + 4 + i * 6 + 2)
                    c = u16 bs (off + 4 + i * 6 + 4)
                    acc' =
                      if c == 0 || e < s || e - s > 4096
                        then acc
                        else foldl (\m g -> insertGlyph m c g) acc [s .. e]
                in step (i + 1) acc'
      in step 0 []
  | otherwise = []

insertGlyph :: [(Int, [Int])] -> Int -> Int -> [(Int, [Int])]
insertGlyph [] c g = [(c, [g])]
insertGlyph ((c0, gs) : rest) c g
  | c0 == c = (c0, g : gs) : rest
  | otherwise = (c0, gs) : insertGlyph rest c g

classListed :: B.ByteString -> Int -> [Int]
classListed bs off = concatMap snd (classGroups bs off)

valueSize :: Int -> Int
valueSize fmt = popCount (fmt .&. 0xFF) * 2

xAdvance :: B.ByteString -> Int -> Int -> Int
xAdvance bs p fmt
  | fmt .&. 4 == 0 = 0
  | otherwise =
      let skip = popCount (fmt .&. 3)
      in if has bs (p + skip * 2) 2 then i16 bs (p + skip * 2) else 0

has :: B.ByteString -> Int -> Int -> Bool
has bs i n = i >= 0 && n >= 0 && i + n <= B.length bs

readTables :: B.ByteString -> Int -> Int -> Either String [(String, Table)]
readTables bs at n
  | at + n * 16 > B.length bs = Left "table directory truncated"
  | otherwise = Right [entry i | i <- [0 .. n - 1]]
  where
    entry i =
      let p = at + i * 16
      in (tagAt bs p, Table (u32 bs (p + 8)) (u32 bs (p + 12)))

tagAt :: B.ByteString -> Int -> String
tagAt bs i = map (toEnum . fromIntegral) [B.index bs (i + k) | k <- [0 .. 3]]

need :: [(String, Table)] -> String -> Either String Table
need ts name = case lookup name ts of
  Just t -> Right t
  Nothing -> Left ("missing table " ++ name)

lookupTable :: [(String, Table)] -> String -> Maybe Table
lookupTable = flip lookup

tableOff :: Table -> Int
tableOff (Table o _) = o

whenLen :: B.ByteString -> Int -> String -> Either String ()
whenLen bs n what
  | B.length bs >= n = Right ()
  | otherwise = Left ("truncated " ++ what)

u16 :: B.ByteString -> Int -> Int
u16 bs i =
  fromIntegral (B.index bs i) `shiftL` 8 .|. fromIntegral (B.index bs (i + 1))

i16 :: B.ByteString -> Int -> Int
i16 bs i =
  let w = u16 bs i
  in if w >= 0x8000 then w - 0x10000 else w

u32 :: B.ByteString -> Int -> Int
u32 bs i =
  fromIntegral (B.index bs i) `shiftL` 24
    .|. fromIntegral (B.index bs (i + 1)) `shiftL` 16
    .|. fromIntegral (B.index bs (i + 2)) `shiftL` 8
    .|. fromIntegral (B.index bs (i + 3))

-- Family and weight from the name and OS/2 tables. Used to find bold and italic
-- files next to the loaded face. The full outline is not parsed.
data FaceStyle = FaceStyle
  { faceFamily :: !T.Text
  , faceWeight :: !Int
  , faceItalic :: !Bool
  }
  deriving (Eq, Show)

ttfFaceStyle :: Ttf -> Maybe FaceStyle
ttfFaceStyle t = faceStyle (ttfBytes t)

faceStyle :: B.ByteString -> Maybe FaceStyle
faceStyle bs
  | B.length bs < 12 = Nothing
  | tagAt bs 0 == "OTTO" = Nothing
  | tagAt bs 0 == "ttcf" = ttcFace bs
  | otherwise = sfntFace bs 0

ttcFace :: B.ByteString -> Maybe FaceStyle
ttcFace bs
  | B.length bs < 16 || u32 bs 8 < 1 = Nothing
  | otherwise =
      let face = u32 bs 12
      in if face < 0 || face + 12 > B.length bs || tagAt bs face == "OTTO"
           then Nothing
           else sfntFace bs face

sfntFace :: B.ByteString -> Int -> Maybe FaceStyle
sfntFace bs origin
  | origin < 0 || origin + 12 > B.length bs = Nothing
  | otherwise =
      let n = u16 bs (origin + 4)
      in if n <= 0 || n > 64 || origin + 12 + n * 16 > B.length bs
           then Nothing
           else
             let tables = directory bs (origin + 12) n
                 names = case lookup "name" tables of
                   Just (off, len) -> nameMap (slice bs off len)
                   Nothing -> Map.empty
                 styled = case lookup "OS/2" tables of
                   Just (off, len) -> fromOs2 (slice bs off len) names
                   Nothing -> fromSub names
             in if T.null (faceFamily styled) then Nothing else Just styled

directory :: B.ByteString -> Int -> Int -> [(String, (Int, Int))]
directory bs at n =
  [ let p = at + i * 16
    in (tagAt bs p, (u32 bs (p + 8), u32 bs (p + 12)))
  | i <- [0 .. n - 1]
  ]

slice :: B.ByteString -> Int -> Int -> B.ByteString
slice bs off len
  | off < 0 || len <= 0 || off >= B.length bs = B.empty
  | otherwise = B.take (min len (256 * 1024)) (B.drop off bs)

nameMap :: B.ByteString -> Map Int T.Text
nameMap bs
  | B.length bs < 6 = Map.empty
  | otherwise =
      let count = u16 bs 2
          storage = u16 bs 4
          recs =
            [ record bs storage i
            | i <- [0 .. count - 1]
            , 6 + (i + 1) * 12 <= B.length bs
            ]
      in Map.map snd (Map.fromListWith prefer (concat recs))

record :: B.ByteString -> Int -> Int -> [(Int, (Int, T.Text))]
record bs storage i =
  let p = 6 + i * 12
      plat = u16 bs p
      enc = u16 bs (p + 2)
      lang = u16 bs (p + 4)
      nid = u16 bs (p + 6)
      len = u16 bs (p + 8)
      off = u16 bs (p + 10)
      rank = nameRank plat enc
  in if rank >= 9 || storage + off + len > B.length bs
       then []
       else
         let raw = B.take len (B.drop (storage + off) bs)
             text = T.filter (/= '\0') (decodeUtf16BEWith lenientDecode raw)
         in if T.null text then [] else [(nid, (rank * 4 + langRank lang, text))]

nameRank :: Int -> Int -> Int
nameRank 3 1 = 0
nameRank 0 _ = 1
nameRank _ _ = 9

langRank :: Int -> Int
langRank 0x409 = 0
langRank 0 = 1
langRank _ = 2

prefer :: (Int, T.Text) -> (Int, T.Text) -> (Int, T.Text)
prefer a b = if fst a <= fst b then a else b

fromOs2 :: B.ByteString -> Map Int T.Text -> FaceStyle
fromOs2 bs names
  | B.length bs < 8 = fromSub names
  | otherwise =
      let weight = u16 bs 4
          sel = if B.length bs >= 64 then u16 bs 62 else 0
          italic = sel .&. 1 /= 0 || sel .&. 512 /= 0
      in FaceStyle (familyName names) (if weight == 0 then 400 else weight) italic

fromSub :: Map Int T.Text -> FaceStyle
fromSub names =
  let sub = T.toCaseFold (nameOf 17 names)
      bold = T.isInfixOf (T.pack "bold") sub
      italic =
        T.isInfixOf (T.pack "italic") sub || T.isInfixOf (T.pack "oblique") sub
  in FaceStyle (familyName names) (if bold then 700 else 400) italic

familyName :: Map Int T.Text -> T.Text
familyName names =
  let preferred = nameOf 16 names
  in if T.null preferred then nameOf 1 names else preferred

nameOf :: Int -> Map Int T.Text -> T.Text
nameOf i names = Map.findWithDefault T.empty i names

readFaceStyle :: FilePath -> IO (Maybe FaceStyle)
readFaceStyle path =
  withBinaryFile path ReadMode inspect `catch` \(_ :: IOException) -> pure Nothing
  where
    inspect h = do
      hdr <- B.hGet h 12
      if B.length hdr < 12
        then pure Nothing
        else case tagAt hdr 0 of
          "OTTO" -> pure Nothing
          "ttcf" -> do
            offb <- B.hGet h 4
            if B.length offb < 4 || u32 hdr 8 < 1
              then pure Nothing
              else readSfnt h (u32 offb 0)
          _ -> readSfnt h (0 :: Int)
    readSfnt h origin = do
      hSeek h AbsoluteSeek (fromIntegral origin)
      hdr <- B.hGet h 12
      if B.length hdr < 12 || tagAt hdr 0 == "OTTO"
        then pure Nothing
        else do
          let n = u16 hdr 4
          if n <= 0 || n > 64
            then pure Nothing
            else do
              dir <- B.hGet h (n * 16)
              if B.length dir < n * 16
                then pure Nothing
                else do
                  let tables = directory dir 0 n
                  nameBytes <- readTable h tables "name"
                  os2 <- readTable h tables "OS/2"
                  let names = nameMap nameBytes
                      styled =
                        if B.null os2 then fromSub names else fromOs2 os2 names
                  pure $
                    if T.null (faceFamily styled) then Nothing else Just styled
    readTable h tables key = case lookup key tables of
      Nothing -> pure B.empty
      Just (off, len)
        | off < 0 || len <= 0 -> pure B.empty
        | otherwise -> do
            hSeek h AbsoluteSeek (fromIntegral off)
            B.hGet h (min len (256 * 1024))

-- Code points that map to a glyph other than glyph 0.
-- Only the cmap table is read. A collection uses its first face.
-- Format 4 and format 12 count; CFF and any other format count as zero.
readCmapCount :: FilePath -> IO Int
readCmapCount path = fst <$> readCmapStats path

-- Total mapped characters, and how many of them fall in the emoji ranges.
readCmapStats :: FilePath -> IO (Int, Int)
readCmapStats path =
  withBinaryFile path ReadMode inspect `catch` \(_ :: IOException) -> pure (0, 0)
  where
    inspect h = do
      hdr <- B.hGet h 12
      if B.length hdr < 12
        then pure (0, 0)
        else case tagAt hdr 0 of
          "OTTO" -> pure (0, 0)
          "ttcf" -> do
            offb <- B.hGet h 4
            if B.length offb < 4 || u32 hdr 8 < 1
              then pure (0, 0)
              else cmapAt h (u32 offb 0)
          _ -> cmapAt h (0 :: Int)
    cmapAt h origin = do
      hSeek h AbsoluteSeek (fromIntegral origin)
      hdr <- B.hGet h 12
      if B.length hdr < 12 || tagAt hdr 0 == "OTTO"
        then pure (0, 0)
        else do
          let n = u16 hdr 4
          if n <= 0 || n > 64
            then pure (0, 0)
            else do
              dir <- B.hGet h (n * 16)
              if B.length dir < n * 16
                then pure (0, 0)
                else case lookup "cmap" (directory dir 0 n) of
                  Nothing -> pure (0, 0)
                  Just (off, len)
                    | off < 0 || len <= 0 -> pure (0, 0)
                    | otherwise -> do
                        hSeek h AbsoluteSeek (fromIntegral off)
                        bs <- B.hGet h (min len (4 * 1024 * 1024))
                        pure (countCmap bs)

countCmap :: B.ByteString -> (Int, Int)
countCmap bs
  | not (has bs 0 4) = (0, 0)
  | otherwise = case chooseCmap (rows 0 (min 64 (u16 bs 2))) of
      Just (4, off) -> count4 bs off
      Just (12, off) -> count12 bs off
      _ -> (0, 0)
  where
    rows i n
      | i >= n = []
      | otherwise = case cmapRow bs i of
          Just r -> r : rows (i + 1) n
          Nothing -> rows (i + 1) n

cmapRow :: B.ByteString -> Int -> Maybe (Int, Int, Int, Int)
cmapRow bs i
  | not (has bs p 8) = Nothing
  | not (has bs sub 2) = Nothing
  | otherwise = Just (u16 bs p, u16 bs (p + 2), u16 bs sub, sub)
  where
    p = 4 + i * 8
    sub = u32 bs (p + 4)

count4 :: B.ByteString -> Int -> (Int, Int)
count4 bs off
  | not (has bs off 14) = (0, 0)
  | segCount <= 0 || not (has bs end0 (tablesEnd - end0)) = (0, 0)
  | otherwise = go (0, 0) 0
  where
    segCount = u16 bs (off + 6) `div` 2
    end0 = off + 14
    start0 = end0 + segCount * 2 + 2
    delta0 = start0 + segCount * 2
    range0 = delta0 + segCount * 2
    tablesEnd = range0 + segCount * 2
    go (!n, !e) i
      | i >= segCount = (n, e)
      | otherwise =
          let (dn, de) = segInk bs i start0 end0 delta0 range0
          in go (n + dn, e + de) (i + 1)

segInk :: B.ByteString -> Int -> Int -> Int -> Int -> Int -> (Int, Int)
segInk bs i start0 end0 delta0 range0 =
  let start = u16 bs (start0 + i * 2)
      end = u16 bs (end0 + i * 2)
      roff = u16 bs (range0 + i * 2)
      delta = i16 bs (delta0 + i * 2)
  in if end < start
       then (0, 0)
       else if roff == 0
         then (deltaInk start end delta, emojiDelta start end delta)
         else rangeInk bs (range0 + i * 2 + roff) start end delta

-- Format 4 with a zero range offset: glyph id is (code + delta) mod 65536.
-- Inside one Unicode plane that product is zero for at most two codes.
deltaInk :: Int -> Int -> Int -> Int
deltaInk start end delta =
  let total = end - start + 1
      dead c = c >= start && c <= end && (c + delta) .&. 0xFFFF == 0
      drop1 = if dead (negate delta) then 1 else 0
      drop2 = if dead (65536 - delta) then 1 else 0
  in total - drop1 - drop2

rangeInk :: B.ByteString -> Int -> Int -> Int -> Int -> (Int, Int)
rangeInk bs base start end delta = go 0 0 start
  where
    go !n !e c
      | c > end = (n, e)
      | otherwise =
          let pos = base + (c - start) * 2
              g = if has bs pos 2 then u16 bs pos else 0
              gid = (g + delta) .&. 0xFFFF
              hit = g /= 0 && gid > 0
              n' = if hit then n + 1 else n
              e' = if hit && emojiCode c then e + 1 else e
          in go n' e' (c + 1)

count12 :: B.ByteString -> Int -> (Int, Int)
count12 bs off
  | not (has bs off 16) = (0, 0)
  | bytes < 16 || not (has bs off bytes) = (0, 0)
  | otherwise = go (0, 0) 0
  where
    n = u32 bs (off + 12)
    bytes = 16 + n * 12
    go (!acc, !em) i
      | i >= n = (acc, em)
      | otherwise =
          let p = off + 16 + i * 12
              start = u32 bs p
              end = u32 bs (p + 4)
              glyph = u32 bs (p + 8)
          in go (acc + groupInk start end glyph, em + groupEmoji start end glyph) (i + 1)

groupInk :: Int -> Int -> Int -> Int
groupInk start end glyph
  | end < start = 0
  | glyph > 0 = end - start + 1
  | otherwise = max 0 (end - start)

-- Miscellaneous symbols, dingbats, and the emoji blocks in the supplementary plane.
emojiCode :: Int -> Bool
emojiCode c =
  (c >= 0x2600 && c <= 0x27BF) || (c >= 0x1F300 && c <= 0x1FAFF)

emojiSpans :: [(Int, Int)]
emojiSpans = [(0x2600, 0x27BF), (0x1F300, 0x1FAFF)]

emojiDelta :: Int -> Int -> Int -> Int
emojiDelta start end delta = sum (map piece emojiSpans)
  where
    piece (lo, hi) =
      let a = max start lo
          b = min end hi
      in if b < a then 0 else deltaInk a b delta

groupEmoji :: Int -> Int -> Int -> Int
groupEmoji start end glyph
  | end < start || glyph < 0 = 0
  | otherwise = sum (map piece emojiSpans)
  where
    piece (lo, hi) =
      let a = max start lo
          b = min end hi
          raw = if b < a then 0 else b - a + 1
          drops = glyph == 0 && a <= start && start <= b
      in if glyph > 0 then raw else max 0 (if drops then raw - 1 else raw)
