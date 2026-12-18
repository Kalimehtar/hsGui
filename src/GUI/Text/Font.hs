module GUI.Text.Font
  ( Font
  , fontTtf
  , fontGlyph
  , loadDefaultFont
  , loadFontFile
  , setCurrentFont
  , glyphBitmap
  , glyphHasInk
  , gbWidth
  , requireFont
  , variantFont
  , useWidestFallbacks
  , widestFallbackPaths
  ) where

import Control.Exception (IOException, catch)
import Control.Monad (when)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (minimumBy, nubBy, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import qualified Data.Text as T
import GUI.Text.Raster (GlyphBitmap (..), emptyBitmap, gbWidth, rasterizeGlyph)
import GUI.Text.Ttf
  ( FaceStyle (..)
  , Ttf
  , parseTtf
  , readCmapStats
  , readFaceStyle
  , ttfFaceStyle
  , ttfAdvance
  , ttfGlyphId
  , ttfHasGlyph
  , ttfUnitsPerEm
  )
import GUI.Types (FontVariant (..))
import System.Directory (doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Unsafe (unsafePerformIO)

data Font = Font
  { fontPath :: !FilePath
  , fontTtf :: !Ttf
  , fontNext :: ![Ttf]
  , fontFallbackPaths :: !(IORef [FilePath])
  , fontFallbackFaces :: !(IORef [Ttf])
  , fontCache :: !(IORef (Map (Int, Char) GlyphBitmap))
  , fontSiblings :: !(Map FontVariant Font)
  }

-- Opened fallback faces, not files that failed to parse.
-- `useWidestFallbacks` installs at most this many paths.
maxFallbackFaces :: Int
maxFallbackFaces = 8

loadFontFile :: FilePath -> IO Font
loadFontFile path = do
  ttf <- readFace path
  sibs <- siblingFaces path ttf
  makeFont path ttf [] sibs

-- The loaded face is `Regular`. Bold, italic and bold-italic come from other
-- files of the same family in that directory. A missing file keeps this face.
variantFont :: Font -> FontVariant -> Font
variantFont font Regular = font
variantFont font v = Map.findWithDefault font v (fontSiblings font)

makeFont :: FilePath -> Ttf -> [FilePath] -> [(FontVariant, Ttf)] -> IO Font
makeFont own ttf paths siblings = do
  rest <- newIORef paths
  faces <- newIORef []
  cache <- newIORef Map.empty
  let base = Font
        { fontPath = own
        , fontTtf = ttf
        , fontNext = []
        , fontFallbackPaths = rest
        , fontFallbackFaces = faces
        , fontCache = cache
        , fontSiblings = Map.empty
        }
  built <- mapM (one base) siblings
  pure base { fontSiblings = Map.fromList built }
  where
    one base (v, face) = do
      sibCache <- newIORef Map.empty
      pure
        ( v
        , base
            { fontTtf = face
            , fontNext = [ttf]
            , fontCache = sibCache
            , fontSiblings = Map.empty
            }
        )

glyphHasInk :: Font -> Int -> Char -> IO Bool
glyphHasInk font size ch = do
  bmp <- glyphBitmap font size ch
  pure (gbWidth bmp > 0 && gbHeight bmp > 0 && B.any (/= 0) (gbPixels bmp))

glyphBitmap :: Font -> Int -> Char -> IO GlyphBitmap
glyphBitmap font size ch = do
  cache <- readIORef (fontCache font)
  case Map.lookup (size, ch) cache of
    Just bmp -> pure bmp
    Nothing -> do
      let bmp = bitmapOf font size ch
      modifyIORef' (fontCache font) (Map.insert (size, ch) bmp)
      pure bmp

-- Face index, the face, and the glyph when this character exists somewhere.
-- Glyph 0 is .notdef. Callers draw an empty mask instead of that box.
fontGlyph :: Font -> Char -> (Int, Ttf, Maybe Int)
fontGlyph font ch = unsafePerformIO (resolveGlyph font ch)

bitmapOf :: Font -> Int -> Char -> GlyphBitmap
bitmapOf font size ch = case fontGlyph font ch of
  (_, face, Just gid) | gid > 0 -> rasterizeGlyph face size gid
  _ ->
    let t = fontTtf font
        units = max 1 (ttfUnitsPerEm t)
    in emptyBitmap (scale units size (ttfAdvance t 0))

scale :: Int -> Int -> Int -> Int
scale units size v =
  round (fromIntegral v * fromIntegral size / fromIntegral units :: Double)

resolveGlyph :: Font -> Char -> IO (Int, Ttf, Maybe Int)
resolveGlyph font ch
  | ttfHasGlyph primary ch = pure (0, primary, Just (ttfGlyphId primary ch))
  | otherwise =
      case findHit 1 next of
        Just hit -> pure hit
        Nothing -> do
          faces <- readIORef (fontFallbackFaces font)
          case findHit origin faces of
            Just hit -> pure hit
            Nothing -> openMore faces 0
  where
    primary = fontTtf font
    next = fontNext font
    origin = length next + 1
    findHit _ [] = Nothing
    findHit i (t : ts)
      | ttfHasGlyph t ch = Just (i, t, Just (ttfGlyphId t ch))
      | otherwise = findHit (i + 1) ts
    openMore :: [Ttf] -> Int -> IO (Int, Ttf, Maybe Int)
    openMore faces tried
      | tried >= 32 = pure (0, primary, Nothing)
      | otherwise = do
          paths <- readIORef (fontFallbackPaths font)
          case paths of
            [] -> pure (0, primary, Nothing)
            p : ps -> do
              writeIORef (fontFallbackPaths font) ps
              opened <- openFace p
              case opened of
                Nothing -> openMore faces (tried + 1)
                Just t -> do
                  let hit = ttfHasGlyph t ch
                      keep = length faces < maxFallbackFaces || hit
                      faces' = if keep then faces ++ [t] else faces
                  when keep (writeIORef (fontFallbackFaces font) faces')
                  if hit
                    then pure (origin + length faces, t, Just (ttfGlyphId t ch))
                    else openMore faces' (tried + 1)

openFace :: FilePath -> IO (Maybe Ttf)
openFace path = do
  r <- (Just <$> B.readFile path) `catch` \(_ :: IOException) -> pure Nothing
  pure $ case r of
    Nothing -> Nothing
    Just bs -> case parseTtf bs of
      Left _ -> Nothing
      Right t -> Just t

{-# NOINLINE currentFont #-}
currentFont :: IORef (Maybe Font)
currentFont = unsafePerformIO (newIORef Nothing)

setCurrentFont :: Font -> IO ()
setCurrentFont = writeIORef currentFont . Just

requireFont :: IO Font
requireFont = do
  m <- readIORef currentFont
  case m of
    Just f -> pure f
    Nothing -> fail "HsGUI: font is not loaded"

loadDefaultFont :: IO Font
loadDefaultFont = do
  paths <- candidateFonts
  existing <- filterM' doesFileExist paths
  case existing of
    [] -> fail ("HsGUI: no TrueType font found. Looked in: " ++ show paths)
    p : rest -> loadFirst (p : rest)
  where
    loadFirst [] = fail "HsGUI: fonts were found but none has TrueType outlines"
    loadFirst (p : ps) = do
      r <- (Right <$> readFace p) `catch` \(_ :: IOException) -> pure (Left (userError "font"))
      case r of
        Right ttf -> do
          sibs <- siblingFaces p ttf
          f <- makeFont p ttf ps sibs
          setCurrentFont f
          pure f
        Left _ -> loadFirst ps

-- Other faces with the largest character maps, smallest map first.
-- The loaded file is left out. Seven fullest maps are kept, and the face with
-- the most emoji is added when it is not already among them. At most
-- `maxFallbackFaces` paths are kept, sorted so the fullest face is last.
widestFallbackPaths :: FilePath -> IO [FilePath]
widestFallbackPaths primary = do
  roots <- fontRoots
  files <- concat <$> mapM walkTtf roots
  scored <- mapM score (nubBy samePath files)
  let rows =
        [ FaceScore n e p
        | (p, n, e) <- scored
        , n > 0
        , not (samePath p primary)
        ]
      byCount = sortOn (Down . fsCount) rows
      leaders = take (maxFallbackFaces - 1) byCount
      emojiFirst = sortOn (Down . fsEmoji) (filter (\s -> fsEmoji s > 0) rows)
      picked = case emojiFirst of
        s : _
          | not (any (samePath (fsPath s) . fsPath) leaders) -> leaders ++ [s]
        _ -> take maxFallbackFaces byCount
  pure (map fsPath (sortOn fsCount picked))
  where
    score p = do
      (n, e) <- readCmapStats p
      pure (p, n, e)

data FaceScore = FaceScore
  { fsCount :: !Int
  , fsEmoji :: !Int
  , fsPath :: !FilePath
  }

useWidestFallbacks :: Font -> IO ()
useWidestFallbacks font = do
  paths <- widestFallbackPaths (fontPath font)
  writeIORef (fontFallbackPaths font) paths
  writeIORef (fontFallbackFaces font) []
  writeIORef (fontCache font) Map.empty
  mapM_ (\sib -> writeIORef (fontCache sib) Map.empty) (Map.elems (fontSiblings font))

candidateFonts :: IO [FilePath]
candidateFonts = do
  roots <- fontRoots
  walked <- concat <$> mapM walkTtf roots
  let preferred = filter (preferredName . takeFileName) walked
  pure (namedFonts ++ preferred ++ walked)

fontRoots :: IO [FilePath]
fontRoots = do
  home <- lookupEnv "HOME"
  local <- lookupEnv "LOCALAPPDATA"
  pure $
    [ "C:\\Windows\\Fonts"
    , "/usr/share/fonts"
    , "/usr/local/share/fonts"
    ]
      ++ maybe [] (\h -> [h </> ".local/share/fonts", h </> ".fonts"]) home
      ++ maybe [] (\l -> [l </> "Microsoft/Windows/Fonts"]) local

namedFonts :: [FilePath]
namedFonts =
  [ "C:\\Windows\\Fonts\\segoeui.ttf"
  , "C:\\Windows\\Fonts\\arial.ttf"
  , "C:\\Windows\\Fonts\\tahoma.ttf"
  , "C:\\Windows\\Fonts\\seguisym.ttf"
  , "C:\\Windows\\Fonts\\malgun.ttf"
  , "C:\\Windows\\Fonts\\msgothic.ttc"
  , "C:\\Windows\\Fonts\\msyh.ttc"
  , "C:\\Windows\\Fonts\\YuGothR.ttc"
  , "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
  , "/usr/share/fonts/TTF/DejaVuSans.ttf"
  , "/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf"
  , "/usr/share/fonts/truetype/liberation2/LiberationSans-Regular.ttf"
  , "/usr/share/fonts/truetype/freefont/FreeSans.ttf"
  , "/usr/share/fonts/truetype/noto/NotoSans-Regular.ttf"
  ]

preferredName :: FilePath -> Bool
preferredName name =
  n `elem`
    [ "dejavusans.ttf"
    , "liberationsans-regular.ttf"
    , "freesans.ttf"
    , "notosans-regular.ttf"
    , "segoeui.ttf"
    , "arial.ttf"
    ]
  where
    n = T.unpack (T.toLower (T.pack name))

walkTtf :: FilePath -> IO [FilePath]
walkTtf root = go (0 :: Int) root
  where
    go depth dir
      | depth > 5 = pure []
      | otherwise = do
          existsFile <- doesFileExist dir
          if existsFile
            then pure [dir | isTtf dir]
            else
              (do
                 names <- listDirectory dir
                 concat <$> mapM (\n -> go (depth + 1) (dir </> n)) names
              )
                `catch` \(_ :: IOException) -> pure []

isTtf :: FilePath -> Bool
isTtf p =
  let n = T.toLower (T.pack (takeFileName p))
  in T.isSuffixOf (T.pack ".ttf") n
       || T.isSuffixOf (T.pack ".otf") n
       || T.isSuffixOf (T.pack ".ttc") n

readFace :: FilePath -> IO Ttf
readFace path = do
  bs <- B.readFile path
  case parseTtf bs of
    Left err -> fail ("HsGUI: " ++ path ++ ": " ++ err)
    Right ttf -> pure ttf

-- Other files in the same directory whose family name matches.
siblingFaces :: FilePath -> Ttf -> IO [(FontVariant, Ttf)]
siblingFaces path ttf = case ttfFaceStyle ttf of
  Nothing -> pure []
  Just mine | T.null (faceFamily mine) -> pure []
  Just mine -> do
    let dir = takeDirectory path
    names <- listDirectory dir `catch` \(_ :: IOException) -> pure []
    found <- mapM (inspect dir) names
    loaded <- mapM load (choose (faceFamily mine) (concat found))
    pure (concat loaded)
  where
    inspect dir name = do
      let p = dir </> name
      if not (isTtf name) || samePath p path
        then pure []
        else do
          info <- readFaceStyle p
          pure $ case info of
            Just s -> [(p, s)]
            Nothing -> []
    load (v, p) = do
      r <- (Right <$> readFace p) `catch` \(_ :: IOException) -> pure (Left ())
      pure $ case r of
        Right face -> [(v, face)]
        Left _ -> []

samePath :: FilePath -> FilePath -> Bool
samePath a b = T.toCaseFold (T.pack a) == T.toCaseFold (T.pack b)

familiesSame :: T.Text -> T.Text -> Bool
familiesSame a b =
  let x = stripStyle a
      y = stripStyle b
  in not (T.null x) && x == y

stripStyle :: T.Text -> T.Text
stripStyle t = go (T.toCaseFold (T.strip t))
  where
    go s =
      let next = foldl dropOne s suffixes
      in if next == s then s else go next
    dropOne s suf =
      if T.isSuffixOf suf s then T.stripEnd (T.dropEnd (T.length suf) s) else s
    suffixes =
      map T.pack
        [ " bold italic"
        , " bold oblique"
        , " bold"
        , " italic"
        , " oblique"
        , " regular"
        , " roman"
        ]

choose :: T.Text -> [(FilePath, FaceStyle)] -> [(FontVariant, FilePath)]
choose family infos =
  let rows = [(p, s) | (p, s) <- infos, familiesSame family (faceFamily s)]
      pick v keep target = case filter (\(_, s) -> keep s) rows of
        [] -> []
        xs ->
          let (p, _) = minimumBy (comparing (\(_, s) -> abs (faceWeight s - target))) xs
          in [(v, p)]
  in pick Bold (\s -> not (faceItalic s) && faceWeight s >= 600) 700
       ++ pick Italic (\s -> faceItalic s && faceWeight s < 600) 400
       ++ pick BoldItalic (\s -> faceItalic s && faceWeight s >= 600) 700

filterM' :: (a -> IO Bool) -> [a] -> IO [a]
filterM' _ [] = pure []
filterM' f (x : xs) = do
  ok <- f x
  rest <- filterM' f xs
  pure (if ok then x : rest else rest)
