module GUI.Text.Layout
  ( PlacedGlyph (..)
  , TextCaret (..)
  , TextLayout (..)
  , layoutText
  , layoutWords
  , minTextWidth
  ) where

import Data.Char (isSpace)
import qualified Data.Text as T
import GUI.Text.Font (Font, fontGlyph, fontTtf)
import GUI.Text.Ttf

data PlacedGlyph = PlacedGlyph
  { pgChar :: !Char
  , pgPenX :: !Int
  , pgBaseline :: !Int
  }
  deriving (Eq, Show)

-- Caret before character `tcIndex`. The last one sits after the text.
data TextCaret = TextCaret
  { tcIndex :: !Int
  , tcX :: !Int
  , tcTop :: !Int
  , tcLine :: !Int
  }
  deriving (Eq, Show)

data TextLayout = TextLayout
  { tlWidth :: !Int
  , tlHeight :: !Int
  , tlLineHeight :: !Int
  , tlGlyphs :: ![PlacedGlyph]
  , tlCarets :: ![TextCaret]
  }
  deriving (Eq, Show)

layoutText :: Font -> Int -> Int -> T.Text -> TextLayout
layoutText = layout False

-- Like `layoutText`, but a word that does not fit moves to the next line.
-- A word wider than the line still breaks by characters.
layoutWords :: Font -> Int -> Int -> T.Text -> TextLayout
layoutWords = layout True

layout :: Bool -> Font -> Int -> Int -> T.Text -> TextLayout
layout wordWrap font size maxW text
  | size <= 0 = TextLayout 0 0 0 [] []
  | otherwise =
      let (gs, cs, width, y) = walk (T.unpack text) 0 0 0 0 Nothing 0 [] [] Nothing
          height = if T.null text then 0 else y + lineH
      in TextLayout width height lineH (reverse gs) (reverse cs)
  where
    ttf = fontTtf font
    pxFace face v =
      round
        ( fromIntegral v * fromIntegral size
            / fromIntegral (max 1 (ttfUnitsPerEm face)) :: Double
        )
    px = pxFace ttf
    lineH = max 1 (px (ttfAscent ttf - ttfDescent ttf + ttfLineGap ttf))
    asc = px (ttfAscent ttf)
    -- Eight spaces. The tab glyph itself is .notdef in common UI fonts.
    spaceAdv = max 1 (px (ttfAdvance ttf (ttfGlyphId ttf ' ')))
    tabW = 8 * spaceAdv
    walk [] x y line idx _prev width gs cs _ =
      (gs, TextCaret idx x y line : cs, width, y)
    walk (c : rest) x y line idx prev width gs cs brk
      | c == '\n' =
          walk
            rest
            0
            (y + lineH)
            (line + 1)
            (idx + 1)
            Nothing
            width
            gs
            (TextCaret idx x y line : cs)
            Nothing
      | c == '\t' =
          let stop = ((x `div` tabW) + 1) * tabW
              width' = max width stop
              cs' = TextCaret idx x y line : cs
              brk'
                | wordWrap =
                    Just
                      Break
                        { bRest = rest
                        , bY = y
                        , bIdx = idx + 1
                        , bWidth = width'
                        , bGs = gs
                        , bCs = cs'
                        }
                | otherwise = brk
          in width' `seq` walk rest stop y line (idx + 1) Nothing width' gs cs' brk'
      | wraps =
          case brk of
            Just b | wordWrap && bY b == y ->
              walk
                (bRest b)
                0
                (y + lineH)
                (line + 1)
                (bIdx b)
                Nothing
                (bWidth b)
                (bGs b)
                (bCs b)
                Nothing
            _ ->
              walk (c : rest) 0 (y + lineH) (line + 1) idx Nothing width gs cs Nothing
      | otherwise =
          let width' = max width nextX
              gs' = PlacedGlyph c x' (y + asc) : gs
              cs' = TextCaret idx x' y line : cs
              brk'
                | wordWrap && isSpace c =
                    Just
                      Break
                        { bRest = rest
                        , bY = y
                        , bIdx = idx + 1
                        , bWidth = width'
                        , bGs = gs'
                        , bCs = cs'
                        }
                | otherwise = brk
          in width' `seq` walk rest nextX y line (idx + 1) placed width' gs' cs' brk'
      where
        (faceI, face, mgid) = fontGlyph font c
        adv = case mgid of
          Just gid -> pxFace face (ttfAdvance face gid)
          Nothing -> px (ttfAdvance ttf 0)
        kern = case (prev, mgid) of
          (Just (prevI, prevG), Just gid) | prevI == faceI ->
            pxFace face (ttfKern face prevG gid)
          _ -> 0
        placed = case mgid of
          Just gid -> Just (faceI, gid)
          Nothing -> Nothing
        x' = x + kern
        nextX = x' + adv
        wraps = maxW >= 0 && x > 0 && not (isSpace c) && nextX > maxW

data Break = Break
  { bRest :: [Char]
  , bY :: !Int
  , bIdx :: !Int
  , bWidth :: !Int
  , bGs :: [PlacedGlyph]
  , bCs :: [TextCaret]
  }

-- Widest unbreakable word. Used as the label's minimum width.
minTextWidth :: Font -> Int -> T.Text -> Int
minTextWidth font size text
  | size <= 0 || T.null text = 0
  | otherwise =
      let chunks = T.split (\c -> c == ' ' || c == '\n' || c == '\t') text
          widths = [tlWidth (layoutText font size (-1) w) | w <- chunks, not (T.null w)]
      in maximum (0 : widths)
