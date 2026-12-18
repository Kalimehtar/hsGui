module GUI.Widget.TextView
  ( new
  , setText
  , getText
  , getSelection
  , getCaret
  , setCaret
  , setHighlights
  , setColors
  , onCaret
  , onChanged
  , onComplete
  ) where

import Control.Monad (unless, when)
import qualified Data.ByteString as B
import Data.IORef
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import GUI.Dispatch (focusWidget)
import GUI.HostHooks (Clipboard (..), getHostHooks, hookCopy, hookPaste)
import GUI.Style
import GUI.Text.Font (Font, requireFont, variantFont)
import GUI.Text.Layout
  ( TextCaret (..)
  , TextLayout (..)
  , layoutText
  , layoutWords
  , tlCarets
  , tlHeight
  , tlLineHeight
  )
import GUI.Types
import GUI.Widget
import System.IO.Unsafe (unsafePerformIO)

data Piece
  = PText !T.Text
  | PImage !Int !Int !B.ByteString

data Tok
  = TChar !Char
  | TImg !Int !Int !B.ByteString

data PlacedImg = PlacedImg
  { piIndex :: !Int
  , piY :: !Int
  , piW :: !Int
  , piH :: !Int
  , piPx :: !B.ByteString
  }

data DocLayout = DocLayout
  { dlCarets :: ![TextCaret]
  , dlTexts :: ![(Int, T.Text)]
  , dlImages :: ![PlacedImg]
  , dlHeight :: !Int
  , dlLine :: !Int
  }

data Snap = Snap ![Piece] !Int !Int

-- What the held pointer is doing. The thumb remembers where it was grabbed.
data Hold = HoldText | HoldThumb !Int | HoldTrack

data Tv = Tv
  { tvDoc :: !(IORef [Piece])
  , tvCaret :: !(IORef Int)
  , tvAnchor :: !(IORef Int)
  , tvPrefer :: !(IORef (Maybe Int))
  , tvScroll :: !(IORef Int)
  , tvUndo :: !(IORef [Snap])
  -- Keep the caret inside the viewport. The wheel turns this off.
  , tvFollow :: !(IORef Bool)
  -- Sub-pixel remainder of a wheel gesture, in logical pixels.
  , tvPend :: !(IORef Double)
  , tvChanged :: !(IORef [T.Text -> IO ()])
  , tvCaretWatch :: !(IORef [Int -> IO ()])
  -- Background ranges (start, end, color). Not moved by edits.
  , tvHighlights :: !(IORef [(Int, Int, Color)])
  -- Foreground ranges (start, end, color). Not moved by edits.
  , tvColors :: !(IORef [(Int, Int, Color)])
  , tvHold :: !(IORef Hold)
  -- Tab runs these first. True consumes the key; False inserts a tab.
  , tvComplete :: !(IORef [IO Bool])
  }

data Geom = Geom
  { gCarets :: ![TextCaret]
  , gTexts :: ![(Int, T.Text)]
  , gImages :: ![PlacedImg]
  , gLine :: !Int
  , gLeft :: !Int
  , gTop :: !Int
  , gWidth :: !Int
  , gHeight :: !Int
  , gScroll :: !Int
  , gTextH :: !Int
  , gBar :: !Bool
  , gTrackX :: !Int
  , gTrackW :: !Int
  }

new :: T.Text -> IO Widget
new text = do
  tv <-
    Tv
      <$> newIORef (textPiece text)
      <*> newIORef (T.length text)
      <*> newIORef (T.length text)
      <*> newIORef Nothing
      <*> newIORef 0
      <*> newIORef []
      <*> newIORef True
      <*> newIORef 0
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef HoldText
      <*> newIORef []
  w <- newWidget (\self -> textOps self tv) textViewStyle
  setCanFocus w True
  modifyIORef' views ((w, tv) :)
  pure w

setText :: Widget -> T.Text -> IO ()
setText w text = do
  tv <- require w
  old <- currentText tv
  writeIORef (tvDoc tv) (textPiece text)
  let n = T.length text
  modifyIORef' (tvCaret tv) (`clamp` n)
  modifyIORef' (tvAnchor tv) (`clamp` n)
  writeIORef (tvPrefer tv) Nothing
  writeIORef (tvFollow tv) True
  writeIORef (tvUndo tv) []
  writeIORef (tvHighlights tv) []
  writeIORef (tvColors tv) []
  queueDraw w
  i <- readIORef (tvCaret tv)
  watchCaret tv i
  when (old /= text) (notify tv text)

getText :: Widget -> IO T.Text
getText w = currentText =<< require w

getSelection :: Widget -> IO T.Text
getSelection w = do
  tv <- require w
  (lo, hi) <- range tv
  text <- currentText tv
  pure (T.take (hi - lo) (T.drop lo text))

getCaret :: Widget -> IO Int
getCaret w = readIORef . tvCaret =<< require w

setCaret :: Widget -> Int -> IO ()
setCaret w i = do
  tv <- require w
  n <- docLen <$> readIORef (tvDoc tv)
  placeCaret w tv (clamp i n) Nothing

-- Fires with the new caret index after a click, a key, or an edit.
onCaret :: Widget -> (Int -> IO ()) -> IO ()
onCaret w act = addHandler tvCaretWatch w act

-- Asked before a tab character is inserted. True means the key was used.
onComplete :: Widget -> IO Bool -> IO ()
onComplete w act = addHandler tvComplete w act

runComplete :: [IO Bool] -> IO Bool
runComplete [] = pure False
runComplete (act : rest) = do
  used <- act
  if used then pure True else runComplete rest

watchCaret :: Tv -> Int -> IO ()
watchCaret tv i = do
  hs <- readIORef (tvCaretWatch tv)
  mapM_ ($ i) hs

-- Paint each half-open range [start, end) with its own background color.
-- Indices match `setCaret`: an image is one position. A later range is drawn
-- over an earlier one. Typing does not move the ranges. `setText` clears them.
setHighlights :: Widget -> [(Int, Int, Color)] -> IO ()
setHighlights w marks = setMarkList tvHighlights w marks

-- Paint each half-open range [start, end) in its own text color.
-- A later range wins. Typing does not move the ranges. `setText` clears them.
setColors :: Widget -> [(Int, Int, Color)] -> IO ()
setColors w marks = setMarkList tvColors w marks

onChanged :: Widget -> (T.Text -> IO ()) -> IO ()
onChanged w act = addHandler tvChanged w act

setMarkList
  :: (Tv -> IORef [(Int, Int, Color)])
  -> Widget
  -> [(Int, Int, Color)]
  -> IO ()
setMarkList field w marks = do
  tv <- require w
  writeIORef (field tv) marks
  queueDraw w

addHandler :: (Tv -> IORef [a]) -> Widget -> a -> IO ()
addHandler field w act = do
  tv <- require w
  modifyIORef' (field tv) (++ [act])

textOps :: Widget -> Tv -> WidgetOps
textOps w tv = WidgetOps
  { opMeasure = \_ orient _ -> measure w orient
  , opPlace = setAllocation
  , opSnapshot = \_ -> snapshot w tv
  , opEvent = \_ ev -> onEvent w tv ev
  , opPrePress = \_ _ _ -> pure False
  }

measure :: Widget -> Orientation -> IO SizeRequest
measure w orient = do
  st <- getStyle w
  font <- requireFont
  let fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      line = max 1 (tlLineHeight (layoutText face fs (-1) (T.pack "x")))
      extra = outerExtra st orient
      content = if orient == Horizontal then 12 * fs else line
  pure (SizeRequest (content + extra) (content + extra))

snapshot :: Widget -> Tv -> IO RenderNode
snapshot w tv = do
  st0 <- readState w
  caret <- readIORef (tvCaret tv)
  anchor <- readIORef (tvAnchor tv)
  highs <- readIORef (tvHighlights tv)
  colors <- readIORef (tvColors tv)
  full <- currentText tv
  g <- geom w tv
  let cs = gCarets g
      i = clamp caret (endIndex cs)
      lineH = gLine g
      cx = gLeft g
      cy = gTop g
      cw = gWidth g
      lo = min anchor i
      hi = max anchor i
  scroll <- shownScroll tv i g
  st <- pure (stateStyle st0)
  let fs = max 1 (styleFontSize st)
      fg = if stateSensitive st0 then styleFg st else disabledFg
      borderC = focusBorder (stateFocused st0) st
      wrap = if cw > 0 then cw else if gBar g then 0 else -1
      bandH y = rowHeight lineH [piH im | im <- gImages g, piY im == y]
      hiFills =
        concat
          [ fillBands cs cx cy cw bandH col a b
          | (a, b, col) <- highs
          , colorA col /= 0
          ]
      hiMarks =
        concat
          [ strokeImages (gImages g) cx cy col a b
          | (a, b, col) <- highs
          , colorA col /= 0
          ]
      sels = fillBands cs cx cy cw bandH selColor anchor i
      images =
        [ ImageAt cx (cy + piY im) (piW im) (piH im) (piPx im)
        | im <- gImages g
        ]
      marks = strokeImages (gImages g) cx cy accentColor lo hi
      texts =
        if null colors
          then
            [ TextAt cx (cy + y) wrap fs fg text (styleWordWrap st) (styleVariant st)
            | (y, text) <- gTexts g
            ]
          else
            [ TextAt (cx + x) (cy + y) (-1) fs col shown False (styleVariant st)
            | (x, y, start, shown) <- rowRuns (gCarets g) full
            , let col = colorAt colors start fg
            ]
      caretNode =
        [ Fill (Rect (cx + tcX c) (cy + tcTop c) 1 (barH c)) accentColor
        | stateFocused st0
        , stateSensitive st0
        , c <- [caretAt cs i]
        ]
      barH c =
        rowHeight lineH
          [piH im | im <- gImages g, piIndex im == tcIndex c, piY im == tcTop c]
      body =
        Clip
          (Rect cx cy (max 0 cw) (max 0 (gHeight g)))
          (Translate 0 (-scroll)
            (Forest (hiFills ++ sels ++ images ++ hiMarks ++ marks ++ texts ++ caretNode)))
      bar = scrollBar g scroll
      Rect _ _ rw rh = stateAllocation st0
  pure (framed rw rh (styleBg st) (styleBorder st) borderC (body : bar))
  where
    selColor = Color 186 214 251 255

-- One already-wrapped visual row: pen x, top, document index, text without the newline.
rowRuns :: [TextCaret] -> T.Text -> [(Int, Int, Int, T.Text)]
rowRuns carets text = go carets
  where
    go [] = []
    go (c : cs) =
      let rest = dropWhile ((== tcTop c) . tcTop) cs
          end = case rest of
            n : _ -> tcIndex n
            [] -> T.length text
          raw = T.take (max 0 (end - tcIndex c)) (T.drop (tcIndex c) text)
          shown = T.dropWhileEnd (== '\n') raw
      in if T.null shown then go rest else (tcX c, tcTop c, tcIndex c, shown) : go rest

colorAt :: [(Int, Int, Color)] -> Int -> Color -> Color
colorAt colors idx def =
  case [col | (a, b, col) <- colors, a <= idx, idx < b] of
    [] -> def
    cols -> last cols

rowHeight :: Int -> [Int] -> Int
rowHeight lineH hs = case hs of
  h : _ -> max lineH h
  [] -> lineH

fillBands
  :: [TextCaret]
  -> Int
  -> Int
  -> Int
  -> (Int -> Int)
  -> Color
  -> Int
  -> Int
  -> [RenderNode]
fillBands cs cx cy cw bandH col a b =
  [ Fill (Rect (cx + x) (cy + y) bw (bandH y)) col
  | (x, y, bw) <- bands cs a b cw
  ]

strokeImages :: [PlacedImg] -> Int -> Int -> Color -> Int -> Int -> [RenderNode]
strokeImages images cx cy col a b =
  [ Stroke (Rect cx (cy + piY im) (piW im) (piH im)) (edges 2) col
  | im <- images
  , min a b <= piIndex im && piIndex im < max a b
  ]

onEvent :: Widget -> Tv -> Event -> IO Bool
onEvent w tv ev = do
  st <- readState w
  if not (stateSensitive st)
    then pure False
    else case ev of
      EvPaste -> paste w tv >> pure True
      EvCopy -> copySelection w tv >> pure True
      EvUndo -> undoEdit w tv >> pure True
      EvCut -> cutSelection w tv >> pure True
      EvSelectAll -> selectAll w tv >> pure True
      EvPointerButton LeftButton Press x y -> do
        focusWidget w
        g <- geom w tv
        if onTrack g x y
          then pressBar w tv g y
          else do
            writeIORef (tvHold tv) HoldText
            point w tv x y True
        pure True
      EvPointerButton LeftButton Release _ _ -> do
        writeIORef (tvHold tv) HoldText
        pure True
      EvPointerMove x y -> do
        hold <- readIORef (tvHold tv)
        case hold of
          HoldThumb grab -> dragThumb w tv y grab
          HoldTrack -> pure ()
          HoldText -> point w tv x y False
        pure True
      EvKey Press (KeyChar c)
        | c /= ' ' -> insertChar w tv c >> pure True
      EvKey Press KeySpace -> insertChar w tv ' ' >> pure True
      EvKey Press KeyReturn -> insertChar w tv '\n' >> pure True
      EvKey Press KeyTab -> do
        hs <- readIORef (tvComplete tv)
        used <- runComplete hs
        if used then pure True else insertChar w tv '\t' >> pure True
      EvKey Press KeyBackspace -> backspace w tv >> pure True
      EvKey Press KeyDelete -> deleteForward w tv >> pure True
      EvKey Press KeyLeft -> horiz w tv (-1) >> pure True
      EvKey Press KeyRight -> horiz w tv 1 >> pure True
      EvKey Press KeyHome -> lineEdge w tv True >> pure True
      EvKey Press KeyEnd -> lineEdge w tv False >> pure True
      EvKey Press KeyUp -> vertical w tv (-1) >> pure True
      EvKey Press KeyDown -> vertical w tv 1 >> pure True
      EvKey Press KeyPageUp -> page w tv (-1) >> pure True
      EvKey Press KeyPageDown -> page w tv 1 >> pure True
      EvScroll unit amount -> do
        scrollView w tv unit amount
        pure True
      _ -> pure False

paste :: Widget -> Tv -> IO ()
paste w tv = do
  hooks <- getHostHooks
  got <- hookPaste hooks
  case got of
    Nothing -> pure ()
    Just (ClipText t) -> do
      let clean = normalize t
      unless (T.null clean) $
        insertToks w tv (map TChar (T.unpack clean)) (T.length clean)
    Just (ClipImage iw ih px)
      | iw > 0 && ih > 0 && B.length px >= iw * ih * 4 -> insertImage w tv iw ih px
      | otherwise -> pure ()

copySelection :: Widget -> Tv -> IO ()
copySelection _ tv = do
  (lo, hi) <- range tv
  doc <- readIORef (tvDoc tv)
  case clipOf doc lo hi of
    Nothing -> pure ()
    Just clip -> do
      hooks <- getHostHooks
      hookCopy hooks clip

clipOf :: [Piece] -> Int -> Int -> Maybe Clipboard
clipOf doc lo hi
  | hi <= lo = Nothing
  | otherwise =
      let picked = take (hi - lo) (drop lo (tokens doc))
      in case picked of
           [TImg w h px] -> Just (ClipImage w h px)
           _ ->
             let text = T.concat (map tokText picked)
             in if T.null text then Nothing else Just (ClipText text)

tokText :: Tok -> T.Text
tokText (TChar c) = T.singleton c
tokText (TImg _ _ _) = T.singleton '\xFFFC'

cutSelection :: Widget -> Tv -> IO ()
cutSelection w tv = do
  (lo, hi) <- range tv
  when (lo /= hi) $ do
    copySelection w tv
    deleteBetween w tv lo hi

selectAll :: Widget -> Tv -> IO ()
selectAll w tv = do
  n <- docLen <$> readIORef (tvDoc tv)
  writeIORef (tvAnchor tv) 0
  writeIORef (tvCaret tv) n
  watchCaret tv n
  g <- geom w tv
  followCaret w tv n g

undoEdit :: Widget -> Tv -> IO ()
undoEdit w tv = do
  xs <- readIORef (tvUndo tv)
  case xs of
    [] -> pure ()
    Snap doc i a : rest -> do
      old <- currentText tv
      writeIORef (tvUndo tv) rest
      writeIORef (tvDoc tv) doc
      writeIORef (tvCaret tv) i
      watchCaret tv i
      writeIORef (tvAnchor tv) a
      writeIORef (tvPrefer tv) Nothing
      g <- geom w tv
      followCaret w tv i g
      let now = docText doc
      when (old /= now) (notify tv now)

insertChar :: Widget -> Tv -> Char -> IO ()
insertChar w tv ch = insertToks w tv [TChar ch] 1

insertToks :: Widget -> Tv -> [Tok] -> Int -> IO ()
insertToks w tv toks n = do
  doc <- readIORef (tvDoc tv)
  (lo, hi) <- range tv
  commit w tv (splice doc lo hi toks) (lo + n)

insertImage :: Widget -> Tv -> Int -> Int -> B.ByteString -> IO ()
insertImage w tv iw ih px = do
  doc <- readIORef (tvDoc tv)
  (lo, hi) <- range tv
  let (next, ni) = spliceImage doc lo hi iw ih px
  commit w tv next ni

backspace :: Widget -> Tv -> IO ()
backspace w tv = do
  (lo, hi) <- range tv
  if lo /= hi
    then deleteBetween w tv lo hi
    else when (lo > 0) (deleteBetween w tv (lo - 1) lo)

deleteForward :: Widget -> Tv -> IO ()
deleteForward w tv = do
  doc <- readIORef (tvDoc tv)
  (lo, hi) <- range tv
  let n = docLen doc
  if lo /= hi
    then deleteBetween w tv lo hi
    else when (lo < n) (deleteBetween w tv lo (lo + 1))

deleteBetween :: Widget -> Tv -> Int -> Int -> IO ()
deleteBetween w tv lo hi
  | hi <= lo = pure ()
  | otherwise = do
      doc <- readIORef (tvDoc tv)
      commit w tv (splice doc lo hi []) lo

horiz :: Widget -> Tv -> Int -> IO ()
horiz w tv d = do
  g <- geom w tv
  (lo, hi) <- range tv
  i <- readIORef (tvCaret tv)
  let dest
        | d < 0 && lo /= hi = lo
        | d > 0 && lo /= hi = hi
        | otherwise = clamp (i + d) (endIndex (gCarets g))
  placeCaret w tv dest Nothing

lineEdge :: Widget -> Tv -> Bool -> IO ()
lineEdge w tv toStart = do
  g <- geom w tv
  i <- readIORef (tvCaret tv)
  let c = caretAt (gCarets g) i
      on = filter (\t -> tcLine t == tcLine c) (gCarets g)
      dest = case on of
        [] -> i
        c0 : rest -> tcIndex (if toStart then c0 else lineLast (c0 : rest))
  placeCaret w tv dest Nothing

vertical :: Widget -> Tv -> Int -> IO ()
vertical w tv dir = do
  g <- geom w tv
  i <- readIORef (tvCaret tv)
  pref <- readIORef (tvPrefer tv)
  let c = caretAt (gCarets g) i
      px = fromMaybe (tcX c) pref
      on = filter (\t -> tcLine t == tcLine c + dir) (gCarets g)
      dest = if null on then i else tcIndex (closest px on)
  placeCaret w tv dest (Just px)

-- One view, keeping the caret on the same screen row. At either end of the
-- text the caret moves to the first or last line.
page :: Widget -> Tv -> Int -> IO ()
page w tv dir = do
  g <- geom w tv
  i <- readIORef (tvCaret tv)
  pref <- readIORef (tvPrefer tv)
  let cs = gCarets g
      c = caretAt cs i
      px = fromMaybe (tcX c) pref
      (view, limit) = scrollLimit g
      line = max 1 (gLine g)
      step = pageStep g
      screen = tcTop c - gScroll g
      row
        | screen >= 0 && screen + line <= view = screen
        | dir < 0 = max 0 (view - line)
        | otherwise = 0
      destLine = lineAt cs (tcTop c + dir * step)
      on = filter (\t -> tcLine t == destLine) cs
      dest = if null on then i else tcIndex (closest px on)
      destTop = tcTop (caretAt cs dest)
      scrolled = min limit (max 0 (destTop - row))
  writeIORef (tvScroll tv) scrolled
  placeCaret w tv dest (Just px)

-- The wheel moves the view and leaves the caret where it is.
scrollView :: Widget -> Tv -> ScrollUnit -> Int -> IO ()
scrollView w tv unit amount = do
  g <- geom w tv
  pend <- readIORef (tvPend tv)
  let line = max 1 (gLine g)
      exact = case unit of
        ScrollPixels -> fromIntegral amount :: Double
        ScrollLines -> fromIntegral amount * fromIntegral line / 120
        ScrollPages -> fromIntegral amount * fromIntegral (pageStep g) / 120
      total = pend + exact
      px = truncate total :: Int
  writeIORef (tvPend tv) (total - fromIntegral px)
  when (px /= 0) (scrollBy w tv px)

scrollBy :: Widget -> Tv -> Int -> IO ()
scrollBy w tv dy = do
  g <- geom w tv
  old <- readIORef (tvScroll tv)
  moveScroll w tv (clampToView g (old + dy))

point :: Widget -> Tv -> Int -> Int -> Bool -> IO ()
point w tv x y moveAnchor = do
  g <- geom w tv
  let lx = x - gLeft g
      ly = y - gTop g + gScroll g
      i = case imageHit (gImages g) ly of
        Just n -> n
        Nothing -> hit (gCarets g) (gLine g) lx ly
  writeIORef (tvCaret tv) i
  watchCaret tv i
  when moveAnchor (writeIORef (tvAnchor tv) i)
  writeIORef (tvPrefer tv) Nothing
  followCaret w tv i g

placeCaret :: Widget -> Tv -> Int -> Maybe Int -> IO ()
placeCaret w tv i pref = do
  writeIORef (tvCaret tv) i
  watchCaret tv i
  writeIORef (tvAnchor tv) i
  writeIORef (tvPrefer tv) pref
  g <- geom w tv
  followCaret w tv i g

commit :: Widget -> Tv -> [Piece] -> Int -> IO ()
commit w tv doc ni = do
  prev <- readIORef (tvDoc tv)
  caret <- readIORef (tvCaret tv)
  anchor <- readIORef (tvAnchor tv)
  modifyIORef' (tvUndo tv) (\xs -> take 100 (Snap prev caret anchor : xs))
  let old = docText prev
  writeIORef (tvDoc tv) doc
  writeIORef (tvCaret tv) ni
  watchCaret tv ni
  writeIORef (tvAnchor tv) ni
  writeIORef (tvPrefer tv) Nothing
  g <- geom w tv
  followCaret w tv ni g
  let now = docText doc
  when (old /= now) (notify tv now)

range :: Tv -> IO (Int, Int)
range tv = do
  a <- readIORef (tvAnchor tv)
  i <- readIORef (tvCaret tv)
  pure (min a i, max a i)

placeText :: Style -> Font -> Int -> Int -> T.Text -> TextLayout
placeText st font fs wrap text
  | styleWordWrap st = layoutWords font fs wrap text
  | otherwise = layoutText font fs wrap text

geom :: Widget -> Tv -> IO Geom
geom w tv = do
  doc <- readIORef (tvDoc tv)
  font <- requireFont
  st <- getStyle w
  Rect _ _ rw rh <- getAllocation w
  scroll <- readIORef (tvScroll tv)
  let face = variantFont font (styleVariant st)
      fs = max 1 (styleFontSize st)
      Rect cx cy cw ch = contentRect st rw rh
      placed wrap = layoutDoc st face fs wrap doc
      fullWrap = if cw > 0 then cw else -1
      full = placed fullWrap
      fullH = contentHeight full
      showBar = fullH > ch && ch > 0 && cw > barW
      textW = max 0 (cw - barW - barGap)
      lay = if showBar then placed textW else full
      cs0 = dlCarets lay
      cs = if null cs0 then [TextCaret 0 0 0 0] else cs0
      lineH = max 1 (dlLine lay)
  pure
    Geom
      { gCarets = cs
      , gTexts = dlTexts lay
      , gImages = dlImages lay
      , gLine = lineH
      , gLeft = cx
      , gTop = cy
      , gWidth = if showBar then textW else cw
      , gHeight = ch
      , gScroll = scroll
      , gTextH = contentHeight lay
      , gBar = showBar
      , gTrackX = cx + cw - barW
      , gTrackW = barW
      }

-- Width of the vertical bar, and the gap that keeps text off it.
barW :: Int
barW = 10

barGap :: Int
barGap = 2

thumbMin :: Int
thumbMin = 16

contentHeight :: DocLayout -> Int
contentHeight lay = max (max 1 (dlLine lay)) (dlHeight lay)

-- Thumb height and how far it can travel inside the track.
-- Visible height, and the largest scroll that still shows the end.
scrollLimit :: Geom -> (Int, Int)
scrollLimit g =
  let view = max 1 (gHeight g)
  in (view, max 0 (gTextH g - view))

clampToView :: Geom -> Int -> Int
clampToView g n =
  let (_, limit) = scrollLimit g
  in min limit (max 0 n)

pageStep :: Geom -> Int
pageStep g =
  let line = max 1 (gLine g)
      (view, _) = scrollLimit g
  in max line (view - line)

-- Scroll the user asked for. The caret stays where it is.
moveScroll :: Widget -> Tv -> Int -> IO ()
moveScroll w tv scroll = do
  old <- readIORef (tvScroll tv)
  when (scroll /= old) $ do
    writeIORef (tvFollow tv) False
    writeIORef (tvScroll tv) scroll
    queueDraw w

-- Keep the caret inside the viewport and redraw.
followCaret :: Widget -> Tv -> Int -> Geom -> IO ()
followCaret w tv i g = do
  writeIORef (tvFollow tv) True
  _ <- reveal tv i g
  queueDraw w

thumbSpan :: Geom -> (Int, Int)
thumbSpan g =
  let (view, _) = scrollLimit g
      total = max view (gTextH g)
      h = min view (max thumbMin (view * view `div` total))
      travel = max 0 (view - h)
  in (h, travel)

thumbTop :: Geom -> Int -> Int
thumbTop g scroll =
  let (_, travel) = thumbSpan g
      (_, limit) = scrollLimit g
      rel
        | limit <= 0 || travel == 0 = 0
        | scroll >= limit = travel
        | otherwise = min travel (scroll * travel `div` limit)
  in gTop g + rel

scrollBar :: Geom -> Int -> [RenderNode]
scrollBar g scroll
  | not (gBar g) = []
  | otherwise =
      let (h, _) = thumbSpan g
          ty = thumbTop g scroll
          inset = 1
      in [ Fill (Rect (gTrackX g) (gTop g) (gTrackW g) (gHeight g)) (Color 226 224 222 255)
         , Fill
            (Rect (gTrackX g + inset) ty (max 1 (gTrackW g - 2 * inset)) h)
            (Color 150 146 142 255)
         ]

onTrack :: Geom -> Int -> Int -> Bool
onTrack g x y =
  gBar g
    && x >= gTrackX g
    && x < gTrackX g + gTrackW g
    && y >= gTop g
    && y < gTop g + gHeight g

pressBar :: Widget -> Tv -> Geom -> Int -> IO ()
pressBar w tv g y = do
  let ty = thumbTop g (gScroll g)
      (th, _) = thumbSpan g
  if y >= ty && y < ty + th
    then writeIORef (tvHold tv) (HoldThumb (y - ty))
    else do
      writeIORef (tvHold tv) HoldTrack
      let dir = if y < ty then -1 else 1
      scrollBy w tv (dir * pageStep g)

dragThumb :: Widget -> Tv -> Int -> Int -> IO ()
dragThumb w tv y grab = do
  g <- geom w tv
  let (_, travel) = thumbSpan g
      top = min (gTop g + travel) (max (gTop g) (y - grab))
      rel = top - gTop g
      (_, limit) = scrollLimit g
      scroll = if travel == 0 then 0 else rel * limit `div` travel
  moveScroll w tv scroll

-- An image is its own line. A newline already stored before it keeps a caret
-- at the end of the previous line; the image caret is the one the newline opened.
layoutDoc :: Style -> Font -> Int -> Int -> [Piece] -> DocLayout
layoutDoc st font fs wrap pieces
  | fs <= 0 = DocLayout [TextCaret 0 0 0 0] [] [] 0 1
  | null pieces = DocLayout [TextCaret 0 0 0 0] [] [] 0 lineH
  | otherwise =
      let (cs, ts, is, y, line, idx, imgEnd) = walk pieces 0 0 0
          cs' = if imgEnd then cs ++ [TextCaret idx 0 y line] else cs
          height = if imgEnd then y + lineH else y
      in DocLayout cs' ts is height lineH
  where
    lineH = max 1 (tlLineHeight (layoutText font fs (-1) (T.pack "x")))
    walk [] idx line y = ([], [], [], y, line, idx, False)
    walk (PText t : rest) idx line y
      | T.null t = walk rest idx line y
      | otherwise =
          let lay = placeText st font fs wrap t
              raw = tlCarets lay
              shift c =
                TextCaret (tcIndex c + idx) (tcX c) (tcTop c + y) (tcLine c + line)
              cs = map shift raw
              textH = tlHeight lay
              lastL = foldl (\m c -> max m (tcLine c)) 0 raw
              used = if null raw then 0 else lastL + 1
              idx' = idx + T.length t
              endsNl = case T.unsnoc t of
                Just (_, '\n') -> True
                _ -> False
          in case rest of
               PImage w h px : rest' ->
                 let ih = max 1 h
                     iw = max 1 w
                     imgY = if endsNl && textH >= lineH then y + textH - lineH else y + textH
                     im = PlacedImg idx' imgY iw ih px
                     (cs2, ts2, is2, y2, line2, idx2, imgEnd) =
                       walk rest' (idx' + 1) (line + used) (imgY + ih)
                 in (cs ++ cs2, (y, t) : ts2, im : is2, y2, line2, idx2, imgEnd || null rest')
               _ ->
                 let (cs2, ts2, is2, y2, line2, idx2, imgEnd) =
                       walk rest idx' (line + used) (y + textH)
                 in (cs ++ cs2, (y, t) : ts2, is2, y2, line2, idx2, imgEnd)
    walk (PImage w h px : rest) idx line y =
      let ih = max 1 h
          iw = max 1 w
          c = TextCaret idx 0 y line
          im = PlacedImg idx y iw ih px
          (cs, ts, is, y2, line2, idx2, imgEnd) =
            walk rest (idx + 1) (line + 1) (y + ih)
      in (c : cs, ts, im : is, y2, line2, idx2, imgEnd || null rest)

shownScroll :: Tv -> Int -> Geom -> IO Int
shownScroll tv i g = do
  follow <- readIORef (tvFollow tv)
  if follow then reveal tv i g else clampScroll tv g

clampScroll :: Tv -> Geom -> IO Int
clampScroll tv g = do
  old <- readIORef (tvScroll tv)
  let scroll = clampToView g old
  writeIORef (tvScroll tv) scroll
  pure scroll

reveal :: Tv -> Int -> Geom -> IO Int
reveal tv i g = do
  old <- readIORef (tvScroll tv)
  let c = caretAt (gCarets g) i
      top = tcTop c
      bot = top + gLine g
      (view, _) = scrollLimit g
      stepped
        | top < old = top
        | bot > old + view = bot - view
        | otherwise = old
      scroll = clampToView g stepped
  writeIORef (tvScroll tv) scroll
  pure scroll

notify :: Tv -> T.Text -> IO ()
notify tv text = do
  hs <- readIORef (tvChanged tv)
  mapM_ ($ text) hs

currentText :: Tv -> IO T.Text
currentText tv = docText <$> readIORef (tvDoc tv)

textPiece :: T.Text -> [Piece]
textPiece t
  | T.null t = []
  | otherwise = [PText t]

docText :: [Piece] -> T.Text
docText = T.concat . map pieceText

pieceText :: Piece -> T.Text
pieceText (PText t) = t
pieceText (PImage _ _ _) = T.singleton '\xFFFC'

docLen :: [Piece] -> Int
docLen = sum . map plen
  where
    plen (PText t) = T.length t
    plen (PImage _ _ _) = 1

normalize :: T.Text -> T.Text
normalize t = T.filter (/= '\0') (T.replace "\r" "\n" (T.replace "\r\n" "\n" t))

splice :: [Piece] -> Int -> Int -> [Tok] -> [Piece]
splice doc lo hi ins =
  let ts = tokens doc
      (pre, mid) = splitAt (max 0 lo) ts
      post = drop (max 0 (hi - lo)) mid
  in packTokens (pre ++ ins ++ post)

spliceImage :: [Piece] -> Int -> Int -> Int -> Int -> B.ByteString -> ([Piece], Int)
spliceImage doc lo hi iw ih px =
  let ts = tokens doc
      (pre, mid) = splitAt (max 0 lo) ts
      post = drop (max 0 (hi - lo)) mid
      needBreak = case pre of
        [] -> False
        _ -> case lastTok pre of
          TChar '\n' -> False
          _ -> True
      br = [TChar '\n' | needBreak]
      ins = br ++ [TImg iw ih px]
  in (packTokens (pre ++ ins ++ post), lo + length ins)

lastTok :: [Tok] -> Tok
lastTok (t : ts) = foldl (\_ n -> n) t ts
lastTok [] = TChar '\0'

tokens :: [Piece] -> [Tok]
tokens = concatMap pieceToks

pieceToks :: Piece -> [Tok]
pieceToks (PText t) = map TChar (T.unpack t)
pieceToks (PImage w h p) = [TImg w h p]

packTokens :: [Tok] -> [Piece]
packTokens = go
  where
    go [] = []
    go (TImg w h p : xs) = PImage w h p : go xs
    go xs =
      let (cs, rest) = takeChars xs
      in PText (T.pack cs) : go rest
    takeChars (TChar c : xs) =
      let (cs, rest) = takeChars xs
      in (c : cs, rest)
    takeChars xs = ([], xs)

lineAt :: [TextCaret] -> Int -> Int
lineAt [] _ = 0
lineAt (c0 : cs) y
  | y < tcTop c0 = tcLine c0
  | otherwise = go c0 cs
  where
    go cur [] = tcLine cur
    go cur (d : ds)
      | tcTop d <= y = go d ds
      | otherwise = tcLine cur

imageHit :: [PlacedImg] -> Int -> Maybe Int
imageHit [] _ = Nothing
imageHit (im : rest) y
  | y >= piY im && y < piY im + piH im = Just (piIndex im)
  | otherwise = imageHit rest y

hit :: [TextCaret] -> Int -> Int -> Int -> Int
hit cs lineH x y
  | null cs = 0
  | otherwise =
      let ln = case dropWhile (\c -> tcTop c + lineH <= y) cs of
            [] -> tcLine (lineLast cs)
            c : _ -> tcLine c
          on = filter (\c -> tcLine c == ln) cs
      in tcIndex (closest x on)

closest :: Int -> [TextCaret] -> TextCaret
closest x (c : cs) = foldl pick c cs
  where
    pick best d = if abs (tcX d - x) < abs (tcX best - x) then d else best
closest _ [] = TextCaret 0 0 0 0

caretAt :: [TextCaret] -> Int -> TextCaret
caretAt cs i = case [c | c <- cs, tcIndex c == i] of
  c : _ -> c
  [] -> case cs of
    [] -> TextCaret 0 0 0 0
    _ -> lineLast cs

endIndex :: [TextCaret] -> Int
endIndex cs = tcIndex (lineLast cs)

lineLast :: [TextCaret] -> TextCaret
lineLast (c : cs) = foldl (\_ d -> d) c cs
lineLast [] = TextCaret 0 0 0 0

bands :: [TextCaret] -> Int -> Int -> Int -> [(Int, Int, Int)]
bands cs a b width
  | lo == hi = []
  | otherwise = concatMap (band lo hi) (groupLines cs)
  where
    lo = min a b
    hi = max a b
    band _ _ [] = []
    band lo' hi' (c0 : rest) =
      let lineCs = c0 : rest
          lineLo = tcIndex c0
          lineHi = tcIndex (lineLast lineCs)
      in if hi' <= lineLo || lo' > lineHi
           then []
           else
             let x0 = tcX (onLine (max lo' lineLo) lineCs)
                 x1 =
                   if hi' > lineHi
                     then max width (tcX (lineLast lineCs))
                     else tcX (onLine (min hi' lineHi) lineCs)
                 rw = x1 - x0
             in [(x0, tcTop c0, rw) | rw > 0]
    onLine i lineCs = case [c | c <- lineCs, tcIndex c == i] of
      c : _ -> c
      [] -> lineLast lineCs

groupLines :: [TextCaret] -> [[TextCaret]]
groupLines [] = []
groupLines (c : cs) = go [c] cs
  where
    go cur [] = [reverse cur]
    go (c0 : cur) (d : ds)
      | tcLine d == tcLine c0 = go (d : c0 : cur) ds
      | otherwise = reverse (c0 : cur) : go [d] ds
    go [] _ = []

clamp :: Int -> Int -> Int
clamp i n = max 0 (min i n)

{-# NOINLINE views #-}
views :: IORef [(Widget, Tv)]
views = unsafePerformIO (newIORef [])

require :: Widget -> IO Tv
require w = requireWidget views "HsGUI: not a text view" w
