module GUI.Widget.Table
  ( Column (..)
  , new
  , setColumns
  , setRows
  , getRows
  , appendRow
  , getCell
  , setCell
  , setChooser
  , onEdited
  ) where

import Control.Monad (when)
import Data.IORef
import qualified Data.Text as T
import GUI.Dispatch (focusWidget)
import GUI.Style
import GUI.Types
import GUI.Widget
import qualified GUI.Widget.Entry as Entry
import System.IO.Unsafe (unsafePerformIO)

-- One column. `columnEditable` allows typing in the cell.
-- `columnChoose` draws a "..." button. The function receives the row and
-- shows a form. The form's `onAccept` handler receives the chosen text.
data Column = Column
  { columnTitle :: !T.Text
  , columnEditable :: !Bool
  , columnChoose :: !(Maybe (Int -> IO ()))
  }

data Hold = HoldNone | HoldThumb !Int | HoldTrack

data Arm = ArmNone | ArmCell !Int !Int !Bool

data Hit = HitBar | HitCell !Int !Int !Bool

data Tb = Tb
  { tbCols :: !(IORef [Column])
  , tbRows :: !(IORef [[T.Text]])
  , tbSel :: !(IORef (Maybe (Int, Int)))
  , tbEdit :: !(IORef (Maybe (Int, Int)))
  , tbScroll :: !(IORef Int)
  , tbPend :: !(IORef Double)
  , tbHold :: !(IORef Hold)
  , tbArm :: !(IORef Arm)
  , tbEdited :: !(IORef [Int -> Int -> T.Text -> IO ()])
  , tbEntry :: !Widget
  }

data Geom = Geom
  { gX :: !Int
  , gY :: !Int
  , gW :: !Int
  , gH :: !Int
  , gHead :: !Int
  , gRow :: !Int
  , gFs :: !Int
  , gScroll :: !Int
  , gContent :: !Int
  , gCols :: !Int
  , gRows :: !Int
  , gBar :: !Bool
  , gTrackX :: !Int
  }

new :: IO Widget
new = do
  entry <- Entry.new T.empty
  setVisible entry False
  tb <-
    Tb
      <$> newIORef []
      <*> newIORef []
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef 0
      <*> newIORef 0
      <*> newIORef HoldNone
      <*> newIORef ArmNone
      <*> newIORef []
      <*> pure entry
  w <- newWidget (\self -> tableOps self tb) tableStyle
  addChild w entry
  setCanFocus w True
  Entry.onActivate entry (commitEdit w tb)
  Entry.onComplete entry (editNext w tb)
  Entry.onCancel entry (cancelEdit w tb)
  modifyIORef' tables ((w, tb) :)
  pure w

setColumns :: Widget -> [Column] -> IO ()
setColumns w cols = do
  tb <- require w
  rows <- readIORef (tbRows tb)
  writeIORef (tbCols tb) cols
  writeIORef (tbRows tb) (map (fit (length cols)) rows)
  dropEdit tb cols
  dropSel tb (length rows) (length cols)
  queueDraw w

setRows :: Widget -> [[T.Text]] -> IO ()
setRows w rows = do
  tb <- require w
  cols <- readIORef (tbCols tb)
  writeIORef (tbRows tb) (map (fit (length cols)) rows)
  writeIORef (tbSel tb) Nothing
  writeIORef (tbScroll tb) 0
  cancelEdit w tb
  queueDraw w

getRows :: Widget -> IO [[T.Text]]
getRows w = do
  tb <- require w
  readIORef (tbRows tb)

appendRow :: Widget -> [T.Text] -> IO Int
appendRow w cells = do
  tb <- require w
  cols <- readIORef (tbCols tb)
  rows <- readIORef (tbRows tb)
  let i = length rows
  writeIORef (tbRows tb) (rows ++ [fit (length cols) cells])
  queueDraw w
  pure i

getCell :: Widget -> Int -> Int -> IO T.Text
getCell w r c = do
  tb <- require w
  rows <- readIORef (tbRows tb)
  pure (cellAt rows r c)

setCell :: Widget -> Int -> Int -> T.Text -> IO ()
setCell w r c t = do
  tb <- require w
  rows <- readIORef (tbRows tb)
  cols <- readIORef (tbCols tb)
  when (r >= 0 && c >= 0 && r < length rows && c < length cols) $ do
    writeIORef (tbRows tb) (updateAt r (putCell c t) rows)
    syncEdit tb r c t
    queueDraw w

-- Replace the choice function of one column. `Nothing` removes the button.
-- The function receives the row and opens a form. That form's accept handler
-- is what runs when a value is chosen.
setChooser :: Widget -> Int -> Maybe (Int -> IO ()) -> IO ()
setChooser w i choose = do
  tb <- require w
  cols <- readIORef (tbCols tb)
  writeIORef (tbCols tb) (updateAt i (\col -> col { columnChoose = choose }) cols)
  queueDraw w

-- Row, column, and the text that was stored. Runs after a committed edit.
onEdited :: Widget -> (Int -> Int -> T.Text -> IO ()) -> IO ()
onEdited w act = do
  tb <- require w
  modifyIORef' (tbEdited tb) (++ [act])

tableOps :: Widget -> Tb -> WidgetOps
tableOps _ tb = WidgetOps
  { opMeasure = \w orient _ -> measure w tb orient
  , opPlace = \w rect -> do
      setAllocation w rect
      placeEntry w tb
  , opSnapshot = \w -> snapshot w tb
  , opEvent = \w ev -> onEvent w tb ev
  , opPrePress = \_ _ _ -> pure False
  }

tableStyle :: Style
tableStyle = defaultStyle
  { stylePadding = Edges 4 4 4 4
  , styleBorder = edges 1
  , styleBorderColor = Color 190 185 180 255
  , styleBg = Color 255 255 255 255
  , styleFg = Color 46 52 54 255
  , styleFontSize = 15
  }

headerBg :: Color
headerBg = Color 235 233 231 255

gridColor :: Color
gridColor = Color 210 205 200 255

selColor :: Color
selColor = Color 186 214 251 255

idleSel :: Color
idleSel = Color 220 218 216 255

buttonSide :: Int
buttonSide = 20

barW :: Int
barW = 10

barGap :: Int
barGap = 2

thumbMin :: Int
thumbMin = 16

chooseMark :: T.Text
chooseMark = "..."

measure :: Widget -> Tb -> Orientation -> IO SizeRequest
measure w tb orient = do
  st <- getStyle w
  cols <- readIORef (tbCols tb)
  rows <- readIORef (tbRows tb)
  let extra = outerExtra st orient
      row = max 1 (styleFontSize st) + 8
      nCols = max 1 (length cols)
      nRows = max 4 (min 8 (length rows))
  pure $
    if orient == Horizontal
      then SizeRequest (96 + extra) (nCols * 120 + extra)
      else SizeRequest (row * 2 + extra) (row * (1 + nRows) + extra)

placeEntry :: Widget -> Tb -> IO ()
placeEntry w tb = do
  med <- readIORef (tbEdit tb)
  case med of
    Nothing -> widgetPlace (tbEntry tb) (Rect 0 0 0 0)
    Just (r, c) -> do
      g <- geom w tb
      cols <- readIORef (tbCols tb)
      let body = Rect (gX g) (gY g) (gW g) (gH g)
          box = clipRect (editRect g cols r c) body
      widgetPlace (tbEntry tb) box

snapshot :: Widget -> Tb -> IO RenderNode
snapshot w tb = do
  g <- geom w tb
  cols <- readIORef (tbCols tb)
  rows <- readIORef (tbRows tb)
  sel <- readIORef (tbSel tb)
  edit <- readIORef (tbEdit tb)
  st <- getStyle w
  focused <- stateFocused <$> readState w
  entryFocus <- stateFocused <$> readState (tbEntry tb)
  let mark = if focused || entryFocus then selColor else idleSel
      fg = styleFg st
      grid =
        Clip
          (Rect (gX g) (gY g - gHead g) (max 0 (gW g)) (gHead g + gH g))
          (Forest
            ( headerNodes g cols fg (styleVariant st)
                ++ bodyNodes g cols rows sel edit mark fg (styleVariant st)
                ++ vlines g
            ))
      bar = scrollBar g (gScroll g)
  paintChrome (grid : bar) w

headerNodes :: Geom -> [Column] -> Color -> FontVariant -> [RenderNode]
headerNodes g cols fg var =
  Fill (Rect (gX g) (gY g - gHead g) (gW g) (gHead g)) headerBg
    : Fill (Rect (gX g) (gY g - 1) (gW g) 1) gridColor
    : concatMap col [0 .. length cols - 1]
  where
    col i =
      let x = colEdge g i
          w = max 0 (colEdge g (i + 1) - x)
          title = case nth i cols of
            Just column -> columnTitle column
            Nothing -> T.empty
          y = gY g - gHead g
      in [ Clip
            (Rect x y w (gHead g))
            (Forest
              [TextAt (x + 4) (y + 3) (max 1 (w - 8)) (gFs g) fg title False var])
         ]

bodyNodes
  :: Geom
  -> [Column]
  -> [[T.Text]]
  -> Maybe (Int, Int)
  -> Maybe (Int, Int)
  -> Color
  -> Color
  -> FontVariant
  -> [RenderNode]
bodyNodes g cols rows sel edit mark fg var =
  [Clip (Rect (gX g) (gY g) (gW g) (gH g)) (Forest (concatMap row (visible g)))]
  where
    row r =
      let y = rowTop g r
          h = gRow g
          cells = concatMap (cell r y h) [0 .. gCols g - 1]
          line = Fill (Rect (gX g) (y + h - 1) (gW g) 1) gridColor
      in cells ++ [line]
    cell r y h c =
      let x = colEdge g c
          w = max 0 (colEdge g (c + 1) - x)
          text = cellAt rows r c
          picked = sel == Just (r, c)
          typing = edit == Just (r, c)
          choose = case nth c cols of
            Just column -> hasChoose column && buttonFits g c
            Nothing -> False
          btn = buttonRect g r c
          textW = max 1 (w - 8 - if choose then buttonSide + 4 else 0)
          fill = [Fill (Rect x y w h) mark | picked]
          label =
            [ TextAt (x + 4) (y + 3) textW (gFs g) fg text False var
            | not typing
            ]
          button =
            if choose
              then
                [ Fill btn (Color 255 255 255 255)
                , Stroke btn (edges 1) gridColor
                , TextAt
                    (rectX btn + 2)
                    (rectY btn + 2)
                    (max 1 (rectW btn - 4))
                    (gFs g)
                    fg
                    chooseMark
                    False
                    Regular
                ]
              else []
      in [Clip (Rect x y w h) (Forest (fill ++ label ++ button))]

vlines :: Geom -> [RenderNode]
vlines g
  | gCols g <= 0 = []
  | otherwise = map line [0 .. gCols g]
  where
    line i =
      let edge = colEdge g i
          x = if i == gCols g then max (gX g) (edge - 1) else edge
      in Fill (Rect x (gY g - gHead g) 1 (gHead g + gH g)) gridColor

visible :: Geom -> [Int]
visible g
  | gRows g <= 0 || gH g <= 0 || gRow g <= 0 = []
  | otherwise =
      let i0 = max 0 (gScroll g `div` gRow g)
          i1 = min (gRows g - 1) ((gScroll g + gH g - 1) `div` gRow g)
      in [i0 .. i1]

onEvent :: Widget -> Tb -> Event -> IO Bool
onEvent w tb ev = do
  sens <- stateSensitive <$> readState w
  if not sens
    then pure False
    else case ev of
      EvPointerButton LeftButton Press x y -> press w tb x y
      EvPointerButton LeftButton Release x y -> release w tb x y
      EvPointerMove _ y -> do
        hold <- readIORef (tbHold tb)
        case hold of
          HoldThumb grab -> dragThumb w tb y grab
          _ -> pure ()
        pure True
      EvKey Press KeyUp -> moveSel w tb (-1) 0 >> pure True
      EvKey Press KeyDown -> moveSel w tb 1 0 >> pure True
      EvKey Press KeyLeft -> moveSel w tb 0 (-1) >> pure True
      EvKey Press KeyRight -> moveSel w tb 0 1 >> pure True
      EvKey Press KeyHome -> edgeSel w tb True >> pure True
      EvKey Press KeyEnd -> edgeSel w tb False >> pure True
      EvKey Press KeyPageUp -> pageSel w tb (-1) >> pure True
      EvKey Press KeyPageDown -> pageSel w tb 1 >> pure True
      EvKey Press KeyReturn -> editSel w tb >> pure True
      EvKey Press KeySpace -> chooseSel tb >> pure True
      EvScroll unit amount -> scrollWheel w tb unit amount >> pure True
      _ -> pure False

press :: Widget -> Tb -> Int -> Int -> IO Bool
press w tb x y = do
  commitEdit w tb
  focusWidget w
  g <- geom w tb
  cols <- readIORef (tbCols tb)
  case hitAt g cols x y of
    Just HitBar -> do
      writeIORef (tbArm tb) ArmNone
      pressBar w tb g y
      pure True
    Just (HitCell r c btn) -> do
      writeIORef (tbSel tb) (Just (r, c))
      writeIORef (tbArm tb) (ArmCell r c btn)
      reveal w tb r
      queueDraw w
      pure True
    Nothing -> do
      writeIORef (tbArm tb) ArmNone
      pure True

release :: Widget -> Tb -> Int -> Int -> IO Bool
release w tb x y = do
  writeIORef (tbHold tb) HoldNone
  arm <- readIORef (tbArm tb)
  writeIORef (tbArm tb) ArmNone
  g <- geom w tb
  cols <- readIORef (tbCols tb)
  case (arm, hitAt g cols x y) of
    (ArmCell r c True, Just (HitCell r2 c2 True)) | r == r2 && c == c2 ->
      runChoose tb r c
    (ArmCell r c False, Just (HitCell r2 c2 _)) | r == r2 && c == c2 ->
      beginEdit w tb r c
    _ -> pure ()
  pure True

beginEdit :: Widget -> Tb -> Int -> Int -> IO ()
beginEdit w tb r c = do
  cols <- readIORef (tbCols tb)
  rows <- readIORef (tbRows tb)
  med <- readIORef (tbEdit tb)
  case nth c cols of
    Just col | columnEditable col && med /= Just (r, c) && r < length rows -> do
      let t = cellAt rows r c
      writeIORef (tbEdit tb) (Just (r, c))
      writeIORef (tbSel tb) (Just (r, c))
      Entry.setText (tbEntry tb) t
      Entry.setCaret (tbEntry tb) (T.length t)
      setVisible (tbEntry tb) True
      reveal w tb r
      focusWidget (tbEntry tb)
      queueDraw w
    _ -> pure ()

commitEdit :: Widget -> Tb -> IO ()
commitEdit w tb = do
  med <- readIORef (tbEdit tb)
  case med of
    Nothing -> pure ()
    Just (r, c) -> do
      t <- Entry.getText (tbEntry tb)
      rows <- readIORef (tbRows tb)
      let old = cellAt rows r c
      writeIORef (tbEdit tb) Nothing
      setVisible (tbEntry tb) False
      when (t /= old && r < length rows) $ do
        writeIORef (tbRows tb) (updateAt r (putCell c t) rows)
        fireEdited tb r c t
      focusWidget w
      queueDraw w

cancelEdit :: Widget -> Tb -> IO ()
cancelEdit w tb = do
  med <- readIORef (tbEdit tb)
  case med of
    Nothing -> pure ()
    Just _ -> do
      writeIORef (tbEdit tb) Nothing
      setVisible (tbEntry tb) False
      focusWidget w
      queueDraw w

editNext :: Widget -> Tb -> IO ()
editNext w tb = do
  med <- readIORef (tbEdit tb)
  commitEdit w tb
  cols <- readIORef (tbCols tb)
  rows <- readIORef (tbRows tb)
  case med of
    Just (r, c) -> case nextEditable cols (length rows) r (c + 1) of
      Just (r2, c2) -> beginEdit w tb r2 c2
      Nothing -> pure ()
    Nothing -> pure ()

editSel :: Widget -> Tb -> IO ()
editSel w tb = do
  sel <- readIORef (tbSel tb)
  cols <- readIORef (tbCols tb)
  case sel of
    Just (r, c) -> case nth c cols of
      Just col | columnEditable col -> beginEdit w tb r c
      Just col | hasChoose col -> runChoose tb r c
      _ -> pure ()
    Nothing -> pure ()

chooseSel :: Tb -> IO ()
chooseSel tb = do
  sel <- readIORef (tbSel tb)
  cols <- readIORef (tbCols tb)
  case sel of
    Just (r, c) -> case nth c cols of
      Just col | hasChoose col -> runChoose tb r c
      _ -> pure ()
    Nothing -> pure ()

runChoose :: Tb -> Int -> Int -> IO ()
runChoose tb r c = do
  cols <- readIORef (tbCols tb)
  case nth c cols of
    Just col -> case columnChoose col of
      Just handler -> handler r
      Nothing -> pure ()
    Nothing -> pure ()

moveSel :: Widget -> Tb -> Int -> Int -> IO ()
moveSel w tb dr dc = do
  cols <- readIORef (tbCols tb)
  rows <- readIORef (tbRows tb)
  let nc = length cols
      nr = length rows
  if nc == 0 || nr == 0
    then pure ()
    else do
      cur <- readIORef (tbSel tb)
      let (r1, c1) = case cur of
            Nothing -> (0, 0)
            Just (r, c) -> (clamp (nr - 1) (r + dr), clamp (nc - 1) (c + dc))
      writeIORef (tbSel tb) (Just (r1, c1))
      reveal w tb r1
      queueDraw w

edgeSel :: Widget -> Tb -> Bool -> IO ()
edgeSel w tb home = do
  cols <- readIORef (tbCols tb)
  rows <- readIORef (tbRows tb)
  cur <- readIORef (tbSel tb)
  let nc = length cols
      nr = length rows
  if nc == 0 || nr == 0
    then pure ()
    else do
      let r = case cur of
            Just (row, _) -> clamp (nr - 1) row
            Nothing -> 0
          c = if home then 0 else nc - 1
      writeIORef (tbSel tb) (Just (r, c))
      reveal w tb r
      queueDraw w

pageSel :: Widget -> Tb -> Int -> IO ()
pageSel w tb dir = do
  g <- geom w tb
  let step = max 1 (gH g `div` max 1 (gRow g))
  moveSel w tb (step * dir) 0

reveal :: Widget -> Tb -> Int -> IO ()
reveal w tb r = do
  g <- geom w tb
  let row = max 1 (gRow g)
      top = r * row
      bot = top + row
      view = max 1 (gH g)
      old = gScroll g
      s
        | top < old = top
        | bot > old + view = max 0 (bot - view)
        | otherwise = old
  scrollTo w tb s

geom :: Widget -> Tb -> IO Geom
geom w tb = do
  st <- getStyle w
  Rect _ _ rw rh <- getAllocation w
  cols <- readIORef (tbCols tb)
  rows <- readIORef (tbRows tb)
  let Rect cx cy cw ch = contentRect st rw rh
      fs = max 1 (styleFontSize st)
      headH = fs + 8
      rowH = fs + 8
      contentH = length rows * rowH
      bodyH = max 0 (ch - headH)
      showBar = contentH > bodyH && cw > barW
      innerW = if showBar then max 0 (cw - barW - barGap) else cw
  old <- readIORef (tbScroll tb)
  let limit = max 0 (contentH - bodyH)
      scroll = min limit (max 0 old)
  when (scroll /= old) (writeIORef (tbScroll tb) scroll)
  pure
    Geom
      { gX = cx
      , gY = cy + headH
      , gW = innerW
      , gH = bodyH
      , gHead = headH
      , gRow = rowH
      , gFs = fs
      , gScroll = scroll
      , gContent = contentH
      , gCols = length cols
      , gRows = length rows
      , gBar = showBar
      , gTrackX = cx + cw - barW
      }

hitAt :: Geom -> [Column] -> Int -> Int -> Maybe Hit
hitAt g cols x y
  | onTrack g x y = Just HitBar
  | gRows g <= 0 || gCols g <= 0 = Nothing
  | y < gY g || y >= gY g + gH g = Nothing
  | x < gX g || x >= gX g + gW g = Nothing
  | otherwise =
      let r = (y - gY g + gScroll g) `div` max 1 (gRow g)
      in if r < 0 || r >= gRows g
        then Nothing
        else case colAt g x of
          Nothing -> Nothing
          Just c -> Just (HitCell r c (onButton g cols r c x y))

colAt :: Geom -> Int -> Maybe Int
colAt g x = go 0
  where
    go i
      | i >= gCols g = Nothing
      | x < colEdge g (i + 1) = Just i
      | otherwise = go (i + 1)

onButton :: Geom -> [Column] -> Int -> Int -> Int -> Int -> Bool
onButton g cols r c x y = case nth c cols of
  Just col -> hasChoose col && buttonFits g c && rectContains (buttonRect g r c) x y
  Nothing -> False

hasChoose :: Column -> Bool
hasChoose col = case columnChoose col of
  Just _ -> True
  Nothing -> False

buttonFits :: Geom -> Int -> Bool
buttonFits g c = colEdge g (c + 1) - colEdge g c >= buttonSide + 8

buttonRect :: Geom -> Int -> Int -> Rect
buttonRect g r c =
  let x1 = colEdge g (c + 1)
      y0 = rowTop g r
      side = min buttonSide (max 0 (gRow g - 4))
      x = x1 - side - 2
      y = y0 + (gRow g - side) `div` 2
  in Rect x y side side

editRect :: Geom -> [Column] -> Int -> Int -> Rect
editRect g cols r c =
  let x0 = colEdge g c
      x1 = colEdge g (c + 1)
      cut = case nth c cols of
        Just col | hasChoose col && buttonFits g c -> buttonSide + 4
        _ -> 0
  in Rect x0 (rowTop g r) (max 0 (x1 - x0 - cut)) (gRow g)

colEdge :: Geom -> Int -> Int
colEdge g i
  | gCols g <= 0 = gX g
  | otherwise = gX g + (i * gW g) `div` gCols g

rowTop :: Geom -> Int -> Int
rowTop g r = gY g + r * gRow g - gScroll g

clipRect :: Rect -> Rect -> Rect
clipRect (Rect x y w h) (Rect bx by bw bh) =
  let x1 = max x bx
      y1 = max y by
      x2 = min (x + w) (bx + bw)
      y2 = min (y + h) (by + bh)
  in Rect x1 y1 (max 0 (x2 - x1)) (max 0 (y2 - y1))

scrollLimit :: Geom -> (Int, Int)
scrollLimit g =
  let view = max 1 (gH g)
  in (view, max 0 (gContent g - gH g))

clampToView :: Geom -> Int -> Int
clampToView g n =
  let (_, limit) = scrollLimit g
  in min limit (max 0 n)

thumbSpan :: Geom -> (Int, Int)
thumbSpan g =
  let (view, _) = scrollLimit g
      total = max view (gContent g)
      h = min view (max thumbMin (view * view `div` max 1 total))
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
  in gY g + rel

scrollBar :: Geom -> Int -> [RenderNode]
scrollBar g scroll
  | not (gBar g) = []
  | otherwise =
      let (h, _) = thumbSpan g
          ty = thumbTop g scroll
          inset = 1
      in [ Fill (Rect (gTrackX g) (gY g) barW (gH g)) (Color 226 224 222 255)
         , Fill
            (Rect (gTrackX g + inset) ty (max 1 (barW - 2 * inset)) h)
            (Color 150 146 142 255)
         ]

onTrack :: Geom -> Int -> Int -> Bool
onTrack g x y =
  gBar g
    && x >= gTrackX g
    && x < gTrackX g + barW
    && y >= gY g
    && y < gY g + gH g

pressBar :: Widget -> Tb -> Geom -> Int -> IO ()
pressBar w tb g y = do
  let ty = thumbTop g (gScroll g)
      (th, _) = thumbSpan g
  if y >= ty && y < ty + th
    then writeIORef (tbHold tb) (HoldThumb (y - ty))
    else do
      writeIORef (tbHold tb) HoldTrack
      let (view, _) = scrollLimit g
      scrollBy w tb (signum (y - ty) * view)

dragThumb :: Widget -> Tb -> Int -> Int -> IO ()
dragThumb w tb y grab = do
  g <- geom w tb
  let (_, travel) = thumbSpan g
      top = min (gY g + travel) (max (gY g) (y - grab))
      rel = top - gY g
      (_, limit) = scrollLimit g
      s = if travel == 0 then 0 else rel * limit `div` travel
  scrollTo w tb s

scrollWheel :: Widget -> Tb -> ScrollUnit -> Int -> IO ()
scrollWheel w tb unit amount = do
  g <- geom w tb
  pend <- readIORef (tbPend tb)
  let row = max 1 (gRow g)
      page = max row (gH g)
      exact = case unit of
        ScrollPixels -> fromIntegral amount :: Double
        ScrollLines -> fromIntegral amount * fromIntegral row / 120
        ScrollPages -> fromIntegral amount * fromIntegral page / 120
      total = pend + exact
      px = truncate total :: Int
  writeIORef (tbPend tb) (total - fromIntegral px)
  when (px /= 0) (scrollBy w tb px)

scrollBy :: Widget -> Tb -> Int -> IO ()
scrollBy w tb dy = do
  old <- readIORef (tbScroll tb)
  scrollTo w tb (old + dy)

scrollTo :: Widget -> Tb -> Int -> IO ()
scrollTo w tb s = do
  g <- geom w tb
  let next = clampToView g s
  old <- readIORef (tbScroll tb)
  when (next /= old) $ do
    writeIORef (tbScroll tb) next
    queueDraw w

dropEdit :: Tb -> [Column] -> IO ()
dropEdit tb cols = do
  med <- readIORef (tbEdit tb)
  case med of
    Just (_, c) | c >= length cols -> clear
    Just (_, c) -> case nth c cols of
      Just col | not (columnEditable col) -> clear
      _ -> pure ()
    Nothing -> pure ()
  where
    clear = do
      writeIORef (tbEdit tb) Nothing
      setVisible (tbEntry tb) False

dropSel :: Tb -> Int -> Int -> IO ()
dropSel tb nr nc = do
  sel <- readIORef (tbSel tb)
  case sel of
    Just (r, c) | r >= nr || c >= nc -> writeIORef (tbSel tb) Nothing
    _ -> pure ()

syncEdit :: Tb -> Int -> Int -> T.Text -> IO ()
syncEdit tb r c t = do
  med <- readIORef (tbEdit tb)
  when (med == Just (r, c)) $ do
    Entry.setText (tbEntry tb) t
    Entry.setCaret (tbEntry tb) (T.length t)

fireEdited :: Tb -> Int -> Int -> T.Text -> IO ()
fireEdited tb r c t = do
  hs <- readIORef (tbEdited tb)
  mapM_ (\h -> h r c t) hs

nextEditable :: [Column] -> Int -> Int -> Int -> Maybe (Int, Int)
nextEditable cols nr r c = go r c
  where
    nc = length cols
    go rr cc
      | rr >= nr = Nothing
      | cc >= nc = go (rr + 1) 0
      | otherwise = case nth cc cols of
          Just col | columnEditable col -> Just (rr, cc)
          _ -> go rr (cc + 1)

cellAt :: [[T.Text]] -> Int -> Int -> T.Text
cellAt rows r c = case nth r rows of
  Just xs -> case nth c xs of
    Just t -> t
    Nothing -> T.empty
  Nothing -> T.empty

fit :: Int -> [T.Text] -> [T.Text]
fit n xs = take n (xs ++ repeat T.empty)

putCell :: Int -> T.Text -> [T.Text] -> [T.Text]
putCell i t xs = updateAt i (const t) (fit (max (i + 1) (length xs)) xs)

updateAt :: Int -> (a -> a) -> [a] -> [a]
updateAt i f xs = case splitAt i xs of
  (pre, x : post) -> pre ++ f x : post
  _ -> xs

nth :: Int -> [a] -> Maybe a
nth i xs
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      y : _ -> Just y
      [] -> Nothing

clamp :: Int -> Int -> Int
clamp hi n = max 0 (min hi n)

{-# NOINLINE tables #-}
tables :: IORef [(Widget, Tb)]
tables = unsafePerformIO (newIORef [])

require :: Widget -> IO Tb
require w = requireWidget tables "HsGUI: not a table" w
