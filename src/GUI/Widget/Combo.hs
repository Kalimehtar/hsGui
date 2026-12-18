module GUI.Widget.Combo
  ( new
  , setText
  , getText
  , setItems
  , getItems
  , setPlaceholder
  , onChanged
  , onSelected
  , onActivate
  ) where

import Control.Monad (unless, when)
import Data.IORef
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import GUI.Dispatch (focusWidget, grabPointer, retainGrab, ungrabPointer)
import GUI.Style
import GUI.Text.Font (requireFont, variantFont)
import GUI.Text.Layout (layoutText, tlHeight)
import GUI.Types
import GUI.Widget
import qualified GUI.Widget.Entry as Entry
import qualified GUI.Widget.Window as Window
import System.IO.Unsafe (unsafePerformIO)

data Co = Co
  { coItems :: !(IORef [T.Text])
  , coChanged :: !(IORef [T.Text -> IO ()])
  , coSelected :: !(IORef [T.Text -> IO ()])
  , coActivate :: !(IORef [IO ()])
  , coOpen :: !(IORef Bool)
  , coHot :: !(IORef Int)
  , coScroll :: !(IORef Int)
  , coArmed :: !(IORef (Maybe Int))
  , coPopup :: !(IORef (Maybe Widget))
  , coEntry :: !Widget
  }

new :: T.Text -> IO Widget
new text = do
  entry <- Entry.new text
  setStyle entry $
    entryStyle
      { styleBorder = edges 0
      , styleMargin = edges 0
      , stylePadding = edges 0
      }
  co <-
    Co
      <$> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef False
      <*> newIORef 0
      <*> newIORef 0
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> pure entry
  w <- newWidget (\self -> comboOps self co) entryStyle
  setCanFocus w False
  addChild w entry
  pop <- newWidget (\self -> popOps self w co) popStyle
  writeIORef (coPopup co) (Just pop)
  Entry.onChanged entry $ \t -> fire (coChanged co) t
  Entry.onActivate entry $ do
    hs <- readIORef (coActivate co)
    sequence_ hs
  Entry.onIdleKey entry $ \key -> case key of
    KeyDown -> do
      opened <- readIORef (coOpen co)
      if opened then pure False else openList w co >> pure True
    _ -> pure False
  modifyIORef' combos ((w, co) :)
  pure w

setText :: Widget -> T.Text -> IO ()
setText w text = do
  co <- require w
  Entry.setText (coEntry co) text

getText :: Widget -> IO T.Text
getText w = Entry.getText . coEntry =<< require w

setItems :: Widget -> [T.Text] -> IO ()
setItems w items = do
  co <- require w
  writeIORef (coItems co) items
  n <- pure (length items)
  hot <- readIORef (coHot co)
  let i = if n == 0 then 0 else clamp hot 0 (n - 1)
  writeIORef (coHot co) i
  reveal co i n
  queueDraw w

getItems :: Widget -> IO [T.Text]
getItems w = readIORef . coItems =<< require w

setPlaceholder :: Widget -> T.Text -> IO ()
setPlaceholder w text = do
  co <- require w
  Entry.setPlaceholder (coEntry co) text

-- Every edit of the line, including a choice from the list.
onChanged :: Widget -> (T.Text -> IO ()) -> IO ()
onChanged w act = do
  co <- require w
  modifyIORef' (coChanged co) (++ [act])

-- A row chosen from the list. Typing does not run this.
onSelected :: Widget -> (T.Text -> IO ()) -> IO ()
onSelected w act = do
  co <- require w
  modifyIORef' (coSelected co) (++ [act])

onActivate :: Widget -> IO () -> IO ()
onActivate w act = do
  co <- require w
  modifyIORef' (coActivate co) (++ [act])

comboOps :: Widget -> Co -> WidgetOps
comboOps w co = WidgetOps
  { opMeasure = \_ orient _ -> measure w co orient
  , opPlace = \_ rect -> do
      setAllocation w rect
      placeEntry w co
  , opSnapshot = \_ -> snapshot w co
  , opEvent = \_ ev -> onEvent w co ev
  , opPrePress = \_ _ _ -> pure False
  }

measure :: Widget -> Co -> Orientation -> IO SizeRequest
measure w co orient = do
  st <- getStyle w
  er <- widgetMeasure (coEntry co) orient (-1)
  let chrome = outerExtra st orient
      btn = case orient of
        Horizontal -> buttonWidth
        Vertical -> 0
      grow n = n + chrome + btn
  pure (SizeRequest (grow (sizeMin er)) (grow (sizeNatural er)))

placeEntry :: Widget -> Co -> IO ()
placeEntry w co = do
  Rect _ _ rw rh <- getAllocation w
  st <- getStyle w
  let Rect cx cy cw ch = contentRect st rw rh
      ew = max 0 (cw - buttonWidth)
  widgetPlace (coEntry co) (Rect cx cy ew (max 0 ch))

snapshot :: Widget -> Co -> IO RenderNode
snapshot w co = do
  syncSensitive w co
  entry <- pure (coEntry co)
  focused <- stateFocused <$> readState entry
  st <- getStyle w
  let borderC = focusBorder focused st
  modifyWidget w $ \s ->
    s { stateStyle = (stateStyle s) { styleBorderColor = borderC } }
  open <- readIORef (coOpen co)
  Rect _ _ rw rh <- getAllocation w
  let Rect cx cy cw ch = contentRect st rw rh
      bx = cx + max 0 (cw - buttonWidth)
      bg = [Fill (Rect bx cy buttonWidth (max 0 ch)) hotBg | open]
      sep = Fill (Rect bx cy 1 (max 0 ch)) (styleBorderColor st)
      mark =
        downMark
          (bx + max 0 ((buttonWidth - 5) `div` 2))
          (cy + max 0 ((ch - 3) `div` 2))
          (styleFg st)
  paintChrome (bg ++ sep : mark) w

onEvent :: Widget -> Co -> Event -> IO Bool
onEvent w co ev = case ev of
  EvPointerButton LeftButton Press x y -> do
    syncSensitive w co
    sens <- stateSensitive <$> readState w
    if not sens
      then pure False
      else do
        btn <- onButton w x y
        if btn
          then do
            opened <- readIORef (coOpen co)
            if opened then closeList w co else openList w co
            pure True
          else do
            focusWidget (coEntry co)
            pure True
  EvPointerButton LeftButton Release _ _ -> do
    opened <- readIORef (coOpen co)
    when opened $ do
      mp <- readIORef (coPopup co)
      case mp of
        Just p -> retainGrab p
        Nothing -> pure ()
    pure True
  _ -> pure False

onButton :: Widget -> Int -> Int -> IO Bool
onButton w x y = do
  Rect _ _ rw rh <- getAllocation w
  pure (x >= rw - buttonWidth - 8 && y >= 0 && y < rh && x < rw)

openList :: Widget -> Co -> IO ()
openList w co = do
  items <- readIORef (coItems co)
  opened <- readIORef (coOpen co)
  unless (null items || opened) $ do
    text <- Entry.getText (coEntry co)
    let n = length items
        i = fromMaybe 0 (elemIndex text items)
    writeIORef (coHot co) i
    writeIORef (coArmed co) Nothing
    reveal co i n
    root <- topWidget w
    mp <- readIORef (coPopup co)
    case mp of
      Just p -> do
        Window.setPopup root (Just p)
        writeIORef (coOpen co) True
        grabPointer p
        focusWidget p
        queueDraw w
      Nothing -> pure ()

closeList :: Widget -> Co -> IO ()
closeList w co = do
  opened <- readIORef (coOpen co)
  when opened $ do
    writeIORef (coOpen co) False
    writeIORef (coArmed co) Nothing
    mp <- readIORef (coPopup co)
    root <- topWidget w
    Window.setPopup root Nothing
    case mp of
      Just p -> ungrabPointer p
      Nothing -> pure ()
    focusWidget (coEntry co)
    queueDraw w

choose :: Widget -> Co -> T.Text -> IO ()
choose w co text = do
  closeList w co
  Entry.setText (coEntry co) text
  hs <- readIORef (coSelected co)
  mapM_ ($ text) hs

popOps :: Widget -> Widget -> Co -> WidgetOps
popOps pop host co = WidgetOps
  { opMeasure = \_ _ _ -> pure (SizeRequest 0 0)
  , opPlace = setAllocation
  , opSnapshot = \_ -> snapPop pop host co
  , opEvent = \_ ev -> popEvent pop host co ev
  , opPrePress = \_ _ _ -> pure False
  }

popEvent :: Widget -> Widget -> Co -> Event -> IO Bool
popEvent pop host co ev = case ev of
  EvPointerButton LeftButton Press x y -> popPress pop host co x y
  EvPointerButton LeftButton Release x y -> popRelease pop host co x y
  EvPointerMove x y -> popMove pop host co x y >> pure True
  EvKey Press KeyEscape -> closeList host co >> pure True
  EvKey Press KeyReturn -> pickHot host co >> pure True
  EvKey Press KeySpace -> pickHot host co >> pure True
  EvKey Press KeyDown -> nudge co 1 >> pure True
  EvKey Press KeyUp -> nudge co (-1) >> pure True
  EvKey Press KeyHome -> jump co True >> pure True
  EvKey Press KeyEnd -> jump co False >> pure True
  EvKey Press KeyPageDown -> nudge co maxVisible >> pure True
  EvKey Press KeyPageUp -> nudge co (-maxVisible) >> pure True
  EvKey Press KeyTab -> closeList host co >> pure False
  EvScroll _ amount
    | amount > 0 -> nudge co 1 >> pure True
    | amount < 0 -> nudge co (-1) >> pure True
    | otherwise -> pure True
  _ -> pure False

popPress :: Widget -> Widget -> Co -> Int -> Int -> IO Bool
popPress pop host co x y = do
  (list, rowH, scroll, items, _, _) <- geom pop host co
  case rowAt list rowH scroll items y x of
    Just i -> do
      writeIORef (coHot co) i
      writeIORef (coArmed co) (Just i)
      reveal co i (length items)
      queueDraw pop
    Nothing -> do
      (ax, ay, aw, ah) <- anchor host pop
      if inArrow ax ay aw ah x y
        then closeList host co
        else if inBox ax ay aw ah x y
          then do
            closeList host co
            forward host pop x y
          else closeList host co
  pure True

popRelease :: Widget -> Widget -> Co -> Int -> Int -> IO Bool
popRelease pop host co x y = do
  armed <- readIORef (coArmed co)
  writeIORef (coArmed co) Nothing
  (list, rowH, scroll, items, _, _) <- geom pop host co
  case rowAt list rowH scroll items y x of
    Just i | armed == Just i ->
      case drop i items of
        t : _ -> choose host co t
        [] -> pure ()
    _ -> do
      opened <- readIORef (coOpen co)
      when opened (retainGrab pop)
  pure True

popMove :: Widget -> Widget -> Co -> Int -> Int -> IO ()
popMove pop host co x y = do
  (list, rowH, scroll, items, _, _) <- geom pop host co
  case rowAt list rowH scroll items y x of
    Just i -> do
      hot <- readIORef (coHot co)
      when (hot /= i) $ do
        writeIORef (coHot co) i
        queueDraw pop
    Nothing -> pure ()

pickHot :: Widget -> Co -> IO ()
pickHot w co = do
  items <- readIORef (coItems co)
  i <- readIORef (coHot co)
  case drop i items of
    t : _ -> choose w co t
    [] -> closeList w co

nudge :: Co -> Int -> IO ()
nudge co delta = do
  items <- readIORef (coItems co)
  hot <- readIORef (coHot co)
  let n = length items
  when (n > 0) $ do
    let i = clamp (hot + delta) 0 (n - 1)
    writeIORef (coHot co) i
    reveal co i n
    mp <- readIORef (coPopup co)
    case mp of
      Just p -> queueDraw p
      Nothing -> pure ()

jump :: Co -> Bool -> IO ()
jump co home = do
  items <- readIORef (coItems co)
  let n = length items
  when (n > 0) $ do
    let i = if home then 0 else n - 1
    writeIORef (coHot co) i
    reveal co i n
    mp <- readIORef (coPopup co)
    case mp of
      Just p -> queueDraw p
      Nothing -> pure ()

reveal :: Co -> Int -> Int -> IO ()
reveal co i n = do
  s <- readIORef (coScroll co)
  let vis = min maxVisible n
      s'
        | i < s = i
        | vis > 0 && i >= s + vis = i - vis + 1
        | otherwise = s
  writeIORef (coScroll co) (max 0 s')

snapPop :: Widget -> Widget -> Co -> IO RenderNode
snapPop pop host co = do
  (list@(Rect x y lw lh), rowH, scroll, items, fs, var) <- geom pop host co
  hot <- readIORef (coHot co)
  Rect _ _ rw rh <- getAllocation pop
  let shown = take (min maxVisible (length items - scroll)) (drop scroll items)
      rows = concat (zipWith (drawRow x y lw rowH fs var hot scroll) [0 ..] shown)
      frame =
        if lh <= 2
          then []
          else
            [ Fill list menuBg
            , Stroke list (edges 1) borderColor
            ]
      body = Clip list (Forest rows)
  pure (Clip (Rect 0 0 (max 0 rw) (max 0 rh)) (Forest (frame ++ [body])))

drawRow
  :: Int -> Int -> Int -> Int -> Int -> FontVariant -> Int -> Int -> Int -> T.Text
  -> [RenderNode]
drawRow x y lw rowH fs var hot scroll slot text =
  let i = scroll + slot
      ry = y + 1 + slot * rowH
      bg = [Fill (Rect (x + 1) ry (max 0 (lw - 2)) rowH) hotBg | i == hot]
      ty = ry + 3
  in bg ++ [TextAt (x + 8) ty (-1) fs fgColor text False var]

geom :: Widget -> Widget -> Co -> IO (Rect, Int, Int, [T.Text], Int, FontVariant)
geom pop host co = do
  items <- readIORef (coItems co)
  scroll0 <- readIORef (coScroll co)
  (ax, ay, aw, ah) <- anchor host pop
  font <- requireFont
  st <- getStyle host
  Rect _ _ pw ph <- getAllocation pop
  let fs = max 1 (styleFontSize st)
      var = styleVariant st
      face = variantFont font var
      rowH = max 8 (tlHeight (layoutText face fs (-1) (T.pack "Ag")) + 6)
      n = length items
      vis = min maxVisible n
      lh = if vis == 0 then 0 else vis * rowH + 2
      lw = max aw 40
      below = ay + ah
      y = if below + lh <= ph || ay < lh then below else max 0 (ay - lh)
      x = max 0 (min ax (max 0 (pw - lw)))
      scroll = clamp scroll0 0 (max 0 (n - vis))
  pure (Rect x y lw lh, rowH, scroll, items, fs, var)

anchor :: Widget -> Widget -> IO (Int, Int, Int, Int)
anchor host pop = do
  (ox, oy) <- windowOrigin host
  Rect _ _ cw ch <- getAllocation host
  Rect px py _ _ <- getAllocation pop
  pure (ox - px, oy - py, cw, ch)

rowAt :: Rect -> Int -> Int -> [T.Text] -> Int -> Int -> Maybe Int
rowAt (Rect x y w h) rowH scroll items py px
  | rowH <= 0 || w <= 0 || h <= 0 = Nothing
  | not (rectContains (Rect x y w h) px py) = Nothing
  | otherwise =
      let i = scroll + (py - (y + 1)) `div` rowH
          vis = min maxVisible (length items - scroll)
      in if i >= scroll && i < scroll + vis && i < length items then Just i else Nothing

inArrow :: Int -> Int -> Int -> Int -> Int -> Int -> Bool
inArrow ax ay aw ah x y =
  x >= ax + aw - buttonWidth - 6 && x < ax + aw && y >= ay && y < ay + ah

inBox :: Int -> Int -> Int -> Int -> Int -> Int -> Bool
inBox ax ay aw ah x y = rectContains (Rect ax ay aw ah) x y

forward :: Widget -> Widget -> Int -> Int -> IO ()
forward host pop x y = do
  co <- require host
  let entry = coEntry co
  (ex, ey) <- windowOrigin entry
  Rect px py _ _ <- getAllocation pop
  _ <-
    widgetEvent entry (EvPointerButton LeftButton Press (x - (ex - px)) (y - (ey - py)))
  pure ()

syncSensitive :: Widget -> Co -> IO ()
syncSensitive w co = do
  sens <- stateSensitive <$> readState w
  es <- stateSensitive <$> readState (coEntry co)
  when (sens /= es) (setSensitive (coEntry co) sens)

fire :: IORef [T.Text -> IO ()] -> T.Text -> IO ()
fire ref text = do
  hs <- readIORef ref
  mapM_ ($ text) hs

clamp :: Int -> Int -> Int -> Int
clamp i lo hi = max lo (min i hi)

downMark :: Int -> Int -> Color -> [RenderNode]
downMark x y c =
  [ Fill (Rect (x + i) (y + i) (5 - 2 * i) 1) c
  | i <- [0 .. 2]
  ]

buttonWidth :: Int
buttonWidth = 20

maxVisible :: Int
maxVisible = 8

popStyle :: Style
popStyle = defaultStyle { styleBg = Color 0 0 0 0 }

hotBg :: Color
hotBg = Color 230 240 250 255

menuBg :: Color
menuBg = Color 255 255 255 255

fgColor :: Color
fgColor = Color 46 52 54 255

borderColor :: Color
borderColor = Color 190 185 180 255

{-# NOINLINE combos #-}
combos :: IORef [(Widget, Co)]
combos = unsafePerformIO (newIORef [])

require :: Widget -> IO Co
require w = requireWidget combos "HsGUI: not a combo" w
