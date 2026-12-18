module GUI.Menu
  ( Menu
  , Entry
  , item
  , submenu
  , separator
  , menu
  , attach
  , context
  ) where

import Control.Monad (unless, when)
import Data.IORef
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import GUI.Dispatch
  ( focusWidget
  , focusedWidget
  , grabPointer
  , pointerButton
  , releaseFocus
  , retainGrab
  , ungrabPointer
  )
import GUI.Style (Style, defaultStyle, styleBg)
import GUI.Text.Font (Font, requireFont)
import GUI.Text.Layout (layoutText, tlHeight, tlWidth)
import GUI.Types
import GUI.Widget
import qualified GUI.Widget.Window as Window

-- A command runs its action and closes the menu. A submenu opens a list.
-- A separator is the line between them.
data Entry
  = Command !T.Text !(IO ())
  | Submenu !T.Text ![Entry]
  | Separator

newtype Menu = Menu [Entry]

data Mode = Idle | Live !(Maybe Int) ![Int]
  deriving (Eq)

data Bar = Bar
  { barEntries :: ![Entry]
  , barMode :: !(IORef Mode)
  , barHot :: !(IORef (Maybe (Int, Int)))
  , barArmed :: !(IORef (Maybe (Int, Int)))
  , barHost :: !(IORef Rect)
  , barH :: !(IORef Int)
  , barPrev :: !(IORef (Maybe (Maybe Widget)))
  }

data Slot = Slot
  { sRect :: !Rect
  , sDepth :: !Int
  , sIndex :: !Int
  , sEntry :: !Entry
  }

data Geom = Geom
  { gBarH :: !Int
  , gSlots :: ![Slot]
  , gPanels :: ![Rect]
  }

item :: T.Text -> IO () -> Entry
item = Command

submenu :: T.Text -> [Entry] -> Entry
submenu = Submenu

separator :: Entry
separator = Separator

menu :: [Entry] -> Menu
menu = Menu

-- Install the bar on a top-level window. An empty menu removes it.
-- The open list is drawn in the same window and takes the clicks under it.
attach :: Widget -> Menu -> IO ()
attach window (Menu entries)
  | null entries = Window.setMenuBar window Nothing
  | otherwise = do
      bar <-
        Bar entries
          <$> newIORef Idle
          <*> newIORef Nothing
          <*> newIORef Nothing
          <*> newIORef (Rect 0 0 0 0)
          <*> newIORef 28
          <*> newIORef Nothing
      w <- newWidget (\self -> menuOps self bar) menuStyle
      Window.setMenuBar window (Just w)

-- Right-click on this widget, or on a child that does not take the click,
-- opens the menu at that point. An empty menu removes it.
context :: Widget -> Menu -> IO ()
context host (Menu entries)
  | null entries = setContext host Nothing
  | otherwise = do
      pop <- newPop entries
      w <- newWidget (\self -> popOps self pop) menuStyle
      setContext host $ Just $ \x y -> do
        openPop host w pop x y
        pure True

menuStyle :: Style
menuStyle = defaultStyle { styleBg = Color 0 0 0 0 }

menuOps :: Widget -> Bar -> WidgetOps
menuOps w bar = WidgetOps
  { opMeasure = \_ orient _ -> measureBar bar orient
  , opPlace = \_ given -> do
      writeIORef (barHost bar) given
      _ <- metrics bar
      applyAlloc w bar
  , opSnapshot = \_ -> snapshot w bar
  , opEvent = \_ ev -> onEvent w bar ev
  , opPrePress = \_ _ _ -> pure False
  }

measureBar :: Bar -> Orientation -> IO SizeRequest
measureBar bar orient = do
  (_, _, rowH) <- metrics bar
  let n = max 1 rowH
  pure $ case orient of
    Vertical -> SizeRequest n n
    Horizontal -> SizeRequest n n

metrics :: Bar -> IO (Font, Int, Int)
metrics bar = do
  font <- requireFont
  let fs = 15
      rowH = max 1 (tlHeight (layoutText font fs (-1) "Ag")) + 8
  writeIORef (barH bar) rowH
  pure (font, fs, rowH)

applyAlloc :: Widget -> Bar -> IO ()
applyAlloc w bar = do
  given@(Rect x y rw rh) <- readIORef (barHost bar)
  when (rw > 0 && rh > 0) $ do
    h <- max 1 <$> readIORef (barH bar)
    mode <- readIORef (barMode bar)
    let alloc = case mode of
          Idle -> Rect x y rw (min rh h)
          Live _ _ -> given
    setAllocation w alloc

onEvent :: Widget -> Bar -> Event -> IO Bool
onEvent w bar ev = case ev of
  EvPointerButton LeftButton Press x y -> press w bar x y
  EvPointerButton LeftButton Release x y -> release w bar x y
  EvPointerButton RightButton Press x y -> press w bar x y
  EvPointerButton RightButton Release x y -> release w bar x y
  EvPointerMove x y -> move w bar x y
  EvPointerLeave -> do
    writeIORef (barHot bar) Nothing
    queueDraw w
    pure True
  EvKey Press key -> keyMenu w bar key
  _ -> pure False

press :: Widget -> Bar -> Int -> Int -> IO Bool
press w bar x y = do
  geom <- layoutGeom bar
  case hitSlot geom x y of
    Nothing -> close w bar
    Just s -> case sEntry s of
      Separator -> pure ()
      Command _ _ -> do
        writeIORef (barArmed bar) (Just (sDepth s, sIndex s))
        writeIORef (barHot bar) (Just (sDepth s, sIndex s))
        mode <- readIORef (barMode bar)
        case mode of
          Live _ _ | sDepth s == 0 -> change w bar (Live Nothing [])
          _ -> queueDraw w
      Submenu _ _ | sDepth s == 0 -> do
        writeIORef (barArmed bar) Nothing
        writeIORef (barHot bar) (Just (0, sIndex s))
        mode <- readIORef (barMode bar)
        case mode of
          Live (Just t) _ | t == sIndex s -> close w bar
          _ -> change w bar (Live (Just (sIndex s)) [])
      Submenu _ _ -> do
        writeIORef (barArmed bar) Nothing
        writeIORef (barHot bar) (Just (sDepth s, sIndex s))
        mode <- readIORef (barMode bar)
        case mode of
          Live top subs ->
            change w bar (Live top (take (sDepth s - 1) subs ++ [sIndex s]))
          Idle -> queueDraw w
  pure True

release :: Widget -> Bar -> Int -> Int -> IO Bool
release w bar x y = do
  armed <- readIORef (barArmed bar)
  writeIORef (barArmed bar) Nothing
  geom <- layoutGeom bar
  mode <- readIORef (barMode bar)
  case hitSlot geom x y of
    Just s -> case sEntry s of
      Command _ act
        | armed == Just (sDepth s, sIndex s) || isLive mode -> do
            close w bar
            act
        | otherwise -> pure ()
      _ -> pure ()
    Nothing -> pure ()
  mode2 <- readIORef (barMode bar)
  when (isLive mode2) (retainGrab w)
  pure True

move :: Widget -> Bar -> Int -> Int -> IO Bool
move w bar x y = do
  geom <- layoutGeom bar
  prev <- readIORef (barHot bar)
  case hitSlot geom x y of
    Just s | not (isSep (sEntry s)) -> do
      let next = Just (sDepth s, sIndex s)
      when (prev /= next) (writeIORef (barHot bar) next)
      follow w bar s
      when (prev /= next) (queueDraw w)
    _ -> case prev of
      Nothing -> pure ()
      Just _ -> do
        writeIORef (barHot bar) Nothing
        queueDraw w
  pure True

follow :: Widget -> Bar -> Slot -> IO ()
follow w bar s = do
  mode <- readIORef (barMode bar)
  case mode of
    Idle -> pure ()
    Live top subs -> case sEntry s of
      Separator -> pure ()
      Submenu _ _ | sDepth s == 0 ->
        change w bar (Live (Just (sIndex s)) [])
      Submenu _ _ ->
        change w bar (Live top (take (sDepth s - 1) subs ++ [sIndex s]))
      Command _ _ | sDepth s == 0 ->
        change w bar (Live Nothing [])
      Command _ _ ->
        change w bar (Live top (take (sDepth s - 1) subs))

keyMenu :: Widget -> Bar -> Key -> IO Bool
keyMenu w bar key = do
  mode <- readIORef (barMode bar)
  case mode of
    Idle -> pure False
    Live top subs -> do
      case key of
        KeyEscape -> close w bar
        KeyLeft -> keyHoriz w bar top subs (-1)
        KeyRight -> keyHoriz w bar top subs 1
        KeyUp -> keyVert w bar top subs (-1)
        KeyDown -> keyVert w bar top subs 1
        KeyReturn -> activateKey w bar top subs
        KeySpace -> activateKey w bar top subs
        _ -> pure ()
      pure True

keyHoriz :: Widget -> Bar -> Maybe Int -> [Int] -> Int -> IO ()
keyHoriz w bar top subs dir = do
  hot <- readIORef (barHot bar)
  case (dir > 0, hot) of
    (False, Just (d, _)) | d > 1 ->
      case drop (d - 2) subs of
        j : _ -> do
          change w bar (Live top (take (d - 2) subs))
          setHot w bar (Just (d - 1, j))
        [] -> setHot w bar (Just (0, fromMaybe 0 top))
    (False, Just (1, _)) ->
      setHot w bar (Just (0, fromMaybe 0 top))
    (False, Just (_, i)) -> moveBar w bar i (-1)
    (False, Nothing) -> moveBar w bar (fromMaybe 0 top) (-1)
    (True, Just (d, i)) | d > 0 -> openChild w bar top subs d i
    (True, Just (_, i)) -> moveBar w bar i 1
    (True, Nothing) -> moveBar w bar (fromMaybe 0 top) 1

keyVert :: Widget -> Bar -> Maybe Int -> [Int] -> Int -> IO ()
keyVert w bar top subs dir = do
  hot <- readIORef (barHot bar)
  case hot of
    Nothing ->
      case selectables (barEntries bar) of
        j : _ -> showTop w bar j
        [] -> pure ()
    Just (0, i) | dir > 0 ->
      case entryAt (barEntries bar) i of
        Just (Submenu _ cs) ->
          case selectables cs of
            j : _ -> do
              change w bar (Live (Just i) [])
              setHot w bar (Just (1, j))
            [] -> pure ()
        _ -> pure ()
    Just (0, i) -> moveBar w bar i (-1)
    Just (d, i) | dir > 0 ->
      case stepIndex (panelEntries bar top subs d) i 1 of
        Just j -> setHot w bar (Just (d, j))
        Nothing -> pure ()
    Just (d, _) ->
      case stepIndex (panelEntries bar top subs d) (sndHot hot) (-1) of
        Just j -> setHot w bar (Just (d, j))
        Nothing | d <= 1 -> setHot w bar (Just (0, fromMaybe 0 top))
        Nothing ->
          case drop (d - 2) subs of
            j : _ -> do
              change w bar (Live top (take (d - 2) subs))
              setHot w bar (Just (d - 1, j))
            [] -> setHot w bar (Just (0, fromMaybe 0 top))
  where
    sndHot (Just (_, i)) = i
    sndHot Nothing = 0

activateKey :: Widget -> Bar -> Maybe Int -> [Int] -> IO ()
activateKey w bar top subs = do
  hot <- readIORef (barHot bar)
  case hot of
    Just (0, i) -> case entryAt (barEntries bar) i of
      Just (Command _ act) -> do
        close w bar
        act
      Just (Submenu _ _) -> keyVert w bar top subs 1
      _ -> pure ()
    Just (d, i) ->
      case entryAt (panelEntries bar top subs d) i of
        Just (Command _ act) -> do
          close w bar
          act
        Just (Submenu _ _) -> keyHoriz w bar top subs 1
        _ -> pure ()
    Nothing -> pure ()

moveBar :: Widget -> Bar -> Int -> Int -> IO ()
moveBar w bar i dir = case stepIndex (barEntries bar) i dir of
  Nothing -> pure ()
  Just j -> showTop w bar j

showTop :: Widget -> Bar -> Int -> IO ()
showTop w bar i = do
  case entryAt (barEntries bar) i of
    Just (Submenu _ _) -> change w bar (Live (Just i) [])
    Just (Command _ _) -> change w bar (Live Nothing [])
    _ -> pure ()
  setHot w bar (Just (0, i))

openChild :: Widget -> Bar -> Maybe Int -> [Int] -> Int -> Int -> IO ()
openChild w bar top subs d i =
  case entryAt (panelEntries bar top subs d) i of
    Just (Submenu _ inner) ->
      case selectables inner of
        j : _ -> do
          change w bar (Live top (take (d - 1) subs ++ [i]))
          setHot w bar (Just (d + 1, j))
        [] -> pure ()
    _ -> pure ()

setHot :: Widget -> Bar -> Maybe (Int, Int) -> IO ()
setHot w bar h = do
  writeIORef (barHot bar) h
  queueDraw w

change :: Widget -> Bar -> Mode -> IO ()
change w bar next = do
  old <- readIORef (barMode bar)
  unless (old == next) $ do
    case (old, next) of
      (Idle, Live _ _) -> do
        prev <- focusedWidget
        writeIORef (barPrev bar) (Just prev)
        focusWidget w
      (Live _ _, Idle) -> restoreFocus w bar
      _ -> pure ()
    writeIORef (barMode bar) next
    applyAlloc w bar
    queueDraw w

close :: Widget -> Bar -> IO ()
close w bar = do
  writeIORef (barHot bar) Nothing
  writeIORef (barArmed bar) Nothing
  change w bar Idle
  ungrabPointer w

restoreFocus :: Widget -> Bar -> IO ()
restoreFocus w bar = do
  saved <- readIORef (barPrev bar)
  writeIORef (barPrev bar) Nothing
  case saved of
    Nothing -> pure ()
    Just prev -> do
      cur <- focusedWidget
      case cur of
        Just f | sameWidget f w -> case prev of
          Just p -> focusWidget p
          Nothing -> releaseFocus w
        _ -> pure ()

isLive :: Mode -> Bool
isLive Idle = False
isLive (Live _ _) = True

snapshot :: Widget -> Bar -> IO RenderNode
snapshot w bar = do
  geom <- layoutGeom bar
  mode <- readIORef (barMode bar)
  hot <- readIORef (barHot bar)
  (ttf, fs, _) <- metrics bar
  Rect _ _ rw rh <- getAllocation w
  let bh = min rh (max 1 (gBarH geom))
      bg = Fill (Rect 0 0 rw bh) barColor
      line = Fill (Rect 0 (max 0 (bh - 1)) rw 1) lineColor
      fills = map (\r -> Fill r menuBg) (gPanels geom)
      rows = concatMap (slotNodes ttf fs mode hot) (gSlots geom)
      strokes = map (\r -> Stroke r (edges 1) borderColor) (gPanels geom)
  pure
    (Clip
      (Rect 0 0 (max 0 rw) (max 0 rh))
      (Forest (bg : line : fills ++ rows ++ strokes)))

slotNodes :: Font -> Int -> Mode -> Maybe (Int, Int) -> Slot -> [RenderNode]
slotNodes ttf fs mode hot s =
  let mark = lit mode hot s
      fill = [Fill (sRect s) hotBg | mark]
  in fill ++ case sEntry s of
    Separator ->
      let Rect x y sw sh = sRect s
      in [Fill (Rect (x + 4) (y + sh `div` 2) (max 0 (sw - 8)) 1) lineColor]
    Command t _ -> label t False
    Submenu t _ -> label t True
  where
    label t sub =
      let lay = layoutText ttf fs (-1) t
          Rect x y sw sh = sRect s
          tx = x + padX
          ty = y + max 0 ((sh - tlHeight lay) `div` 2)
          arrow =
            if sub
              then rightMark (x + sw - 12) (y + max 0 ((sh - 5) `div` 2)) fgColor
              else []
      in TextAt tx ty (-1) fs fgColor t False Regular : arrow

lit :: Mode -> Maybe (Int, Int) -> Slot -> Bool
lit mode hot s
  | isSep (sEntry s) = False
  | otherwise =
      let marked = case hot of
            Just (d, i) -> d == sDepth s && i == sIndex s
            Nothing -> False
          title = case mode of
            Live (Just t) _ -> sDepth s == 0 && sIndex s == t
            _ -> False
      in marked || title

rightMark :: Int -> Int -> Color -> [RenderNode]
rightMark x y c =
  [ Fill (Rect (x + i) (y + i) 1 (5 - 2 * i)) c
  | i <- [0 .. 2]
  ]

layoutGeom :: Bar -> IO Geom
layoutGeom bar = do
  (ttf, fs, rowH) <- metrics bar
  mode <- readIORef (barMode bar)
  Rect _ _ hostW hostH <- readIORef (barHost bar)
  let slots0 = barRow ttf fs rowH (barEntries bar)
      (panels, slots1) = case mode of
        Idle -> ([], [])
        Live top subs ->
          dropPanels ttf fs rowH hostW hostH slots0 (barEntries bar) top subs
  pure (Geom rowH (slots0 ++ slots1) panels)

barRow :: Font -> Int -> Int -> [Entry] -> [Slot]
barRow ttf fs rowH entries = go 0 0 [] entries
  where
    go _ _ acc [] = reverse acc
    go x i acc (e : es) =
      let tw = case e of
            Separator -> 8
            Command t _ -> textW t
            Submenu t _ -> textW t
          textW t = tlWidth (layoutText ttf fs (-1) t) + padX * 2
          slot = Slot (Rect x 0 tw rowH) 0 i e
      in go (x + tw) (i + 1) (slot : acc) es

dropPanels
  :: Font
  -> Int
  -> Int
  -> Int
  -> Int
  -> [Slot]
  -> [Entry]
  -> Maybe Int
  -> [Int]
  -> ([Rect], [Slot])
dropPanels ttf fs rowH hostW hostH barSlots entries top subs =
  case top of
    Nothing -> ([], [])
    Just i ->
      case entryAt entries i of
        Just (Submenu _ cs) ->
          let x = case [rectX (sRect s) | s <- barSlots, sIndex s == i] of
                px : _ -> px
                [] -> 0
          in cascade ttf fs rowH hostW hostH x rowH cs subs 1
        _ -> ([], [])

cascade
  :: Font
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> [Entry]
  -> [Int]
  -> Int
  -> ([Rect], [Slot])
cascade ttf fs rowH hostW hostH x y entries subs depth =
  let (pw, ph) = panelBox ttf fs rowH entries
      x' = clamp x pw hostW
      y' = clamp y ph hostH
      (rect, slots) = fillPanel rowH x' y' pw ph entries depth
      (moreR, moreS) = case subs of
        [] -> ([], [])
        j : js ->
          case entryAt entries j of
            Just (Submenu _ cs) ->
              let sr = case [sRect s | s <- slots, sIndex s == j] of
                    r : _ -> r
                    [] -> Rect x' y' 0 0
                  (cw, _) = panelBox ttf fs rowH cs
                  nx0 = rectX rect + rectW rect - 3
                  nx =
                    if nx0 + cw <= max 1 hostW
                      then nx0
                      else rectX rect - cw + 3
              in cascade ttf fs rowH hostW hostH nx (rectY sr) cs js (depth + 1)
            _ -> ([], [])
  in (rect : moreR, slots ++ moreS)

fillPanel :: Int -> Int -> Int -> Int -> Int -> [Entry] -> Int -> (Rect, [Slot])
fillPanel rowH x y pw ph entries depth =
  (Rect x y pw ph, go (x + 1) (y + 1) 0 entries)
  where
    go _ _ _ [] = []
    go ix iy i (e : es) =
      let h = itemH rowH e
          s = Slot (Rect ix iy (max 0 (pw - 2)) h) depth i e
      in s : go ix (iy + h) (i + 1) es

panelBox :: Font -> Int -> Int -> [Entry] -> (Int, Int)
panelBox ttf fs rowH entries =
  let inner = innerWidth ttf fs entries
      body = sum (map (itemH rowH) entries)
      ph = (if null entries then rowH else body) + 2
  in (inner + 2, ph)

innerWidth :: Font -> Int -> [Entry] -> Int
innerWidth ttf fs entries =
  let need e = case e of
        Separator -> 0
        Command t _ -> tlWidth (layoutText ttf fs (-1) t) + padX * 2 + arrowCol
        Submenu t _ -> tlWidth (layoutText ttf fs (-1) t) + padX * 2 + arrowCol
  in max 120 (maximum (0 : map need entries))

itemH :: Int -> Entry -> Int
itemH _ Separator = 9
itemH rowH _ = rowH

hitSlot :: Geom -> Int -> Int -> Maybe Slot
hitSlot g x y =
  case reverse (filter (\s -> rectContains (sRect s) x y) (gSlots g)) of
    s : _ -> Just s
    [] -> Nothing

panelEntries :: Bar -> Maybe Int -> [Int] -> Int -> [Entry]
panelEntries bar top subs depth
  | depth <= 0 = barEntries bar
  | otherwise = go (kids (barEntries bar) (fromMaybe (-1) top)) subs (depth - 1)
  where
    go cs _ 0 = cs
    go _ [] _ = []
    go cs (j : js) n = go (kids cs j) js (n - 1)

entryAt :: [Entry] -> Int -> Maybe Entry
entryAt xs i = case drop i xs of
  e : _ -> Just e
  [] -> Nothing

kids :: [Entry] -> Int -> [Entry]
kids xs i = case entryAt xs i of
  Just (Submenu _ cs) -> cs
  _ -> []

selectables :: [Entry] -> [Int]
selectables es = [i | (i, e) <- zip [0 ..] es, not (isSep e)]

stepIndex :: [Entry] -> Int -> Int -> Maybe Int
stepIndex es i dir
  | dir > 0 = listToMaybe (filter (> i) (selectables es))
  | otherwise = lastMay (filter (< i) (selectables es))

lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay xs = Just (last xs)

isSep :: Entry -> Bool
isSep Separator = True
isSep _ = False

clamp :: Int -> Int -> Int -> Int
clamp v size limit
  | limit <= 0 = max 0 v
  | v + size <= limit = max 0 v
  | otherwise = max 0 (limit - size)

padX :: Int
padX = 10

arrowCol :: Int
arrowCol = 16

barColor :: Color
barColor = Color 235 233 231 255

menuBg :: Color
menuBg = Color 255 255 255 255

hotBg :: Color
hotBg = Color 230 240 250 255

fgColor :: Color
fgColor = Color 46 52 54 255

lineColor :: Color
lineColor = Color 210 205 200 255

borderColor :: Color
borderColor = Color 190 185 180 255

data Pop = Pop
  { popEntries :: ![Entry]
  , popOrigin :: !(IORef (Int, Int))
  , popPath :: !(IORef [Int])
  , popHot :: !(IORef (Maybe (Int, Int)))
  , popArmed :: !(IORef (Maybe (Int, Int)))
  , popHost :: !(IORef Rect)
  , popPrev :: !(IORef (Maybe (Maybe Widget)))
  , popOpen :: !(IORef Bool)
  , popRoot :: !(IORef (Maybe Widget))
  }

newPop :: [Entry] -> IO Pop
newPop entries =
  Pop entries
    <$> newIORef (0, 0)
    <*> newIORef []
    <*> newIORef Nothing
    <*> newIORef Nothing
    <*> newIORef (Rect 0 0 0 0)
    <*> newIORef Nothing
    <*> newIORef False
    <*> newIORef Nothing

popOps :: Widget -> Pop -> WidgetOps
popOps w pop = WidgetOps
  { opMeasure = \_ _ _ -> pure (SizeRequest 0 0)
  , opPlace = \_ given -> do
      writeIORef (popHost pop) given
      setAllocation w given
  , opSnapshot = \_ -> snapPop w pop
  , opEvent = \_ ev -> popEvent w pop ev
  , opPrePress = \_ _ _ -> pure False
  }

openPop :: Widget -> Widget -> Pop -> Int -> Int -> IO ()
openPop host w pop x y = do
  root <- topWidget host
  shown <- readIORef (popOpen pop)
  unless shown $ do
    prev <- focusedWidget
    writeIORef (popPrev pop) (Just prev)
  writeIORef (popRoot pop) (Just root)
  writeIORef (popOrigin pop) (x, y)
  writeIORef (popPath pop) []
  writeIORef (popArmed pop) Nothing
  let first = case selectables (popEntries pop) of
        j : _ -> Just (0, j)
        [] -> Nothing
  writeIORef (popHot pop) first
  Window.setContextPopup root (Just w)
  writeIORef (popOpen pop) True
  focusWidget w
  grabPointer w
  queueDraw w

closePop :: Widget -> Pop -> IO ()
closePop w pop = do
  shown <- readIORef (popOpen pop)
  when shown $ do
    writeIORef (popOpen pop) False
    writeIORef (popHot pop) Nothing
    writeIORef (popArmed pop) Nothing
    writeIORef (popPath pop) []
    root <- readIORef (popRoot pop)
    case root of
      Just r -> Window.setContextPopup r Nothing
      Nothing -> pure ()
    ungrabPointer w
    restorePopFocus w pop

restorePopFocus :: Widget -> Pop -> IO ()
restorePopFocus w pop = do
  saved <- readIORef (popPrev pop)
  writeIORef (popPrev pop) Nothing
  case saved of
    Just (Just p) | not (sameWidget p w) -> focusWidget p
    _ -> pure ()

popEvent :: Widget -> Pop -> Event -> IO Bool
popEvent w pop ev = do
  shown <- readIORef (popOpen pop)
  if not shown
    then pure False
    else case ev of
      EvPointerButton button Press x y -> popPress w pop button x y
      EvPointerButton _ Release x y -> popRelease w pop x y
      EvPointerMove x y -> popMove w pop x y >> pure True
      EvKey Press key -> popKey w pop key >> pure True
      _ -> pure True

popPress :: Widget -> Pop -> MouseButton -> Int -> Int -> IO Bool
popPress w pop button x y = do
  geom <- layoutPop pop
  case hitSlot geom x y of
    Nothing -> do
      root <- readIORef (popRoot pop)
      closePop w pop
      case root of
        Just r | button == RightButton ->
          pointerButton r RightButton Press x y
        _ -> pure ()
    Just s -> case sEntry s of
      Separator -> pure ()
      Command _ _ -> do
        writeIORef (popArmed pop) (Just (sDepth s, sIndex s))
        writeIORef (popHot pop) (Just (sDepth s, sIndex s))
        trimPop w pop (sDepth s)
      Submenu _ _ -> do
        writeIORef (popArmed pop) Nothing
        writeIORef (popHot pop) (Just (sDepth s, sIndex s))
        path <- readIORef (popPath pop)
        writeIORef (popPath pop) (take (sDepth s) path ++ [sIndex s])
        queueDraw w
  pure True

popRelease :: Widget -> Pop -> Int -> Int -> IO Bool
popRelease w pop x y = do
  armed <- readIORef (popArmed pop)
  writeIORef (popArmed pop) Nothing
  shown <- readIORef (popOpen pop)
  geom <- layoutPop pop
  case hitSlot geom x y of
    Just s
      | armed == Just (sDepth s, sIndex s) ->
          case sEntry s of
            Command _ act -> do
              closePop w pop
              act
            _ -> when shown (retainGrab w)
    _ -> when shown (retainGrab w)
  pure True

popMove :: Widget -> Pop -> Int -> Int -> IO ()
popMove w pop x y = do
  geom <- layoutPop pop
  prev <- readIORef (popHot pop)
  case hitSlot geom x y of
    Just s | not (isSep (sEntry s)) -> do
      let next = Just (sDepth s, sIndex s)
      when (prev /= next) (writeIORef (popHot pop) next)
      trimOrOpen w pop s
      when (prev /= next) (queueDraw w)
    _ -> case prev of
      Nothing -> pure ()
      Just _ -> do
        writeIORef (popHot pop) Nothing
        queueDraw w

trimOrOpen :: Widget -> Pop -> Slot -> IO ()
trimOrOpen w pop s = do
  path <- readIORef (popPath pop)
  case sEntry s of
    Separator -> pure ()
    Submenu _ _ ->
      writeIORef (popPath pop) (take (sDepth s) path ++ [sIndex s])
    Command _ _ ->
      writeIORef (popPath pop) (take (sDepth s) path)
  queueDraw w

trimPop :: Widget -> Pop -> Int -> IO ()
trimPop w pop depth = do
  path <- readIORef (popPath pop)
  writeIORef (popPath pop) (take depth path)
  queueDraw w

popKey :: Widget -> Pop -> Key -> IO ()
popKey w pop key = case key of
  KeyEscape -> closePop w pop
  KeyLeft -> popLeft w pop
  KeyRight -> popRight w pop
  KeyUp -> popVert w pop (-1)
  KeyDown -> popVert w pop 1
  KeyReturn -> popActivate w pop
  KeySpace -> popActivate w pop
  _ -> pure ()

popVert :: Widget -> Pop -> Int -> IO ()
popVert w pop dir = do
  path <- readIORef (popPath pop)
  hot <- readIORef (popHot pop)
  case hot of
    Nothing ->
      case selectables (popEntries pop) of
        j : _ -> writeIORef (popHot pop) (Just (0, j))
        [] -> pure ()
    Just (d, i) ->
      case stepIndex (entriesAt (popEntries pop) path d) i dir of
        Just j -> writeIORef (popHot pop) (Just (d, j))
        Nothing -> pure ()
  queueDraw w

popLeft :: Widget -> Pop -> IO ()
popLeft w pop = do
  path <- readIORef (popPath pop)
  hot <- readIORef (popHot pop)
  case hot of
    Just (d, _) | d > 0 -> do
      let parent = take (d - 1) path
          idx = case drop (d - 1) path of
            j : _ -> j
            [] -> 0
      writeIORef (popPath pop) parent
      writeIORef (popHot pop) (Just (d - 1, idx))
      queueDraw w
    _ -> pure ()

popRight :: Widget -> Pop -> IO ()
popRight w pop = do
  path <- readIORef (popPath pop)
  hot <- readIORef (popHot pop)
  case hot of
    Just (d, i) ->
      case entryAt (entriesAt (popEntries pop) path d) i of
        Just (Submenu _ inner) ->
          case selectables inner of
            j : _ -> do
              writeIORef (popPath pop) (take d path ++ [i])
              writeIORef (popHot pop) (Just (d + 1, j))
              queueDraw w
            [] -> pure ()
        _ -> pure ()
    Nothing -> pure ()

popActivate :: Widget -> Pop -> IO ()
popActivate w pop = do
  path <- readIORef (popPath pop)
  hot <- readIORef (popHot pop)
  case hot of
    Just (d, i) ->
      case entryAt (entriesAt (popEntries pop) path d) i of
        Just (Command _ act) -> do
          closePop w pop
          act
        Just (Submenu _ _) -> popRight w pop
        _ -> pure ()
    Nothing -> pure ()

snapPop :: Widget -> Pop -> IO RenderNode
snapPop w pop = do
  geom <- layoutPop pop
  path <- readIORef (popPath pop)
  hot <- readIORef (popHot pop)
  (font, fs, _) <- popMetrics
  Rect _ _ rw rh <- getAllocation w
  let mode = case path of
        i : _ -> Live (Just i) []
        [] -> Live Nothing []
      fills = map (\r -> Fill r menuBg) (gPanels geom)
      rows = concatMap (slotNodes font fs mode hot) (gSlots geom)
      strokes = map (\r -> Stroke r (edges 1) borderColor) (gPanels geom)
  pure
    (Clip
      (Rect 0 0 (max 0 rw) (max 0 rh))
      (Forest (fills ++ rows ++ strokes)))

layoutPop :: Pop -> IO Geom
layoutPop pop = do
  (font, fs, rowH) <- popMetrics
  (ox, oy) <- readIORef (popOrigin pop)
  path <- readIORef (popPath pop)
  Rect _ _ hostW hostH <- readIORef (popHost pop)
  let entries = popEntries pop
      (pw, ph) = panelBox font fs rowH entries
      x = clamp ox pw hostW
      y = clamp oy ph hostH
      (rect, slots0) = fillPanel rowH x y pw ph entries 0
      (moreR, moreS) = openTail font fs rowH hostW hostH rect slots0 entries path
  pure (Geom rowH (slots0 ++ moreS) (rect : moreR))

openTail
  :: Font
  -> Int
  -> Int
  -> Int
  -> Int
  -> Rect
  -> [Slot]
  -> [Entry]
  -> [Int]
  -> ([Rect], [Slot])
openTail font fs rowH hostW hostH rect slots entries path =
  case path of
    [] -> ([], [])
    j : js ->
      case entryAt entries j of
        Just (Submenu _ cs) ->
          let sr = case [sRect s | s <- slots, sDepth s == 0, sIndex s == j] of
                r : _ -> r
                [] -> rect
              (cw, _) = panelBox font fs rowH cs
              nx0 = rectX rect + rectW rect - 3
              nx =
                if nx0 + cw <= max 1 hostW
                  then nx0
                  else rectX rect - cw + 3
          in cascade font fs rowH hostW hostH nx (rectY sr) cs js 1
        _ -> ([], [])

popMetrics :: IO (Font, Int, Int)
popMetrics = do
  font <- requireFont
  let fs = 15
      rowH = max 1 (tlHeight (layoutText font fs (-1) "Ag")) + 8
  pure (font, fs, rowH)

entriesAt :: [Entry] -> [Int] -> Int -> [Entry]
entriesAt es _ n | n <= 0 = es
entriesAt es path n = go es path n
  where
    go _ [] _ = []
    go cs (j : js) d
      | d <= 1 = kids cs j
      | otherwise = go (kids cs j) js (d - 1)
