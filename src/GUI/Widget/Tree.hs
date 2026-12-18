module GUI.Widget.Tree
  ( Node
  , TreeItem (..)
  , new
  , setItems
  , insert
  , remove
  , clear
  , setText
  , getText
  , setExpanded
  , getExpanded
  , select
  , getSelected
  , getParent
  , getChildren
  , getRoots
  , onSelect
  , onExpand
  , onActivate
  ) where

import Control.Monad (unless, when)
import Data.IORef
import Data.List (findIndex)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)
import GUI.Dispatch (focusWidget)
import GUI.Style
import GUI.Text.Font
import GUI.Text.Layout
import GUI.Types
import GUI.Widget hiding (getChildren, getParent)
import System.IO.Unsafe (unsafePerformIO)

-- Identity of one row. It stays valid until that row is removed or the
-- whole tree is replaced with `setItems`.
newtype Node = Node Int
  deriving (Eq, Ord, Show)

-- A row and the rows nested under it. An empty child list is a leaf.
data TreeItem = TreeItem !T.Text ![TreeItem]
  deriving (Eq, Show)

data TNode = TNode
  { tnId :: !Int
  , tnText :: !T.Text
  , tnOpen :: !Bool
  , tnBranch :: !Bool
  , tnKids :: ![TNode]
  }

data Row = Row
  { rowNode :: !Int
  , rowText :: !T.Text
  , rowDepth :: !Int
  , rowBranch :: !Bool
  , rowOpen :: !Bool
  }

data Hold = HoldNone | HoldThumb !Int | HoldTrack

data Tr = Tr
  { trRoots :: !(IORef [TNode])
  , trNext :: !(IORef Int)
  , trSel :: !(IORef (Maybe Int))
  , trHover :: !(IORef (Maybe Int))
  , trScroll :: !(IORef Int)
  , trPend :: !(IORef Double)
  , trHold :: !(IORef Hold)
  , trOnSel :: !(IORef [Maybe Node -> IO ()])
  , trOnOpen :: !(IORef [Node -> Bool -> IO ()])
  , trOnAct :: !(IORef [Node -> IO ()])
  , trClick :: !(IORef (Maybe (Int, Double)))
  }

data Geom = Geom
  { gX :: !Int
  , gY :: !Int
  , gW :: !Int
  , gH :: !Int
  , gRow :: !Int
  , gFs :: !Int
  , gScroll :: !Int
  , gContent :: !Int
  , gBar :: !Bool
  , gTrackX :: !Int
  }

new :: IO Widget
new = do
  tr <-
    Tr
      <$> newIORef []
      <*> newIORef 1
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef 0
      <*> newIORef 0
      <*> newIORef HoldNone
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef Nothing
  w <- newWidget (\self -> treeOps self tr) treeStyle
  modifyIORef' trees ((w, tr) :)
  setCanFocus w True
  pure w

-- Replace every row. Nodes start collapsed, and previous `Node` values expire.
setItems :: Widget -> [TreeItem] -> IO ()
setItems w items = do
  tr <- require w
  roots <- mapM (build tr) items
  had <- readIORef (trSel tr)
  writeIORef (trRoots tr) roots
  writeIORef (trSel tr) Nothing
  writeIORef (trHover tr) Nothing
  writeIORef (trScroll tr) 0
  refresh w tr
  when (had /= Nothing) (fire (trOnSel tr) Nothing)

-- Append a row under a parent. `Nothing` appends at the root.
-- The last flag draws an expander before any children exist, so a folder
-- can be filled from `onExpand`.
insert :: Widget -> Maybe Node -> T.Text -> Bool -> IO Node
insert w parent text branch = do
  tr <- require w
  i <- fresh tr
  let node = TNode i text False branch []
  roots <- readIORef (trRoots tr)
  case parent of
    Nothing -> writeIORef (trRoots tr) (roots ++ [node])
    Just (Node p)
      | contains p roots -> writeIORef (trRoots tr) (addKid p node roots)
      | otherwise -> fail "HsGUI: no such tree node"
  refresh w tr
  pure (Node i)

remove :: Widget -> Node -> IO ()
remove w (Node i) = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  let roots' = deleteNode i roots
  sel <- readIORef (trSel tr)
  writeIORef (trRoots tr) roots'
  case sel of
    Just s | not (contains s roots') -> do
      writeIORef (trSel tr) Nothing
      refresh w tr
      fire (trOnSel tr) Nothing
    _ -> refresh w tr

clear :: Widget -> IO ()
clear w = setItems w []

setText :: Widget -> Node -> T.Text -> IO ()
setText w (Node i) text = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  when (contains i roots) $ do
    writeIORef (trRoots tr) (updateNode i (\n -> n { tnText = text }) roots)
    refresh w tr

getText :: Widget -> Node -> IO T.Text
getText w (Node i) = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  pure $ maybe T.empty tnText (findNode i roots)

setExpanded :: Widget -> Node -> Bool -> IO ()
setExpanded w (Node i) open = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  case findNode i roots of
    Just n | tnOpen n /= open -> do
      writeIORef (trRoots tr) (updateNode i (\x -> x { tnOpen = open }) roots)
      reveal w tr i
      fire2 (trOnOpen tr) (Node i) open
      refresh w tr
    _ -> pure ()

getExpanded :: Widget -> Node -> IO Bool
getExpanded w (Node i) = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  pure $ maybe False tnOpen (findNode i roots)

select :: Widget -> Node -> IO ()
select w (Node i) = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  when (contains i roots) (choose w tr i)

getSelected :: Widget -> IO (Maybe Node)
getSelected w = do
  tr <- require w
  fmap Node <$> readIORef (trSel tr)

getParent :: Widget -> Node -> IO (Maybe Node)
getParent w (Node i) = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  pure (Node <$> parentOf i roots)

getChildren :: Widget -> Node -> IO [Node]
getChildren w (Node i) = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  pure $ case findNode i roots of
    Just n -> map (Node . tnId) (tnKids n)
    Nothing -> []

getRoots :: Widget -> IO [Node]
getRoots w = do
  tr <- require w
  roots <- readIORef (trRoots tr)
  pure (map (Node . tnId) roots)

-- The argument is the new selection, or `Nothing` when it is cleared.
onSelect :: Widget -> (Maybe Node -> IO ()) -> IO ()
onSelect w act = do
  tr <- require w
  modifyIORef' (trOnSel tr) (++ [act])

-- Fired after a row opens or closes. The boolean is the new state.
onExpand :: Widget -> (Node -> Bool -> IO ()) -> IO ()
onExpand w act = do
  tr <- require w
  modifyIORef' (trOnOpen tr) (++ [act])

-- Fired for the selected row on Return, and for a leaf clicked again within
-- half a second. A branch is expanded or collapsed first.
onActivate :: Widget -> (Node -> IO ()) -> IO ()
onActivate w act = do
  tr <- require w
  modifyIORef' (trOnAct tr) (++ [act])

build :: Tr -> TreeItem -> IO TNode
build tr (TreeItem text kids) = do
  i <- fresh tr
  ns <- mapM (build tr) kids
  pure (TNode i text False (not (null ns)) ns)

fresh :: Tr -> IO Int
fresh tr = do
  i <- readIORef (trNext tr)
  writeIORef (trNext tr) (i + 1)
  pure i

treeOps :: Widget -> Tr -> WidgetOps
treeOps w tr = WidgetOps
  { opMeasure = \_ orient _ -> measure w tr orient
  , opPlace = setAllocation
  , opSnapshot = \_ -> snapshot w tr
  , opEvent = \_ ev -> onEvent w tr ev
  , opPrePress = \_ _ _ -> pure False
  }

treeStyle :: Style
treeStyle = defaultStyle
  { stylePadding = Edges 4 6 4 4
  , styleBorder = edges 1
  , styleBorderColor = Color 190 185 180 255
  , styleBg = Color 255 255 255 255
  , styleFg = Color 46 52 54 255
  , styleFontSize = 15
  }

rowPad :: Int
rowPad = 4

indent :: Int
indent = 16

gutter :: Int
gutter = 14

barW :: Int
barW = 10

barGap :: Int
barGap = 2

thumbMin :: Int
thumbMin = 16

selColor :: Color
selColor = Color 186 214 251 255

idleSel :: Color
idleSel = Color 220 218 216 255

rowHover :: Color
rowHover = Color 236 234 232 255

measure :: Widget -> Tr -> Orientation -> IO SizeRequest
measure w tr orient = do
  st <- getStyle w
  font <- requireFont
  roots <- readIORef (trRoots tr)
  let fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      line = max 1 (tlLineHeight (layoutText face fs (-1) (T.pack "x")))
      row = line + rowPad
      extra = outerExtra st orient
      shown = max 1 (length (visibleRows roots))
      natRows = max 4 (min 12 shown)
      wide = treeWidth face fs roots
  pure $
    if orient == Horizontal
      then SizeRequest (8 * fs + extra) (max (8 * fs) wide + extra)
      else SizeRequest (row + extra) (natRows * row + extra)

treeWidth :: Font -> Int -> [TNode] -> Int
treeWidth font fs = go 0
  where
    go _ [] = 0
    go d (n : ns) =
      let here = d * indent + gutter + tlWidth (layoutText font fs (-1) (tnText n)) + 8
      in max here (max (go (d + 1) (tnKids n)) (go d ns))

snapshot :: Widget -> Tr -> IO RenderNode
snapshot w tr = do
  st0 <- readState w
  st <- pure (stateStyle st0)
  g0 <- geom w tr
  scroll <- clampScroll tr g0
  roots <- readIORef (trRoots tr)
  sel <- readIORef (trSel tr)
  hov <- readIORef (trHover tr)
  Rect _ _ rw rh <- getAllocation w
  let g = g0 { gScroll = scroll }
      fg = if stateSensitive st0 then styleFg st else disabledFg
      borderC = focusBorder (stateFocused st0) st
      rows = visibleRows roots
      body =
        Clip
          (Rect (gX g) (gY g) (gW g) (gH g))
          (Forest
            (concat
              (zipWith
                (drawRow g (gFs g) (styleVariant st) fg (stateFocused st0) sel hov)
                [0 ..]
                rows)))
      bar = scrollBar g scroll
  pure (framed rw rh (styleBg st) (styleBorder st) borderC (body : bar))

drawRow
  :: Geom -> Int -> FontVariant -> Color -> Bool -> Maybe Int -> Maybe Int -> Int -> Row
  -> [RenderNode]
drawRow g fs var fg focused sel hov idx row
  | rowY + gRow g <= gY g || rowY >= gY g + gH g = []
  | otherwise = fill ++ mark ++ [label]
  where
    rowY = gY g + idx * gRow g - gScroll g
    fill
      | sel == Just (rowNode row) =
          [Fill (Rect (gX g) rowY (gW g) (gRow g)) (if focused then selColor else idleSel)]
      | hov == Just (rowNode row) = [Fill (Rect (gX g) rowY (gW g) (gRow g)) rowHover]
      | otherwise = []
    markX = gX g + rowDepth row * indent
    textX = markX + gutter
    textW = max 0 (gW g - (textX - gX g))
    mark
      | not (rowBranch row) = []
      | rowOpen row = downMark (markX + 4) (rowY + max 0 ((gRow g - 5) `div` 2)) fg
      | otherwise = rightMark (markX + 5) (rowY + max 0 ((gRow g - 5) `div` 2)) fg
    label =
      Clip
        (Rect textX rowY textW (gRow g))
        (TextAt textX (rowY + rowPad `div` 2) (-1) fs fg (rowText row) False var)

rightMark :: Int -> Int -> Color -> [RenderNode]
rightMark x y c =
  [ Fill (Rect (x + i) (y + i) 1 (5 - 2 * i)) c
  | i <- [0 .. 2]
  ]

downMark :: Int -> Int -> Color -> [RenderNode]
downMark x y c =
  [ Fill (Rect (x + i) (y + i) (5 - 2 * i) 1) c
  | i <- [0 .. 2]
  ]

onEvent :: Widget -> Tr -> Event -> IO Bool
onEvent w tr ev = do
  sens <- stateSensitive <$> readState w
  if not sens
    then pure False
    else case ev of
      EvPointerButton LeftButton Press x y -> press w tr x y
      EvPointerButton LeftButton Release _ _ -> do
        writeIORef (trHold tr) HoldNone
        pure True
      EvPointerMove x y -> move w tr x y >> pure True
      EvPointerLeave -> do
        writeIORef (trHover tr) Nothing
        writeIORef (trHold tr) HoldNone
        queueDraw w
        pure True
      EvKey Press KeyUp -> moveSel w tr (-1) >> pure True
      EvKey Press KeyDown -> moveSel w tr 1 >> pure True
      EvKey Press KeyLeft -> toLeft w tr >> pure True
      EvKey Press KeyRight -> toRight w tr >> pure True
      EvKey Press KeyHome -> endSel w tr True >> pure True
      EvKey Press KeyEnd -> endSel w tr False >> pure True
      EvKey Press KeyPageUp -> pageSel w tr (-1) >> pure True
      EvKey Press KeyPageDown -> pageSel w tr 1 >> pure True
      EvKey Press KeyReturn -> activate w tr >> pure True
      EvKey Press KeySpace -> toggleSel w tr >> pure True
      EvScroll unit amount -> scrollWheel w tr unit amount >> pure True
      _ -> pure False

press :: Widget -> Tr -> Int -> Int -> IO Bool
press w tr x y = do
  focusWidget w
  g <- geom w tr
  rows <- visibleRows <$> readIORef (trRoots tr)
  if onTrack g x y
    then do
      pressBar w tr g y
      pure True
    else do
      writeIORef (trHold tr) HoldNone
      case hitRow g rows y of
        Nothing -> pure True
        Just (_, row) -> do
          let markX = gX g + rowDepth row * indent
              onMark = rowBranch row && x >= markX && x < markX + gutter
          sel <- readIORef (trSel tr)
          choose w tr (rowNode row)
          when (onMark || (sel == Just (rowNode row) && rowBranch row)) $
            toggleId w tr (rowNode row)
          secondClick w tr row onMark
          pure True

-- A second press on the same leaf, soon after the first, opens it.
secondClick :: Widget -> Tr -> Row -> Bool -> IO ()
secondClick w tr row onMark = do
  now <- getMonotonicTime
  prev <- readIORef (trClick tr)
  let again = case prev of
        Just (i, t) -> i == rowNode row && now - t <= 0.5
        Nothing -> False
  if again && not onMark && not (rowBranch row)
    then do
      writeIORef (trClick tr) Nothing
      activate w tr
    else writeIORef (trClick tr) (Just (rowNode row, now))

move :: Widget -> Tr -> Int -> Int -> IO ()
move w tr x y = do
  hold <- readIORef (trHold tr)
  case hold of
    HoldThumb grab -> dragThumb w tr y grab
    HoldTrack -> pure ()
    HoldNone -> do
      g <- geom w tr
      rows <- visibleRows <$> readIORef (trRoots tr)
      let hov
            | onTrack g x y = Nothing
            | otherwise = rowNode . snd <$> hitRow g rows y
      old <- readIORef (trHover tr)
      when (hov /= old) $ do
        writeIORef (trHover tr) hov
        queueDraw w

moveSel :: Widget -> Tr -> Int -> IO ()
moveSel w tr dir = do
  rows <- visibleRows <$> readIORef (trRoots tr)
  unless (null rows) $ do
    sel <- readIORef (trSel tr)
    let cur = case sel >>= \i -> findIndex (\r -> rowNode r == i) rows of
          Just n -> n
          Nothing -> if dir < 0 then length rows else -1
        idx = min (length rows - 1) (max 0 (cur + dir))
    choose w tr (rowNode (rows !! idx))

pageSel :: Widget -> Tr -> Int -> IO ()
pageSel w tr dir = do
  g <- geom w tr
  rows <- visibleRows <$> readIORef (trRoots tr)
  unless (null rows) $ do
    sel <- readIORef (trSel tr)
    let step = pageRows g
        cur = case sel >>= \i -> findIndex (\r -> rowNode r == i) rows of
          Just n -> n
          Nothing -> if dir < 0 then length rows else -1
        idx = min (length rows - 1) (max 0 (cur + dir * step))
    choose w tr (rowNode (rows !! idx))

endSel :: Widget -> Tr -> Bool -> IO ()
endSel w tr toStart = do
  rows <- visibleRows <$> readIORef (trRoots tr)
  case rows of
    [] -> pure ()
    r : rest
      | toStart -> choose w tr (rowNode r)
      | otherwise -> choose w tr (rowNode (lastRow r rest))

lastRow :: Row -> [Row] -> Row
lastRow r [] = r
lastRow _ (r : rs) = lastRow r rs

toLeft :: Widget -> Tr -> IO ()
toLeft w tr = do
  sel <- readIORef (trSel tr)
  roots <- readIORef (trRoots tr)
  case sel >>= \i -> findNode i roots of
    Just n | isBranch n && tnOpen n -> setExpanded w (Node (tnId n)) False
    Just n -> case parentOf (tnId n) roots of
      Just p -> choose w tr p
      Nothing -> pure ()
    Nothing -> pure ()

toRight :: Widget -> Tr -> IO ()
toRight w tr = do
  sel <- readIORef (trSel tr)
  roots <- readIORef (trRoots tr)
  case sel >>= \i -> findNode i roots of
    Just n
      | isBranch n && not (tnOpen n) -> setExpanded w (Node (tnId n)) True
      | tnOpen n -> case tnKids n of
          k : _ -> choose w tr (tnId k)
          [] -> pure ()
    _ -> pure ()

toggleSel :: Widget -> Tr -> IO ()
toggleSel w tr = do
  sel <- readIORef (trSel tr)
  roots <- readIORef (trRoots tr)
  case sel >>= \i -> findNode i roots of
    Just n | isBranch n -> toggleId w tr (tnId n)
    _ -> pure ()

activate :: Widget -> Tr -> IO ()
activate w tr = do
  sel <- readIORef (trSel tr)
  roots <- readIORef (trRoots tr)
  case sel >>= \i -> findNode i roots of
    Nothing -> pure ()
    Just n -> do
      when (isBranch n) (setExpanded w (Node (tnId n)) (not (tnOpen n)))
      fire (trOnAct tr) (Node (tnId n))

toggleId :: Widget -> Tr -> Int -> IO ()
toggleId w tr i = do
  roots <- readIORef (trRoots tr)
  case findNode i roots of
    Just n -> setExpanded w (Node i) (not (tnOpen n))
    Nothing -> pure ()

choose :: Widget -> Tr -> Int -> IO ()
choose w tr i = do
  old <- readIORef (trSel tr)
  writeIORef (trSel tr) (Just i)
  reveal w tr i
  refresh w tr
  when (old /= Just i) (fire (trOnSel tr) (Just (Node i)))

reveal :: Widget -> Tr -> Int -> IO ()
reveal w tr i = do
  g <- geom w tr
  roots <- readIORef (trRoots tr)
  case findIndex (\r -> rowNode r == i) (visibleRows roots) of
    Nothing -> pure ()
    Just idx -> do
      let top = idx * gRow g
          bot = top + gRow g
          view = max 1 (gH g)
          old = gScroll g
          stepped
            | top < old = top
            | bot > old + view = bot - view
            | otherwise = old
      scrollTo w tr (clampToView g stepped)

scrollWheel :: Widget -> Tr -> ScrollUnit -> Int -> IO ()
scrollWheel w tr unit amount = do
  g <- geom w tr
  pend <- readIORef (trPend tr)
  let row = max 1 (gRow g)
      page = pageRows g * row
      exact = case unit of
        ScrollPixels -> fromIntegral amount :: Double
        ScrollLines -> fromIntegral amount * fromIntegral row / 120
        ScrollPages -> fromIntegral amount * fromIntegral page / 120
      total = pend + exact
      px = truncate total :: Int
  writeIORef (trPend tr) (total - fromIntegral px)
  when (px /= 0) (scrollBy w tr px)

scrollBy :: Widget -> Tr -> Int -> IO ()
scrollBy w tr dy = do
  g <- geom w tr
  old <- readIORef (trScroll tr)
  scrollTo w tr (clampToView g (old + dy))

scrollTo :: Widget -> Tr -> Int -> IO ()
scrollTo w tr s = do
  old <- readIORef (trScroll tr)
  when (s /= old) $ do
    writeIORef (trScroll tr) s
    queueDraw w

refresh :: Widget -> Tr -> IO ()
refresh w tr = do
  g <- geom w tr
  _ <- clampScroll tr g
  queueDraw w

geom :: Widget -> Tr -> IO Geom
geom w tr = do
  st <- getStyle w
  font <- requireFont
  roots <- readIORef (trRoots tr)
  scroll <- readIORef (trScroll tr)
  Rect _ _ rw rh <- getAllocation w
  let fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      line = max 1 (tlLineHeight (layoutText face fs (-1) (T.pack "x")))
      row = line + rowPad
      Rect cx cy cw ch = contentRect st rw rh
      fullH = length (visibleRows roots) * row
      showBar = fullH > ch && ch > 0 && cw > barW
      innerW = if showBar then max 0 (cw - barW - barGap) else cw
  pure
    Geom
      { gX = cx
      , gY = cy
      , gW = innerW
      , gH = ch
      , gRow = row
      , gFs = fs
      , gScroll = scroll
      , gContent = fullH
      , gBar = showBar
      , gTrackX = cx + cw - barW
      }

hitRow :: Geom -> [Row] -> Int -> Maybe (Int, Row)
hitRow g rows y
  | gRow g <= 0 || y < gY g || y >= gY g + gH g = Nothing
  | otherwise =
      let i = (y - gY g + gScroll g) `div` gRow g
      in if i >= 0 && i < length rows then Just (i, rows !! i) else Nothing

scrollLimit :: Geom -> (Int, Int)
scrollLimit g =
  let view = max 1 (gH g)
  in (view, max 0 (gContent g - view))

clampToView :: Geom -> Int -> Int
clampToView g n =
  let (_, limit) = scrollLimit g
  in min limit (max 0 n)

clampScroll :: Tr -> Geom -> IO Int
clampScroll tr g = do
  old <- readIORef (trScroll tr)
  let s = clampToView g old
  when (s /= old) (writeIORef (trScroll tr) s)
  pure s

pageRows :: Geom -> Int
pageRows g = max 1 ((gH g `div` max 1 (gRow g)) - 1)

thumbSpan :: Geom -> (Int, Int)
thumbSpan g =
  let (view, _) = scrollLimit g
      total = max view (gContent g)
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

pressBar :: Widget -> Tr -> Geom -> Int -> IO ()
pressBar w tr g y = do
  let ty = thumbTop g (gScroll g)
      (th, _) = thumbSpan g
  if y >= ty && y < ty + th
    then writeIORef (trHold tr) (HoldThumb (y - ty))
    else do
      writeIORef (trHold tr) HoldTrack
      scrollBy w tr (signum (y - ty) * pageRows g * gRow g)

dragThumb :: Widget -> Tr -> Int -> Int -> IO ()
dragThumb w tr y grab = do
  g <- geom w tr
  let (_, travel) = thumbSpan g
      top = min (gY g + travel) (max (gY g) (y - grab))
      rel = top - gY g
      (_, limit) = scrollLimit g
      s = if travel == 0 then 0 else rel * limit `div` travel
  scrollTo w tr s

visibleRows :: [TNode] -> [Row]
visibleRows = go 0
  where
    go _ [] = []
    go d (n : ns) =
      let here = Row (tnId n) (tnText n) d (isBranch n) (tnOpen n)
          below = if tnOpen n then go (d + 1) (tnKids n) else []
      in here : below ++ go d ns

isBranch :: TNode -> Bool
isBranch n = tnBranch n || not (null (tnKids n))

findNode :: Int -> [TNode] -> Maybe TNode
findNode _ [] = Nothing
findNode i (n : ns)
  | tnId n == i = Just n
  | otherwise = case findNode i (tnKids n) of
      Just x -> Just x
      Nothing -> findNode i ns

contains :: Int -> [TNode] -> Bool
contains i roots = case findNode i roots of
  Just _ -> True
  Nothing -> False

parentOf :: Int -> [TNode] -> Maybe Int
parentOf i = walk Nothing
  where
    walk _ [] = Nothing
    walk p (n : ns)
      | tnId n == i = p
      | otherwise = case walk (Just (tnId n)) (tnKids n) of
          Just x -> Just x
          Nothing -> walk p ns

updateNode :: Int -> (TNode -> TNode) -> [TNode] -> [TNode]
updateNode i f = map walk
  where
    walk n
      | tnId n == i = f n
      | otherwise = n { tnKids = updateNode i f (tnKids n) }

addKid :: Int -> TNode -> [TNode] -> [TNode]
addKid p node = updateNode p (\n -> n { tnKids = tnKids n ++ [node], tnBranch = True })

deleteNode :: Int -> [TNode] -> [TNode]
deleteNode i = concatMap go
  where
    go n
      | tnId n == i = []
      | otherwise = [n { tnKids = deleteNode i (tnKids n) }]

fire :: IORef [a -> IO ()] -> a -> IO ()
fire ref val = do
  hs <- readIORef ref
  mapM_ (\h -> h val) hs

fire2 :: IORef [a -> b -> IO ()] -> a -> b -> IO ()
fire2 ref a b = do
  hs <- readIORef ref
  mapM_ (\h -> h a b) hs

{-# NOINLINE trees #-}
trees :: IORef [(Widget, Tr)]
trees = unsafePerformIO (newIORef [])

require :: Widget -> IO Tr
require w = requireWidget trees "HsGUI: not a tree" w
