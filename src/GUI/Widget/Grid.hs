module GUI.Widget.Grid
  ( new
  , attach
  , setColumnHomogeneous
  , setRowHomogeneous
  ) where

import Control.Monad (filterM)
import Data.IORef
import Data.List (elemIndex, sortOn)
import GUI.Style
import GUI.Types
import GUI.Widget
import System.IO.Unsafe (unsafePerformIO)

data Grid = Grid
  { gridSlots :: !(IORef [Slot])
  , gridColHomo :: !(IORef Bool)
  , gridRowHomo :: !(IORef Bool)
  , gridColSpacing :: !Int
  , gridRowSpacing :: !Int
  }

data Slot = Slot
  { slotWidget :: !Widget
  , slotCol :: !Int
  , slotRow :: !Int
  , slotW :: !Int
  , slotH :: !Int
  }

data Spec = Spec
  { specPos :: !Int
  , specSpan :: !Int
  , specMin :: !Int
  , specNat :: !Int
  , specExpand :: !Bool
  }

type Track = (Int, Int, Bool)

-- Column spacing, then row spacing, in logical pixels.
new :: Int -> Int -> IO Widget
new colSpacing rowSpacing = do
  g <-
    Grid
      <$> newIORef []
      <*> newIORef False
      <*> newIORef False
      <*> pure (max 0 colSpacing)
      <*> pure (max 0 rowSpacing)
  w <- newWidget (\_ -> gridOps g) defaultStyle
  modifyIORef' grids ((w, g) :)
  pure w

-- Column, row, column span, and row span. The origin is clamped at zero
-- and a span below one becomes one.
attach :: Widget -> Widget -> Int -> Int -> Int -> Int -> IO ()
attach grid child column row width height = do
  g <- requireGrid grid
  let slot =
        Slot
          { slotWidget = child
          , slotCol = max 0 column
          , slotRow = max 0 row
          , slotW = max 1 width
          , slotH = max 1 height
          }
  modifyIORef' (gridSlots g) $ \xs ->
    slot : filter (not . sameWidget child . slotWidget) xs
  addChild grid child

setColumnHomogeneous :: Widget -> Bool -> IO ()
setColumnHomogeneous grid v = do
  g <- requireGrid grid
  writeIORef (gridColHomo g) v
  queueDraw grid

setRowHomogeneous :: Widget -> Bool -> IO ()
setRowHomogeneous grid v = do
  g <- requireGrid grid
  writeIORef (gridRowHomo g) v
  queueDraw grid

gridOps :: Grid -> WidgetOps
gridOps g =
  noopOps
    { opMeasure = \w orient forSize -> measure w g orient forSize
    , opPlace = \w rect -> place w g rect
    }

measure :: Widget -> Grid -> Orientation -> Int -> IO SizeRequest
measure w g orient forSize = do
  st <- getStyle w
  slots <- liveSlots w g
  tracks <- tracksFor w g orient forSize slots
  let spacing = spacingOf g orient
      extra = outerExtra st orient
      gaps = spacing * max 0 (length tracks - 1)
      mn = sum (map trackMin tracks) + gaps
      nat = sum (map trackNat tracks) + gaps
  pure (SizeRequest (mn + extra) (max mn nat + extra))

place :: Widget -> Grid -> Rect -> IO ()
place w g rect@(Rect _ _ rw rh) = do
  setAllocation w rect
  st <- getStyle w
  present <- presentSlots w g
  mapM_
    ( \s -> do
        vis <- stateVisible <$> readState (slotWidget s)
        if vis
          then pure ()
          else widgetPlace (slotWidget s) (Rect 0 0 0 0)
    )
    present
  slots <- liveSlots w g
  colHomo <- readIORef (gridColHomo g)
  rowHomo <- readIORef (gridRowHomo g)
  let colSp = gridColSpacing g
      rowSp = gridRowSpacing g
      Rect cx cy cw ch = contentRect st rw rh
  cols <- trackRequests Horizontal colSp colHomo slots (const (-1))
  let colSizes = allocate colSp cw cols
      cross slot = spanLen colSizes colSp (slotCol slot) (slotW slot)
  rows <- trackRequests Vertical rowSp rowHomo slots cross
  let rowSizes = allocate rowSp ch rows
  mapM_ (placeSlot cx cy colSizes rowSizes colSp rowSp) slots

tracksFor :: Widget -> Grid -> Orientation -> Int -> [Slot] -> IO [Track]
tracksFor w g orient forSize slots = case orient of
  Horizontal -> do
    colHomo <- readIORef (gridColHomo g)
    trackRequests Horizontal (gridColSpacing g) colHomo slots (const (-1))
  Vertical -> do
    st <- getStyle w
    colHomo <- readIORef (gridColHomo g)
    rowHomo <- readIORef (gridRowHomo g)
    let colSp = gridColSpacing g
    cols <- trackRequests Horizontal colSp colHomo slots (const (-1))
    let colSizes =
          if forSize < 0
            then Nothing
            else
              Just
                ( allocate
                    colSp
                    (max 0 (forSize - outerExtra st Horizontal))
                    cols
                )
        cross slot = case colSizes of
          Nothing -> -1
          Just sz -> spanLen sz colSp (slotCol slot) (slotW slot)
    trackRequests Vertical (gridRowSpacing g) rowHomo slots cross

trackRequests
  :: Orientation -> Int -> Bool -> [Slot] -> (Slot -> Int) -> IO [Track]
trackRequests orient spacing homo slots crossOf = do
  infos <- mapM (slotInfo orient crossOf) slots
  let n = maximum (0 : map (\s -> specPos s + specSpan s) infos)
      zeros = replicate n 0
      ordered = sortOn specSpan infos
      mins = foldl' (\ts s -> bumpSize ts s specMin spacing) zeros ordered
      nats = foldl' (\ts s -> bumpSize ts s specNat spacing) zeros ordered
      exps = foldl' markExp (replicate n False) infos
      tracks = zipWith3 (\a b e -> (a, max a b, e)) mins nats exps
  pure (if homo then homogenize tracks else tracks)

slotInfo :: Orientation -> (Slot -> Int) -> Slot -> IO Spec
slotInfo orient crossOf slot = do
  let child = slotWidget slot
      (pos, across) = case orient of
        Horizontal -> (slotCol slot, slotW slot)
        Vertical -> (slotRow slot, slotH slot)
  req <- widgetMeasure child orient (crossOf slot)
  grows <- case orient of
    Horizontal -> getHExpand child
    Vertical -> getVExpand child
  let mn = max 0 (sizeMin req)
  pure
    Spec
      { specPos = pos
      , specSpan = across
      , specMin = mn
      , specNat = max mn (sizeNatural req)
      , specExpand = grows
      }

-- Minimum and natural sizes are solved separately, then a track's natural
-- size is raised to its minimum. A wider child adds only what its tracks
-- still lack. Smaller spans run first, and a leftover pixel goes to the
-- leading tracks of the span.
bumpSize :: [Int] -> Spec -> (Spec -> Int) -> Int -> [Int]
bumpSize sizes spec pick spacing =
  let sp = specSpan spec
      pos = specPos spec
      gap = spacing * max 0 (sp - 1)
      need = max 0 (pick spec - gap)
      have = sum (take sp (drop pos sizes))
      deficit = need - have
  in if deficit <= 0 || sp <= 0
       then sizes
       else addInts sizes pos sp deficit

markExp :: [Bool] -> Spec -> [Bool]
markExp flags spec
  | not (specExpand spec) = flags
  | otherwise =
      zipWith
        (\i f -> f || (i >= specPos spec && i < specPos spec + specSpan spec))
        [0 ..]
        flags

addInts :: [Int] -> Int -> Int -> Int -> [Int]
addInts sizes pos sp deficit =
  let q = deficit `div` sp
      r = deficit - q * sp
      bonus i =
        let p = i - pos
        in if p >= 0 && p < sp then q + (if p < r then 1 else 0) else 0
  in zipWith (\i v -> v + bonus i) [0 ..] sizes

homogenize :: [Track] -> [Track]
homogenize [] = []
homogenize tracks =
  let m = maximum (map trackMin tracks)
      n = maximum (map trackNat tracks)
  in replicate (length tracks) (m, max m n, True)

placeSlot :: Int -> Int -> [Int] -> [Int] -> Int -> Int -> Slot -> IO ()
placeSlot ox oy colSizes rowSizes colSp rowSp slot = do
  let x0 = ox + (positions colSp colSizes !! slotCol slot)
      y0 = oy + (positions rowSp rowSizes !! slotRow slot)
      cw = spanLen colSizes colSp (slotCol slot) (slotW slot)
      ch = spanLen rowSizes rowSp (slotRow slot) (slotH slot)
  placeInCell (slotWidget slot) x0 y0 cw ch

placeInCell :: Widget -> Int -> Int -> Int -> Int -> IO ()
placeInCell w x y cw ch = do
  st <- getStyle w
  reqW <- widgetMeasure w Horizontal ch
  reqH <- widgetMeasure w Vertical cw
  hAlign <- getHAlign w
  vAlign <- getVAlign w
  let m = styleMargin st
      (dx, dw) = aligned cw (edgeLeft m) (edgeRight m) (sizeNatural reqW) hAlign
      (dy, dh) = aligned ch (edgeTop m) (edgeBottom m) (sizeNatural reqH) vAlign
  widgetPlace w (Rect (x + dx) (y + dy) dw dh)

aligned :: Int -> Int -> Int -> Int -> Align -> (Int, Int)
aligned outer m0 m1 nat align =
  let used = case align of
        AlignFill -> outer
        _ -> min outer (max 0 nat)
      pos = case align of
        AlignCenter -> max 0 ((outer - used) `div` 2)
        AlignEnd -> max 0 (outer - used)
        _ -> 0
  in (pos + m0, max 0 (used - m0 - m1))

spanLen :: [Int] -> Int -> Int -> Int -> Int
spanLen sizes spacing pos across =
  sum (take across (drop pos sizes)) + spacing * max 0 (across - 1)

positions :: Int -> [Int] -> [Int]
positions spacing sizes =
  take (length sizes) (scanl (\p sz -> p + sz + spacing) 0 sizes)

allocate :: Int -> Int -> [Track] -> [Int]
allocate spacing available tracks
  | null tracks = []
  | otherwise = distribute spacing available tracks

distribute :: Int -> Int -> [Track] -> [Int]
distribute spacing available infos
  | null infos = []
  | otherwise =
      let gaps = spacing * max 0 (length infos - 1)
          budget = max 0 (available - gaps)
          mins = map trackMin infos
          nats = map trackNat infos
          exps = map trackExp infos
          totalMin = sum mins
          totalNat = sum nats
      in if budget <= totalMin
           then mins
           else if budget <= totalNat
             then grow mins nats budget
             else spread nats [i | (i, e) <- zip [0 ..] exps, e] (budget - totalNat)

grow :: [Int] -> [Int] -> Int -> [Int]
grow mins nats budget =
  let extra = max 0 (budget - sum mins)
      weights = zipWith (\n m -> max 0 (n - m)) nats mins
      wsum = sum weights
      raw =
        if wsum == 0
          then replicate (length mins) 0
          else [extra * w `div` wsum | w <- weights]
      deficit = extra - sum raw
      winners = [i | (i, wt) <- zip [0 ..] weights, wt > 0]
      raw' = foldl (\acc i -> addAt i acc) raw (take deficit winners)
  in zipWith (+) mins raw'

spread :: [Int] -> [Int] -> Int -> [Int]
spread base idxs extra
  | null idxs || extra <= 0 = base
  | otherwise =
      let k = length idxs
          q = extra `div` k
          r = extra - q * k
          bonus i = case elemIndex i idxs of
            Just p | p < r -> q + 1
            Just _ -> q
            Nothing -> 0
      in zipWith (+) base (map bonus [0 .. length base - 1])

addAt :: Int -> [Int] -> [Int]
addAt i = zipWith (\j v -> if j == i then v + 1 else v) [0 ..]

trackMin :: Track -> Int
trackMin (a, _, _) = a

trackNat :: Track -> Int
trackNat (_, b, _) = b

trackExp :: Track -> Bool
trackExp (_, _, e) = e

spacingOf :: Grid -> Orientation -> Int
spacingOf g Horizontal = gridColSpacing g
spacingOf g Vertical = gridRowSpacing g

presentSlots :: Widget -> Grid -> IO [Slot]
presentSlots w g = do
  slots <- readIORef (gridSlots g)
  kids <- getChildren w
  pure (filter (\s -> any (sameWidget (slotWidget s)) kids) slots)

liveSlots :: Widget -> Grid -> IO [Slot]
liveSlots w g = do
  slots <- presentSlots w g
  filterM shown slots
  where
    shown s = stateVisible <$> readState (slotWidget s)

requireGrid :: Widget -> IO Grid
requireGrid = requireWidget grids "HsGUI: not a grid"

{-# NOINLINE grids #-}
grids :: IORef [(Widget, Grid)]
grids = unsafePerformIO (newIORef [])
