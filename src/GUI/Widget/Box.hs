module GUI.Widget.Box
  ( new
  , append
  , Orientation (..)
  ) where

import Control.Monad (filterM)
import Data.List (elemIndex)
import GUI.Style
import GUI.Types
import GUI.Widget

new :: Orientation -> Int -> IO Widget
new orient spacing =
  newWidget
    (\w -> noopOps
      { opMeasure = measureBox w orient spacing
      , opPlace = placeBox w orient spacing
      })
    defaultStyle

append :: Widget -> Widget -> IO ()
append = addChild

measureBox :: Widget -> Orientation -> Int -> Widget -> Orientation -> Int -> IO SizeRequest
measureBox w boxOrient spacing _ orient forSize = do
  st <- getStyle w
  kids <- liveChildren w
  let extra = outerExtra st orient
      cross = if boxOrient == Horizontal then Vertical else Horizontal
  if orient == boxOrient
    then do
      let crossBudget =
            if forSize < 0 then -1 else max 0 (forSize - outerExtra st cross)
      reqs <- mapM (\k -> widgetMeasure k orient crossBudget) kids
      let gaps = spacing * max 0 (length kids - 1)
          mn = sum (map sizeMin reqs) + gaps
          nat = sum (map sizeNatural reqs) + gaps
      pure (SizeRequest (mn + extra) (max mn nat + extra))
    else do
      reqs <- mapM (\k -> widgetMeasure k orient (-1)) kids
      let mn = maximum (0 : map sizeMin reqs)
          nat = maximum (0 : map sizeNatural reqs)
      pure (SizeRequest (mn + extra) (max mn nat + extra))

placeBox :: Widget -> Orientation -> Int -> Widget -> Rect -> IO ()
placeBox w orient spacing _ rect@(Rect _ _ rw rh) = do
  setAllocation w rect
  st <- getStyle w
  kids <- liveChildren w
  let Rect cx cy cw ch = contentRect st rw rh
  if null kids
    then pure ()
    else if orient == Horizontal
      then runAxis kids spacing True cx cy cw ch
      else runAxis kids spacing False cx cy cw ch

runAxis :: [Widget] -> Int -> Bool -> Int -> Int -> Int -> Int -> IO ()
runAxis kids spacing horizontal ox oy cw ch = do
  let primaryAvail = if horizontal then cw else ch
      crossAvail = if horizontal then ch else cw
      primaryO = if horizontal then Horizontal else Vertical
      crossO = if horizontal then Vertical else Horizontal
  infos <- mapM (info primaryO crossAvail horizontal) kids
  let outers = distribute spacing primaryAvail infos
  _ <- foldlStep 0 (zip kids outers) $ \cursor (k, outerP) -> do
    placeOne k horizontal crossO ox oy cursor outerP crossAvail
    pure (cursor + outerP + spacing)
  pure ()

info :: Orientation -> Int -> Bool -> Widget -> IO (Int, Int, Bool)
info primaryO crossBudget horizontal k = do
  req <- widgetMeasure k primaryO crossBudget
  grows <- if horizontal then getHExpand k else getVExpand k
  pure (sizeMin req, sizeNatural req, grows)

placeOne :: Widget -> Bool -> Orientation -> Int -> Int -> Int -> Int -> Int -> IO ()
placeOne k horizontal crossO ox oy cursor outerP crossAvail = do
  st <- getStyle k
  reqC <- widgetMeasure k crossO outerP
  align <- if horizontal then getVAlign k else getHAlign k
  let m = styleMargin st
      (mStart, mEnd, mC0, mC1) =
        if horizontal
          then (edgeLeft m, edgeRight m, edgeTop m, edgeBottom m)
          else (edgeTop m, edgeBottom m, edgeLeft m, edgeRight m)
      natC = sizeNatural reqC
      outerC = case align of
        AlignFill -> crossAvail
        _ -> min crossAvail natC
      posC = case align of
        AlignCenter -> max 0 ((crossAvail - outerC) `div` 2)
        AlignEnd -> max 0 (crossAvail - outerC)
        _ -> 0
      allocP = max 0 (outerP - mStart - mEnd)
      allocC = max 0 (outerC - mC0 - mC1)
      posP = cursor + mStart
      posCross = posC + mC0
      rect =
        if horizontal
          then Rect (ox + posP) (oy + posCross) allocP allocC
          else Rect (ox + posCross) (oy + posP) allocC allocP
  widgetPlace k rect

distribute :: Int -> Int -> [(Int, Int, Bool)] -> [Int]
distribute spacing available infos
  | null infos = []
  | otherwise =
      let gaps = spacing * max 0 (length infos - 1)
          budget = max 0 (available - gaps)
          mins = map (\(a, _, _) -> a) infos
          nats = map (\(_, a, _) -> a) infos
          exps = map (\(_, _, e) -> e) infos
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
      winners = [i | (i, w) <- zip [0 ..] weights, w > 0]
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

-- A hidden child stays parented, but the next layout gives it no space.
liveChildren :: Widget -> IO [Widget]
liveChildren w = do
  kids <- getChildren w
  filterM shown kids
  where
    shown k = stateVisible <$> readState k

foldlStep :: a -> [b] -> (a -> b -> IO a) -> IO a
foldlStep z [] _ = pure z
foldlStep z (x : xs) f = do
  z' <- f z x
  foldlStep z' xs f
