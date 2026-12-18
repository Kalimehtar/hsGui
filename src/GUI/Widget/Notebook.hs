module GUI.Widget.Notebook
  ( TabStyle (..)
  , plainTabs
  , closableTabs
  , new
  , setTabStyle
  , getTabStyle
  , appendPage
  , removePage
  , setCurrent
  , getCurrent
  , setTabText
  , onSwitch
  , onClose
  ) where

import Control.Monad (forM_, unless, when)
import Data.IORef
import Data.List (zip4)
import qualified Data.Text as T
import GUI.Dispatch (focusInside, releaseFocus)
import GUI.Style
import GUI.Text.Font
import GUI.Text.Layout
import GUI.Types
import GUI.Widget
import System.IO.Unsafe (unsafePerformIO)

-- One visible page under a row of tabs. The other pages stay children so
-- they keep their state, but they are hidden and placed on an empty rect.
data Page = Page
  { pageTitle :: !T.Text
  , pageChild :: !Widget
  }

-- How the tab row is drawn. `tabClosable` puts a close button on every tab.
data TabStyle = TabStyle
  { tabClosable :: !Bool
  }
  deriving (Eq, Show)

plainTabs :: TabStyle
plainTabs = TabStyle False

closableTabs :: TabStyle
closableTabs = TabStyle True

data Nb = Nb
  { nbPages :: !(IORef [Page])
  , nbCurrent :: !(IORef Int)
  , nbSwitch :: !(IORef [Int -> IO ()])
  , nbStyle :: !(IORef TabStyle)
  , nbClose :: !(IORef [Int -> IO Bool])
  }

data TabLayout = TabLayout
  { layBar :: !Int
  , layCx :: !Int
  , layCy :: !Int
  , layCw :: !Int
  , layFs :: !Int
  , layVar :: !FontVariant
  , layFg :: !Color
  , layTitles :: ![T.Text]
  , layRects :: ![Rect]
  , layCloses :: ![Rect]
  }

tabGap :: Int
tabGap = 2

tabPadX :: Int
tabPadX = 8

tabPadY :: Int
tabPadY = 4

tabIdle :: Color
tabIdle = Color 235 233 231 255

tabActive :: Color
tabActive = Color 255 255 255 255

tabBorder :: Color
tabBorder = Color 190 185 180 255

notebookStyle :: Style
notebookStyle = defaultStyle
  { styleBg = Color 0 0 0 0
  , styleFg = Color 46 52 54 255
  , styleFontSize = 15
  }

new :: IO Widget
new = do
  nb <-
    Nb
      <$> newIORef []
      <*> newIORef 0
      <*> newIORef []
      <*> newIORef plainTabs
      <*> newIORef []
  w <- newWidget (\self -> notebookOps self nb) notebookStyle
  modifyIORef' notebooks ((w, nb) :)
  pure w

setTabStyle :: Widget -> TabStyle -> IO ()
setTabStyle w style = do
  nb <- require w
  writeIORef (nbStyle nb) style
  queueDraw w

getTabStyle :: Widget -> IO TabStyle
getTabStyle w = do
  nb <- require w
  readIORef (nbStyle nb)

-- Append a page and return its index. The first page becomes current.
appendPage :: Widget -> T.Text -> Widget -> IO Int
appendPage w title child = do
  nb <- require w
  pages <- readIORef (nbPages nb)
  let i = length pages
  writeIORef (nbPages nb) (pages ++ [Page title child])
  addChild w child
  if i == 0
    then apply w nb 0 False
    else setVisible child False
  pure i

-- Remove the page at an index. The current page moves to a neighbour.
removePage :: Widget -> Int -> IO ()
removePage w i = do
  nb <- require w
  pages <- readIORef (nbPages nb)
  case splitAt i pages of
    (pre, page : post) | i >= 0 -> do
      releaseFocus (pageChild page)
      removeChild w (pageChild page)
      writeIORef (nbPages nb) (pre ++ post)
      cur <- readIORef (nbCurrent nb)
      queueDraw w
      if null (pre ++ post)
        then writeIORef (nbCurrent nb) 0
        else do
          let n = length pre + length post
              i' = if i < cur then cur - 1 else min cur (n - 1)
          when (i' /= cur || i == cur) (apply w nb i' True)
    _ -> pure ()

setCurrent :: Widget -> Int -> IO ()
setCurrent w i = do
  nb <- require w
  cur <- readIORef (nbCurrent nb)
  pages <- readIORef (nbPages nb)
  let n = length pages
  when (n > 0) $ do
    let i' = max 0 (min (n - 1) i)
    when (i' /= cur) (apply w nb i' True)

getCurrent :: Widget -> IO Int
getCurrent w = do
  nb <- require w
  readIORef (nbCurrent nb)

setTabText :: Widget -> Int -> T.Text -> IO ()
setTabText w i title = do
  nb <- require w
  pages <- readIORef (nbPages nb)
  case splitAt i pages of
    (pre, Page _ child : post) | i >= 0 -> do
      writeIORef (nbPages nb) (pre ++ Page title child : post)
      queueDraw w
    _ -> pure ()

onSwitch :: Widget -> (Int -> IO ()) -> IO ()
onSwitch w act = do
  nb <- require w
  modifyIORef' (nbSwitch nb) (++ [act])

-- Runs before a close button removes the page. `истина` keeps the page.
onClose :: Widget -> (Int -> IO Bool) -> IO ()
onClose w act = do
  nb <- require w
  modifyIORef' (nbClose nb) (++ [act])

apply :: Widget -> Nb -> Int -> Bool -> IO ()
apply w nb i notify = do
  pages <- readIORef (nbPages nb)
  let n = length pages
  when (n > 0 && i >= 0 && i < n) $ do
    writeIORef (nbCurrent nb) i
    forM_ (zip [0 ..] pages) $ \(k, p) ->
      setVisible (pageChild p) (k == i)
    rect <- getAllocation w
    place w nb rect
    queueDraw w
    focusInside (pageChild (pages !! i))
    when notify (fire nb i)

fire :: Nb -> Int -> IO ()
fire nb i = do
  hs <- readIORef (nbSwitch nb)
  mapM_ (\h -> h i) hs

notebookOps :: Widget -> Nb -> WidgetOps
notebookOps w nb = WidgetOps
  { opMeasure = \_ orient forSize -> measure w nb orient forSize
  , opPlace = \_ rect -> place w nb rect
  , opSnapshot = \_ -> snapshot w nb
  , opEvent = \_ ev -> onEvent w nb ev
  , opPrePress = \_ _ _ -> pure False
  }

measure :: Widget -> Nb -> Orientation -> Int -> IO SizeRequest
measure w nb orient forSize = do
  st <- getStyle w
  pages <- readIORef (nbPages nb)
  closable <- tabClosable <$> readIORef (nbStyle nb)
  font <- requireFont
  let fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      titles = map pageTitle pages
      bar = tabBarHeight face fs titles
      tabsW = tabRowWidth closable face fs titles
      extra = outerExtra st orient
      cross = if orient == Vertical then Horizontal else Vertical
      budget
        | forSize < 0 = -1
        | otherwise = max 0 (forSize - outerExtra st cross)
  reqs <- mapM (\p -> widgetMeasure (pageChild p) orient budget) pages
  let pageMin = maximum (0 : map sizeMin reqs)
      pageNat = maximum (0 : map sizeNatural reqs)
  pure $
    if orient == Horizontal
      then SizeRequest (pageMin + extra) (max pageNat tabsW + extra)
      else SizeRequest (pageMin + bar + extra) (pageNat + bar + extra)

place :: Widget -> Nb -> Rect -> IO ()
place w nb rect@(Rect _ _ rw rh) = do
  setAllocation w rect
  st <- getStyle w
  pages <- readIORef (nbPages nb)
  cur <- readIORef (nbCurrent nb)
  closable <- tabClosable <$> readIORef (nbStyle nb)
  font <- requireFont
  let Rect cx cy cw ch = contentRect st rw rh
      fs = max 1 (styleFontSize st)
      titles = map pageTitle pages
      (bar, _) = tabGeometry closable (font) fs cw titles
      pageRect = Rect cx (cy + bar) cw (max 0 (ch - bar))
  forM_ (zip [0 ..] pages) $ \(i, p) ->
    widgetPlace (pageChild p) (if i == cur then pageRect else Rect 0 0 0 0)

snapshot :: Widget -> Nb -> IO RenderNode
snapshot w nb = do
  cur <- readIORef (nbCurrent nb)
  lay <- layout w nb
  let fs = layFs lay
      var = layVar lay
      fg = layFg lay
      idle =
        [ nodes
        | (i, r, c, t) <- zip4 [0 ..] (layRects lay) (layCloses lay) (layTitles lay)
        , i /= cur
        , nodes <- tabNodes False fs var fg r c t
        ]
      active =
        [ nodes
        | (i, r, c, t) <- zip4 [0 ..] (layRects lay) (layCloses lay) (layTitles lay)
        , i == cur
        , nodes <- tabNodes True fs var fg r c t
        ]
      rule = separator (layCx lay) (layCy lay) (layCw lay) (layBar lay)
  paintChrome (idle ++ rule ++ active) w

onEvent :: Widget -> Nb -> Event -> IO Bool
onEvent w nb ev = do
  sens <- stateSensitive <$> readState w
  if not sens
    then pure False
    else case ev of
      EvPointerButton LeftButton Press x y -> clickTab w nb x y
      _ -> pure False

clickTab :: Widget -> Nb -> Int -> Int -> IO Bool
clickTab w nb x y = do
  lay <- layout w nb
  case [i | (i, r) <- zip [0 ..] (layCloses lay), rectContains r x y] of
    i : _ -> do
      requestClose w i
      pure True
    [] -> case [i | (i, r) <- zip [0 ..] (layRects lay), rectContains r x y] of
      i : _ -> do
        setCurrent w i
        pure True
      [] -> pure False

requestClose :: Widget -> Int -> IO ()
requestClose w i = do
  nb <- require w
  pages <- readIORef (nbPages nb)
  when (i >= 0 && i < length pages) $ do
    hs <- readIORef (nbClose nb)
    veto <- vetoClose hs i
    unless veto (removePage w i)

vetoClose :: [Int -> IO Bool] -> Int -> IO Bool
vetoClose [] _ = pure False
vetoClose (h : hs) i = do
  v <- h i
  if v then pure True else vetoClose hs i

layout :: Widget -> Nb -> IO TabLayout
layout w nb = do
  st <- getStyle w
  pages <- readIORef (nbPages nb)
  closable <- tabClosable <$> readIORef (nbStyle nb)
  font <- requireFont
  Rect _ _ rw rh <- getAllocation w
  let Rect cx cy cw _ = contentRect st rw rh
      fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      titles = map pageTitle pages
      (bar, widths) = tabGeometry closable face fs cw titles
      rects = stackRects cx cy bar widths
  pure TabLayout
    { layBar = bar
    , layCx = cx
    , layCy = cy
    , layCw = cw
    , layFs = fs
    , layVar = styleVariant st
    , layFg = styleFg st
    , layTitles = titles
    , layRects = rects
    , layCloses = map (closeBox closable) rects
    }

tabBarHeight :: Font -> Int -> [T.Text] -> Int
tabBarHeight _ _ [] = 0
tabBarHeight font fs _ =
  max 1 (tlLineHeight (layoutText font fs (-1) (T.pack "x"))) + tabPadY * 2

closeSize :: Int
closeSize = 12

closeGap :: Int
closeGap = 4

tabNatural :: Bool -> Font -> Int -> T.Text -> Int
tabNatural closable font fs title =
  let textW = tlWidth (layoutText font fs (-1) title)
      extra = if closable then closeGap + closeSize else 0
  in max (tabPadX * 2 + extra) (textW + tabPadX * 2 + extra)

tabRowWidth :: Bool -> Font -> Int -> [T.Text] -> Int
tabRowWidth closable font fs titles =
  let ws = map (tabNatural closable font fs) titles
      gaps = tabGap * max 0 (length ws - 1)
  in sum ws + gaps

tabGeometry :: Bool -> Font -> Int -> Int -> [T.Text] -> (Int, [Int])
tabGeometry closable font fs width titles =
  ( tabBarHeight font fs titles
  , shareWidths width (map (tabNatural closable font fs) titles)
  )

closeBox :: Bool -> Rect -> Rect
closeBox False _ = Rect 0 0 0 0
closeBox True (Rect x y w h)
  | w < closeSize + tabPadX || h < closeSize = Rect 0 0 0 0
  | otherwise =
      let cx = x + w - tabPadX - closeSize
          cy = y + max 0 ((h - closeSize) `div` 2)
      in Rect cx cy closeSize closeSize

-- Natural widths when they fit. Otherwise each tab gets an equal share
-- of the content width, so every title stays clickable.
shareWidths :: Int -> [Int] -> [Int]
shareWidths avail naturals
  | null naturals = []
  | avail <= 0 = replicate (length naturals) 0
  | row <= avail = naturals
  | otherwise = squeezed
  where
    n = length naturals
    gaps = tabGap * max 0 (n - 1)
    row = sum naturals + gaps
    room = max 0 (avail - gaps)
    base = room `div` n
    extra = room - base * n
    squeezed = zipWith pad [0 ..] naturals
    pad i _ = base + if i < extra then 1 else 0

stackRects :: Int -> Int -> Int -> [Int] -> [Rect]
stackRects _ _ _ [] = []
stackRects x y h (tw : rest) =
  Rect x y tw h : stackRects (x + tw + tabGap) y h rest

separator :: Int -> Int -> Int -> Int -> [RenderNode]
separator cx cy cw bar
  | bar <= 0 || cw <= 0 = []
  | otherwise = [Fill (Rect cx (cy + bar - 1) cw 1) tabBorder]

tabNodes
  :: Bool -> Int -> FontVariant -> Color -> Rect -> Rect -> T.Text -> [RenderNode]
tabNodes current fs var fg (Rect x y w h) close title =
  let bg = if current then tabActive else tabIdle
      border = if current then Edges 1 1 0 1 else edges 1
      accent =
        [ Fill (Rect (x + 1) (y + 1) (max 0 (w - 2)) 2) accentColor
        | current && w > 2 && h > 2
        ]
      Rect cx _ cw _ = close
      textRight = if cw > 0 then cx - closeGap else x + w - tabPadX
      label =
        Clip
          (Rect (x + tabPadX) y (max 0 (textRight - x - tabPadX)) h)
          (TextAt (x + tabPadX) (y + tabPadY) (-1) fs fg title False var)
  in [Fill (Rect x y w h) bg, Stroke (Rect x y w h) border tabBorder]
      ++ accent
      ++ label
      : closeNodes close

closeNodes :: Rect -> [RenderNode]
closeNodes (Rect x y w h)
  | w <= 0 || h <= 0 = []
  | otherwise =
      let fg = Color 120 60 55 255
          m = 3
          n = max 0 (min (w - 2 * m) (h - 2 * m) - 1)
          x0 = x + m
          y0 = y + m
      in Fill (Rect x y w h) (Color 226 220 218 255)
          : [ Fill (Rect (x0 + i) (y0 + i) 1 1) fg | i <- [0 .. n] ]
          ++ [ Fill (Rect (x0 + n - i) (y0 + i) 1 1) fg | i <- [0 .. n] ]

{-# NOINLINE notebooks #-}
notebooks :: IORef [(Widget, Nb)]
notebooks = unsafePerformIO (newIORef [])

require :: Widget -> IO Nb
require w = requireWidget notebooks "HsGUI: not a notebook" w
