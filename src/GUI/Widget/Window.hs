module GUI.Widget.Window
  ( new
  , setChild
  , setTitle
  , setDefaultSize
  , present
  , onCloseRequest
  , requestClose
  , getTitle
  , getDefaultSize
  , attachSurface
  , consumeDamage
  , setMenuBar
  , setPopup
  , setContextPopup
  ) where

import Control.Monad (unless)
import Data.IORef
import qualified Data.Text as T
import GUI.Dispatch (focusFirst, releaseFocus, ungrabPointer)
import GUI.HostHooks (getHostHooks, hookShow)
import GUI.Platform (hostUsesCSD)
import GUI.Style
import GUI.Surface (Surface (..))
import GUI.Types
import GUI.Widget
import GUI.Widget.Header
import qualified GUI.Widget.Label as Label
import System.IO.Unsafe (unsafePerformIO)

data Win = Win
  { winTitle :: !(IORef T.Text)
  , winChild :: !(IORef (Maybe Widget))
  , winHeader :: !(IORef (Maybe Widget))
  , winMenu :: !(IORef (Maybe Widget))
  , winPopup :: !(IORef (Maybe Widget))
  , winContext :: !(IORef (Maybe Widget))
  , winTitleLabel :: !(IORef (Maybe Widget))
  , winDefaultW :: !(IORef Int)
  , winDefaultH :: !(IORef Int)
  , winClose :: !(IORef [IO Bool])
  , winSurface :: !(IORef (Maybe Surface))
  , winDamage :: !(IORef Bool)
  }

new :: T.Text -> IO Widget
new title = do
  win <-
    Win
      <$> newIORef title
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef 640
      <*> newIORef 480
      <*> newIORef []
      <*> newIORef Nothing
      <*> newIORef True
  w <- newWidget (\self -> windowOps self win) windowStyle
  modifyIORef' windows ((w, win) :)
  pure w

setChild :: Widget -> Widget -> IO ()
setChild w child = do
  win <- require w
  old <- readIORef (winChild win)
  case old of
    Just c -> removeChild w c
    Nothing -> pure ()
  addChild w child
  writeIORef (winChild win) (Just child)
  pinOverlay w win

setTitle :: Widget -> T.Text -> IO ()
setTitle w title = do
  win <- require w
  writeIORef (winTitle win) title
  ml <- readIORef (winTitleLabel win)
  case ml of
    Just label -> Label.setText label title
    Nothing -> pure ()
  ms <- readIORef (winSurface win)
  case ms of
    Just s -> surfaceSetTitle s title
    Nothing -> pure ()
  queueDraw w

setDefaultSize :: Widget -> Int -> Int -> IO ()
setDefaultSize w width height = do
  win <- require w
  writeIORef (winDefaultW win) (max 1 width)
  writeIORef (winDefaultH win) (max 1 height)

getTitle :: Widget -> IO T.Text
getTitle w = do
  win <- require w
  readIORef (winTitle win)

getDefaultSize :: Widget -> IO (Int, Int)
getDefaultSize w = do
  win <- require w
  dw <- readIORef (winDefaultW win)
  dh <- readIORef (winDefaultH win)
  pure (dw, dh)

onCloseRequest :: Widget -> IO Bool -> IO ()
onCloseRequest w handler = do
  win <- require w
  modifyIORef' (winClose win) (++ [handler])

requestClose :: Widget -> IO ()
requestClose w = do
  win <- require w
  hs <- readIORef (winClose win)
  veto <- anyM hs
  unless veto $ do
    ms <- readIORef (winSurface win)
    case ms of
      Just s -> surfaceDestroy s
      Nothing -> pure ()

attachSurface :: Widget -> Surface -> IO ()
attachSurface w surface = do
  win <- require w
  writeIORef (winSurface win) (Just surface)
  setInvalidate w $ do
    writeIORef (winDamage win) True
    surfaceInvalidate surface

consumeDamage :: Widget -> IO Bool
consumeDamage w = do
  win <- require w
  d <- readIORef (winDamage win)
  writeIORef (winDamage win) False
  pure d

present :: Widget -> IO ()
present w = do
  ensureHeader w
  hooks <- getHostHooks
  hookShow hooks w
  focusFirst w

ensureHeader :: Widget -> IO ()
ensureHeader w = do
  csd <- hostUsesCSD
  if not csd
    then pure ()
    else do
      win <- require w
      already <- readIORef (winHeader win)
      case already of
        Just _ -> pure ()
        Nothing -> do
          title <- readIORef (winTitle win)
          let actions = HeaderActions
                { haMove = withSurface win surfaceMove
                , haMinimize = withSurface win surfaceMinimize
                , haMaximize = withSurface win surfaceToggleMaximize
                , haClose = requestClose w
                }
          (bar, titleL) <- buildHeader title actions
          writeIORef (winHeader win) (Just bar)
          writeIORef (winTitleLabel win) (Just titleL)
          kids <- getChildren w
          mapM_ (removeChild w) kids
          addChild w bar
          mapM_ (addChild w) kids
          pinOverlay w win

withSurface :: Win -> (Surface -> IO ()) -> IO ()
withSurface win f = do
  ms <- readIORef (winSurface win)
  case ms of
    Just s -> f s
    Nothing -> pure ()

windowOps :: Widget -> Win -> WidgetOps
windowOps w win = WidgetOps
  { opMeasure = \_ orient forSize -> measureWin win orient forSize
  , opPlace = \_ rect -> placeWin w win rect
  , opSnapshot = paintChrome []
  , opEvent = \_ _ -> pure False
  , opPrePress = \self x y -> prePressReal self win x y
  }

measureWin :: Win -> Orientation -> Int -> IO SizeRequest
measureWin win orient forSize = do
  mc <- readIORef (winChild win)
  mh <- readIORef (winHeader win)
  mm <- readIORef (winMenu win)
  childReq <- case mc of
    Nothing -> pure (SizeRequest 0 0)
    Just c -> widgetMeasure c orient forSize
  headerAdd <- case mh of
    Nothing -> pure 0
    Just h
      | orient == Vertical -> sizeNatural <$> widgetMeasure h Vertical forSize
      | otherwise -> sizeNatural <$> widgetMeasure h Horizontal (-1)
  menuAdd <- case mm of
    Nothing -> pure 0
    Just m
      | orient == Vertical -> sizeNatural <$> widgetMeasure m Vertical forSize
      | otherwise -> pure 0
  let base = if orient == Vertical then sizeNatural childReq else max (sizeMin childReq) (sizeNatural childReq)
      chrome = if orient == Vertical then headerAdd + menuAdd else max headerAdd 0
  pure (SizeRequest (base + chrome) (max base (sizeNatural childReq) + chrome))

placeWin :: Widget -> Win -> Rect -> IO ()
placeWin w win rect@(Rect _ _ rw rh) = do
  setAllocation w rect
  st <- getStyle w
  mh <- readIORef (winHeader win)
  mm <- readIORef (winMenu win)
  mc <- readIORef (winChild win)
  headerH <- case mh of
    Nothing -> pure 0
    Just h -> do
      SizeRequest _ natH <- widgetMeasure h Vertical rw
      let hh = min rh (max 1 natH)
      widgetPlace h (Rect 0 0 rw hh)
      pure hh
  menuH <- case mm of
    Nothing -> pure 0
    Just m -> do
      SizeRequest _ natH <- widgetMeasure m Vertical (max 0 (rh - headerH))
      pure (min (max 0 (rh - headerH)) (max 1 natH))
  let below = headerH + menuH
      Rect px py pw ph = contentRect st rw (max 0 (rh - below))
  maybePlace mc (Rect px (below + py) pw ph)
  case mm of
    Just m -> widgetPlace m (Rect 0 headerH rw (max 1 (rh - headerH)))
    Nothing -> pure ()
  mp <- readIORef (winPopup win)
  case mp of
    Just p -> widgetPlace p (Rect 0 0 rw (max 1 rh))
    Nothing -> pure ()
  mctx <- readIORef (winContext win)
  case mctx of
    Just c -> widgetPlace c (Rect 0 0 rw (max 1 rh))
    Nothing -> pure ()

maybePlace :: Maybe Widget -> Rect -> IO ()
maybePlace Nothing _ = pure ()
maybePlace (Just c) r = widgetPlace c r

-- The menu bar stays above the client widget so an open list is hit first.
setMenuBar :: Widget -> Maybe Widget -> IO ()
setMenuBar w mw = do
  win <- require w
  old <- readIORef (winMenu win)
  case old of
    Nothing -> pure ()
    Just prev -> do
      ungrabPointer prev
      releaseFocus prev
      removeChild w prev
  writeIORef (winMenu win) mw
  case mw of
    Nothing -> pure ()
    Just bar -> addChild w bar
  pinOverlay w win
  queueDraw w

-- The open context menu sits above the combo list.
setContextPopup :: Widget -> Maybe Widget -> IO ()
setContextPopup w mw = do
  win <- require w
  old <- readIORef (winContext win)
  case old of
    Nothing -> pure ()
    Just prev -> do
      ungrabPointer prev
      releaseFocus prev
      removeChild w prev
  writeIORef (winContext win) mw
  case mw of
    Nothing -> pure ()
    Just pop -> addChild w pop
  pinOverlay w win
  queueDraw w

-- One overlay above the client. An open combo list uses it so the list is
-- hit before the widgets underneath.
setPopup :: Widget -> Maybe Widget -> IO ()
setPopup w mw = do
  win <- require w
  old <- readIORef (winPopup win)
  case old of
    Nothing -> pure ()
    Just prev -> do
      ungrabPointer prev
      releaseFocus prev
      removeChild w prev
  writeIORef (winPopup win) mw
  case mw of
    Nothing -> pure ()
    Just pop -> addChild w pop
  pinOverlay w win
  queueDraw w

pinOverlay :: Widget -> Win -> IO ()
pinOverlay w win = do
  mm <- readIORef (winMenu win)
  case mm of
    Nothing -> pure ()
    Just bar -> addChild w bar
  mp <- readIORef (winPopup win)
  case mp of
    Nothing -> pure ()
    Just pop -> addChild w pop
  mc <- readIORef (winContext win)
  case mc of
    Nothing -> pure ()
    Just pop -> addChild w pop

prePressReal :: Widget -> Win -> Int -> Int -> IO Bool
prePressReal w win x y = do
  ms <- readIORef (winSurface win)
  case ms of
    Nothing -> pure False
    Just s -> do
      maxed <- surfaceMaximized s
      Rect _ _ rw rh <- getAllocation w
      if maxed
        then pure False
        else case classifyEdge rw rh x y of
          Nothing -> pure False
          Just edge -> do
            surfaceResize s edge
            pure True

classifyEdge :: Int -> Int -> Int -> Int -> Maybe ResizeEdge
classifyEdge rw rh x y
  | rw <= 0 || rh <= 0 = Nothing
  | otherwise =
      let nearL = x < 4
          nearR = x >= rw - 4
          nearT = y < 4
          nearB = y >= rh - 4
      in case (nearT, nearB, nearL, nearR) of
           (True, _, True, _) -> Just EdgeNW
           (True, _, _, True) -> Just EdgeNE
           (_, True, True, _) -> Just EdgeSW
           (_, True, _, True) -> Just EdgeSE
           (True, _, _, _) -> Just EdgeN
           (_, True, _, _) -> Just EdgeS
           (_, _, True, _) -> Just EdgeW
           (_, _, _, True) -> Just EdgeE
           _ -> Nothing

anyM :: [IO Bool] -> IO Bool
anyM [] = pure False
anyM (a : as) = do
  v <- a
  if v then pure True else anyM as

{-# NOINLINE windows #-}
windows :: IORef [(Widget, Win)]
windows = unsafePerformIO (newIORef [])

require :: Widget -> IO Win
require w = requireWidget windows "HsGUI: not a window" w
