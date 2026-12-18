module GUI.Widget
  ( Widget
  , WidgetOps (..)
  , WidgetState (..)
  , newWidget
  , sameWidget
  , readState
  , modifyWidget
  , getStyle
  , setStyle
  , getAllocation
  , getChildren
  , getParent
  , addChild
  , removeChild
  , widgetMeasure
  , widgetPlace
  , widgetSnapshot
  , widgetEvent
  , widgetPrePress
  , queueDraw
  , setAllocation
  , lookupWidget
  , requireWidget
  , framed
  , setInvalidate
  , setHExpand
  , setVExpand
  , getHExpand
  , getVExpand
  , setHAlign
  , setVAlign
  , getHAlign
  , getVAlign
  , setHover
  , setPressed
  , setFocused
  , setSensitive
  , setCanFocus
  , setPointerPress
  , getPointerPress
  , setContext
  , getContext
  , setVisible
  , topWidget
  , windowOrigin
  , paintChrome
  , noopOps
  ) where

import Data.IORef
import GUI.Style
import GUI.Types

data Widget = Widget
  { widgetOps :: !WidgetOps
  , widgetState :: !(IORef WidgetState)
  }

data WidgetOps = WidgetOps
  { opMeasure :: !(Widget -> Orientation -> Int -> IO SizeRequest)
  , opPlace :: !(Widget -> Rect -> IO ())
  , opSnapshot :: !(Widget -> IO RenderNode)
  , opEvent :: !(Widget -> Event -> IO Bool)
  , opPrePress :: !(Widget -> Int -> Int -> IO Bool)
  }

data WidgetState = WidgetState
  { stateParent :: !(Maybe Widget)
  , stateChildren :: ![Widget]
  , stateAllocation :: !Rect
  , stateStyle :: !Style
  , stateVisible :: !Bool
  , stateSensitive :: !Bool
  , stateCanFocus :: !Bool
  , stateHExpand :: !Bool
  , stateVExpand :: !Bool
  , stateHAlign :: !Align
  , stateVAlign :: !Align
  , stateHover :: !Bool
  , statePressed :: !Bool
  , stateFocused :: !Bool
  , statePressAction :: !(Maybe (IO ()))
  , stateContext :: !(Maybe (Int -> Int -> IO Bool))
  , stateInvalidate :: !(IO ())
  }

sameWidget :: Widget -> Widget -> Bool
sameWidget a b = widgetState a == widgetState b

newWidget :: (Widget -> WidgetOps) -> Style -> IO Widget
newWidget mk style = do
  ref <- newIORef (initial style)
  let w = Widget (mk w) ref
  pure w

initial :: Style -> WidgetState
initial style = WidgetState
  { stateParent = Nothing
  , stateChildren = []
  , stateAllocation = Rect 0 0 0 0
  , stateStyle = style
  , stateVisible = True
  , stateSensitive = True
  , stateCanFocus = False
  , stateHExpand = False
  , stateVExpand = False
  , stateHAlign = AlignFill
  , stateVAlign = AlignFill
  , stateHover = False
  , statePressed = False
  , stateFocused = False
  , statePressAction = Nothing
  , stateContext = Nothing
  , stateInvalidate = pure ()
  }

noopOps :: WidgetOps
noopOps = WidgetOps
  { opMeasure = \_ _ _ -> pure (SizeRequest 0 0)
  , opPlace = setAllocation
  , opSnapshot = paintChrome []
  , opEvent = \_ _ -> pure False
  , opPrePress = \_ _ _ -> pure False
  }

readState :: Widget -> IO WidgetState
readState w = readIORef (widgetState w)

setAllocation :: Widget -> Rect -> IO ()
setAllocation w r = modifyWidget w $ \s -> s { stateAllocation = r }

lookupWidget :: Widget -> [(Widget, a)] -> Maybe a
lookupWidget _ [] = Nothing
lookupWidget w ((k, v) : xs)
  | sameWidget w k = Just v
  | otherwise = lookupWidget w xs

requireWidget :: IORef [(Widget, a)] -> String -> Widget -> IO a
requireWidget ref message w = do
  xs <- readIORef ref
  case lookupWidget w xs of
    Just v -> pure v
    Nothing -> fail message

modifyWidget :: Widget -> (WidgetState -> WidgetState) -> IO ()
modifyWidget w f = modifyIORef' (widgetState w) f

getStyle :: Widget -> IO Style
getStyle w = stateStyle <$> readState w

setStyle :: Widget -> Style -> IO ()
setStyle w st = do
  modifyWidget w $ \s -> s { stateStyle = st }
  queueDraw w

getAllocation :: Widget -> IO Rect
getAllocation w = stateAllocation <$> readState w

getChildren :: Widget -> IO [Widget]
getChildren w = stateChildren <$> readState w

getParent :: Widget -> IO (Maybe Widget)
getParent w = stateParent <$> readState w

addChild :: Widget -> Widget -> IO ()
addChild parent child = do
  removeFromParent child
  modifyWidget parent $ \s -> s { stateChildren = stateChildren s ++ [child] }
  modifyWidget child $ \s -> s { stateParent = Just parent }
  queueDraw parent

removeChild :: Widget -> Widget -> IO ()
removeChild parent child = do
  modifyWidget parent $ \s ->
    s { stateChildren = filter (not . sameWidget child) (stateChildren s) }
  modifyWidget child $ \s -> s { stateParent = Nothing }
  queueDraw parent

removeFromParent :: Widget -> IO ()
removeFromParent child = do
  mp <- getParent child
  case mp of
    Nothing -> pure ()
    Just p -> removeChild p child

widgetMeasure :: Widget -> Orientation -> Int -> IO SizeRequest
widgetMeasure w o f = opMeasure (widgetOps w) w o f

widgetPlace :: Widget -> Rect -> IO ()
widgetPlace w r = opPlace (widgetOps w) w r

widgetSnapshot :: Widget -> IO RenderNode
widgetSnapshot w = opSnapshot (widgetOps w) w

widgetEvent :: Widget -> Event -> IO Bool
widgetEvent w ev = opEvent (widgetOps w) w ev

widgetPrePress :: Widget -> Int -> Int -> IO Bool
widgetPrePress w x y = opPrePress (widgetOps w) w x y

queueDraw :: Widget -> IO ()
queueDraw w = do
  root <- topWidget w
  inv <- stateInvalidate <$> readState root
  inv

setInvalidate :: Widget -> IO () -> IO ()
setInvalidate w act = modifyWidget w $ \s -> s { stateInvalidate = act }

setHExpand :: Widget -> Bool -> IO ()
setHExpand w v = modifyWidget w $ \s -> s { stateHExpand = v }

setVExpand :: Widget -> Bool -> IO ()
setVExpand w v = modifyWidget w $ \s -> s { stateVExpand = v }

getHExpand :: Widget -> IO Bool
getHExpand w = stateHExpand <$> readState w

getVExpand :: Widget -> IO Bool
getVExpand w = stateVExpand <$> readState w

setHAlign :: Widget -> Align -> IO ()
setHAlign w v = modifyWidget w $ \s -> s { stateHAlign = v }

setVAlign :: Widget -> Align -> IO ()
setVAlign w v = modifyWidget w $ \s -> s { stateVAlign = v }

getHAlign :: Widget -> IO Align
getHAlign w = stateHAlign <$> readState w

getVAlign :: Widget -> IO Align
getVAlign w = stateVAlign <$> readState w

setHover :: Widget -> Bool -> IO ()
setHover w v = modifyWidget w $ \s -> s { stateHover = v }

setPressed :: Widget -> Bool -> IO ()
setPressed w v = modifyWidget w $ \s -> s { statePressed = v }

setFocused :: Widget -> Bool -> IO ()
setFocused w v = modifyWidget w $ \s -> s { stateFocused = v }

setSensitive :: Widget -> Bool -> IO ()
setSensitive w v = do
  modifyWidget w $ \s -> s { stateSensitive = v }
  queueDraw w

setCanFocus :: Widget -> Bool -> IO ()
setCanFocus w v = modifyWidget w $ \s -> s { stateCanFocus = v }

setVisible :: Widget -> Bool -> IO ()
setVisible w v = do
  modifyWidget w $ \s -> s { stateVisible = v }
  queueDraw w

setPointerPress :: Widget -> IO () -> IO ()
setPointerPress w act = modifyWidget w $ \s -> s { statePressAction = Just act }

getPointerPress :: Widget -> IO (Maybe (IO ()))
getPointerPress w = statePressAction <$> readState w

-- Window coordinates. The action returns True when it takes the right-click.
setContext :: Widget -> Maybe (Int -> Int -> IO Bool) -> IO ()
setContext w act = modifyWidget w $ \s -> s { stateContext = act }

getContext :: Widget -> IO (Maybe (Int -> Int -> IO Bool))
getContext w = stateContext <$> readState w

topWidget :: Widget -> IO Widget
topWidget w = do
  mp <- getParent w
  case mp of
    Nothing -> pure w
    Just p -> topWidget p

-- Top-left of the widget in toplevel logical coordinates.
windowOrigin :: Widget -> IO (Int, Int)
windowOrigin w = do
  st <- readState w
  case stateParent st of
    Nothing -> pure (0, 0)
    Just p -> do
      (px, py) <- windowOrigin p
      let Rect x y _ _ = stateAllocation st
      pure (px + x, py + y)

paintChrome :: [RenderNode] -> Widget -> IO RenderNode
paintChrome extra w = do
  Rect _ _ rw rh <- getAllocation w
  st <- getStyle w
  kids <- getChildren w
  childNodes <- mapM placed kids
  pure
    (framed rw rh (styleBg st) (styleBorder st) (styleBorderColor st) (extra ++ childNodes))
  where
    placed k = do
      vis <- stateVisible <$> readState k
      if not vis
        then pure (Forest [])
        else do
          Rect x y _ _ <- getAllocation k
          node <- widgetSnapshot k
          pure (Translate x y node)

-- Background, border and the following nodes, clipped to the allocation.
framed :: Int -> Int -> Color -> Edges -> Color -> [RenderNode] -> RenderNode
framed rw rh bg border borderC nodes =
  let fills = [Fill (Rect 0 0 rw rh) bg | colorA bg /= 0]
      stroke = Stroke (Rect 0 0 rw rh) border borderC
  in Clip (Rect 0 0 (max 0 rw) (max 0 rh)) (Forest (fills ++ stroke : nodes))
