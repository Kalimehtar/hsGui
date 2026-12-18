module GUI.Dispatch
  ( pointerMove
  , pointerButton
  , pointerLeave
  , pointerScroll
  , keyEvent
  , focusFirst
  , focusWidget
  , focusInside
  , releaseFocus
  , focusedWidget
  , retainGrab
  , grabPointer
  , ungrabPointer
  , clearPointer
  , pasteEvent
  , copyEvent
  , undoEvent
  , cutEvent
  , selectAllEvent
  , deleteEvent
  ) where

import Control.Monad (filterM, unless, when)
import Data.IORef
import GUI.Types
import GUI.Widget
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE grabRef #-}
grabRef :: IORef (Maybe Widget)
grabRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE hoverRef #-}
hoverRef :: IORef (Maybe Widget)
hoverRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE focusRef #-}
focusRef :: IORef (Maybe Widget)
focusRef = unsafePerformIO (newIORef Nothing)

-- Set by a widget that must keep receiving pointer moves after the button goes up.
{-# NOINLINE retainRef #-}
retainRef :: IORef (Maybe Widget)
retainRef = unsafePerformIO (newIORef Nothing)

retainGrab :: Widget -> IO ()
retainGrab w = writeIORef retainRef (Just w)

grabPointer :: Widget -> IO ()
grabPointer w = writeIORef grabRef (Just w)

ungrabPointer :: Widget -> IO ()
ungrabPointer w = do
  mg <- readIORef grabRef
  case mg of
    Just g | sameWidget g w -> writeIORef grabRef Nothing
    _ -> pure ()

focusedWidget :: IO (Maybe Widget)
focusedWidget = readIORef focusRef

clearPointer :: IO ()
clearPointer = do
  writeIORef grabRef Nothing
  writeIORef hoverRef Nothing

pointerMove :: Widget -> Int -> Int -> IO ()
pointerMove window x y = do
  updateHover window x y
  mg <- readIORef grabRef
  case mg of
    Just g -> do
      (lx, ly) <- local g x y
      _ <- widgetEvent g (EvPointerMove lx ly)
      pure ()
    Nothing -> pure ()

pointerButton :: Widget -> MouseButton -> Press -> Int -> Int -> IO ()
pointerButton window button press x y
  | press == Press && button == LeftButton = do
      taken <- widgetPrePress window x y
      if taken
        then pure ()
        else deliverPress window x y
  | press == Press && button == RightButton =
      deliverContext window x y
  | press == Release = do
      writeIORef retainRef Nothing
      mg <- readIORef grabRef
      target <- case mg of
        Just g -> pure g
        Nothing -> pick window x y
      (lx, ly) <- local target x y
      _ <- widgetEvent target (EvPointerButton button Release lx ly)
      kept <- readIORef retainRef
      case kept of
        Just held -> writeIORef grabRef (Just held)
        Nothing -> writeIORef grabRef Nothing
      updateHover window x y
  | otherwise = do
      target <- pick window x y
      (lx, ly) <- local target x y
      _ <- widgetEvent target (EvPointerButton button press lx ly)
      pure ()

-- The widget under the pointer gets the scroll. A widget that does not
-- scroll passes it to its parent.
pointerScroll :: Widget -> Int -> Int -> ScrollUnit -> Int -> IO ()
pointerScroll window x y unit amount = do
  target <- pick window x y
  deliver target
  where
    deliver w = do
      handled <- widgetEvent w (EvScroll unit amount)
      if handled
        then pure ()
        else do
          mp <- getParent w
          case mp of
            Just p -> deliver p
            Nothing -> pure ()

pointerLeave :: Widget -> IO ()
pointerLeave _ = do
  prev <- readIORef hoverRef
  writeIORef hoverRef Nothing
  case prev of
    Just w -> do
      _ <- widgetEvent w EvPointerLeave
      pure ()
    Nothing -> pure ()

keyEvent :: Widget -> Press -> Key -> IO ()
keyEvent window press key
  | press == Press && key == KeyTab = do
      mf <- shownFocus
      handled <- case mf of
        Just f -> widgetEvent f (EvKey Press KeyTab)
        Nothing -> pure False
      unless handled (focusNext window)
  | press == Press && (key == KeyReturn || key == KeySpace) = do
      mf <- shownFocus
      case mf of
        Just f -> do
          _ <- widgetEvent f (EvKey Press key)
          pure ()
        Nothing -> pure ()
  | otherwise = do
      mf <- shownFocus
      case mf of
        Just f -> do
          _ <- widgetEvent f (EvKey press key)
          pure ()
        Nothing -> pure ()

pasteEvent :: Widget -> IO ()
pasteEvent = editEvent EvPaste

copyEvent :: Widget -> IO ()
copyEvent = editEvent EvCopy

undoEvent :: Widget -> IO ()
undoEvent = editEvent EvUndo

cutEvent :: Widget -> IO ()
cutEvent = editEvent EvCut

selectAllEvent :: Widget -> IO ()
selectAllEvent = editEvent EvSelectAll

deleteEvent :: Widget -> IO ()
deleteEvent window = keyEvent window Press KeyDelete

editEvent :: Event -> Widget -> IO ()
editEvent ev _window = do
  mf <- shownFocus
  case mf of
    Just f -> do
      _ <- widgetEvent f ev
      pure ()
    Nothing -> pure ()

focusWidget :: Widget -> IO ()
focusWidget = setFocus

focusFirst :: Widget -> IO ()
focusFirst window = do
  ws <- focusables window
  case ws of
    [] -> pure ()
    w : _ -> setFocus w

-- Focus the first focusable widget inside `root`. A hidden ancestor is skipped.
focusInside :: Widget -> IO ()
focusInside root = do
  ws <- focusables root
  case ws of
    [] -> pure ()
    w : _ -> setFocus w

-- Drop focus when it sits on `root` or one of its descendants.
releaseFocus :: Widget -> IO ()
releaseFocus root = do
  mf <- readIORef focusRef
  case mf of
    Just f -> do
      held <- under root f
      when held $ do
        setFocused f False
        writeIORef focusRef Nothing
        queueDraw f
    Nothing -> pure ()

focusNext :: Widget -> IO ()
focusNext window = do
  ws <- focusables window
  cur <- readIORef focusRef
  let next = case cur of
        Nothing -> listToMaybe' ws
        Just c -> case drop 1 (dropWhile (not . sameWidget c) ws) of
          [] -> listToMaybe' ws
          n : _ -> Just n
  case next of
    Just w -> setFocus w
    Nothing -> pure ()

setFocus :: Widget -> IO ()
setFocus w = do
  prev <- readIORef focusRef
  case prev of
    Just p | not (sameWidget p w) -> do
      setFocused p False
      queueDraw p
    _ -> pure ()
  setFocused w True
  writeIORef focusRef (Just w)
  queueDraw w

-- Right-click walks from the widget under the pointer to the root.
-- A widget event that returns True takes the click. Otherwise a context
-- handler installed on that widget can take it. A handler that changes the
-- pointer grab keeps that grab: a menu that closes and opens another one
-- must not have the grab put back on the widget that just closed.
deliverContext :: Widget -> Int -> Int -> IO ()
deliverContext window x y = do
  target <- pick window x y
  bubble target
  where
    bubble w = do
      before <- readIORef grabRef
      (lx, ly) <- local w x y
      handled <- widgetEvent w (EvPointerButton RightButton Press lx ly)
      after <- readIORef grabRef
      if handled
        then unless (grabMoved before after) (writeIORef grabRef (Just w))
        else do
          st <- readState w
          case stateContext st of
            Just act | stateSensitive st -> do
              taken <- act x y
              unless taken (parent w)
            _ -> parent w
    parent w = do
      mp <- getParent w
      case mp of
        Just p -> bubble p
        Nothing -> pure ()

grabMoved :: Maybe Widget -> Maybe Widget -> Bool
grabMoved Nothing Nothing = False
grabMoved (Just a) (Just b) = not (sameWidget a b)
grabMoved _ _ = True

deliverPress :: Widget -> Int -> Int -> IO ()
deliverPress window x y = do
  target <- pick window x y
  bubble target x y
  where
    bubble w wx wy = do
      (lx, ly) <- local w wx wy
      handled <- widgetEvent w (EvPointerButton LeftButton Press lx ly)
      if handled
        then writeIORef grabRef (Just w)
        else do
          act <- getPointerPress w
          case act of
            Just io -> do
              io
              writeIORef grabRef (Just w)
            Nothing -> do
              mp <- getParent w
              case mp of
                Just p -> bubble p wx wy
                Nothing -> pure ()

updateHover :: Widget -> Int -> Int -> IO ()
updateHover window x y = do
  target <- pick window x y
  prev <- readIORef hoverRef
  let changed = case prev of
        Nothing -> True
        Just p -> not (sameWidget p target)
  when changed $ do
    case prev of
      Just p -> do
        _ <- widgetEvent p EvPointerLeave
        pure ()
      Nothing -> pure ()
    _ <- widgetEvent target EvPointerEnter
    writeIORef hoverRef (Just target)

pick :: Widget -> Int -> Int -> IO Widget
pick w x y = do
  kids <- filterM isShown =<< (reverse <$> getChildren w)
  go kids
  where
    isShown k = stateVisible <$> readState k
    go [] = pure w
    go (k : ks) = do
      r <- getAllocation k
      if rectContains r x y
        then pick k (x - rectX r) (y - rectY r)
        else go ks

local :: Widget -> Int -> Int -> IO (Int, Int)
local w x y = do
  (ox, oy) <- windowOrigin w
  pure (x - ox, y - oy)

focusables :: Widget -> IO [Widget]
focusables w = do
  st <- readState w
  if not (stateVisible st)
    then pure []
    else do
      kids <- getChildren w
      below <- concat <$> mapM focusables kids
      let self = [w | stateSensitive st, stateCanFocus st]
      pure (self ++ below)

shownFocus :: IO (Maybe Widget)
shownFocus = do
  mf <- readIORef focusRef
  case mf of
    Nothing -> pure Nothing
    Just f -> do
      ok <- shownWidget f
      pure (if ok then Just f else Nothing)

shownWidget :: Widget -> IO Bool
shownWidget w = do
  st <- readState w
  if not (stateVisible st)
    then pure False
    else case stateParent st of
      Nothing -> pure True
      Just p -> shownWidget p

under :: Widget -> Widget -> IO Bool
under root w
  | sameWidget root w = pure True
  | otherwise = do
      mp <- getParent w
      case mp of
        Nothing -> pure False
        Just p -> under root p

listToMaybe' :: [a] -> Maybe a
listToMaybe' [] = Nothing
listToMaybe' (x : _) = Just x
