module GUI.Modal
  ( noteActive
  , activeWindow
  , block
  , release
  , parentOf
  , focusOwner
  ) where

import Data.IORef
import GUI.Widget (Widget, sameWidget)
import System.IO.Unsafe (unsafePerformIO)

-- The window the user is working in. A modal form blocks this window.
{-# NOINLINE activeRef #-}
activeRef :: IORef (Maybe Widget)
activeRef = unsafePerformIO (newIORef Nothing)

noteActive :: Widget -> IO ()
noteActive w = writeIORef activeRef (Just w)

activeWindow :: IO (Maybe Widget)
activeWindow = readIORef activeRef

-- Parent window and the form opened on top of it. One modal child per parent.
{-# NOINLINE modalLinks #-}
modalLinks :: IORef [(Widget, Widget)]
modalLinks = unsafePerformIO (newIORef [])

block :: Widget -> Widget -> IO ()
block parent child
  | sameWidget parent child = pure ()
  | otherwise =
      modifyIORef' modalLinks $ \xs ->
        (parent, child) : filter (\(p, _) -> not (sameWidget p parent)) xs

-- Drop every link that mentions this window. Closing a modal form unblocks
-- its parent; destroying either window drops the relationship.
release :: Widget -> IO ()
release w =
  modifyIORef' modalLinks $
    filter (\(p, c) -> not (sameWidget p w) && not (sameWidget c w))

parentOf :: Widget -> IO (Maybe Widget)
parentOf child = findParent child <$> readIORef modalLinks

-- The deepest modal form that should hold focus instead of `w`.
-- `Nothing` when `w` itself is allowed to take input.
focusOwner :: Widget -> IO (Maybe Widget)
focusOwner w = walk w <$> readIORef modalLinks
  where
    walk cur xs = case childOf cur xs of
      Nothing
        | sameWidget cur w -> Nothing
        | otherwise -> Just cur
      Just next -> walk next xs

childOf :: Widget -> [(Widget, Widget)] -> Maybe Widget
childOf _ [] = Nothing
childOf cur ((p, c) : rest)
  | sameWidget p cur = Just c
  | otherwise = childOf cur rest

findParent :: Widget -> [(Widget, Widget)] -> Maybe Widget
findParent _ [] = Nothing
findParent child ((p, c) : rest)
  | sameWidget c child = Just p
  | otherwise = findParent child rest
