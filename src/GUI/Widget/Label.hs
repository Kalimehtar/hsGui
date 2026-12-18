module GUI.Widget.Label
  ( new
  , setText
  , getText
  ) where

import Data.IORef
import qualified Data.Text as T
import GUI.Style
import GUI.Text.Font
import GUI.Text.Layout
import GUI.Types
import GUI.Widget
import System.IO.Unsafe (unsafePerformIO)

new :: T.Text -> IO Widget
new text = do
  ref <- newIORef text
  w <- newWidget (\self -> labelOps self ref) labelStyle
  modifyIORef' labels ((w, ref) :)
  pure w

setText :: Widget -> T.Text -> IO ()
setText w text = do
  ref <- labelRef w
  writeIORef ref text
  queueDraw w

getText :: Widget -> IO T.Text
getText w = readIORef =<< labelRef w

labelOps :: Widget -> IORef T.Text -> WidgetOps
labelOps w ref = WidgetOps
  { opMeasure = \_ orient forSize -> measure w ref orient forSize
  , opPlace = setAllocation
  , opSnapshot = snapshot w ref
  , opEvent = \_ _ -> pure False
  , opPrePress = \_ _ _ -> pure False
  }

measure :: Widget -> IORef T.Text -> Orientation -> Int -> IO SizeRequest
measure w ref orient forSize = do
  st <- getStyle w
  text <- readIORef ref
  font <- requireFont
  let fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      extra = outerExtra st orient
  if orient == Horizontal
    then do
      let nat = tlWidth (layoutText face fs (-1) text)
          mn = minTextWidth face fs text
      pure (SizeRequest (mn + extra) (max mn nat + extra))
    else do
      let budget =
            if forSize < 0
              then -1
              else max 0 (forSize - outerExtra st Horizontal)
          h = tlHeight (layoutText face fs budget text)
      pure (SizeRequest (h + extra) (h + extra))

snapshot :: Widget -> IORef T.Text -> Widget -> IO RenderNode
snapshot w ref _ = do
  text <- readIORef ref
  st <- getStyle w
  Rect _ _ rw rh <- getAllocation w
  let Rect cx cy cw _ = contentRect st rw rh
      fs = max 1 (styleFontSize st)
      wrap = if cw <= 0 then -1 else cw
      textNode =
        TextAt cx cy wrap fs (styleFg st) text (styleWordWrap st) (styleVariant st)
  paintChrome [textNode] w

{-# NOINLINE labels #-}
labels :: IORef [(Widget, IORef T.Text)]
labels = unsafePerformIO (newIORef [])

labelRef :: Widget -> IO (IORef T.Text)
labelRef w = requireWidget labels "HsGUI: not a label" w
