module GUI.Widget.Button
  ( new
  , setText
  , onClicked
  ) where

import Control.Monad (when)
import Data.IORef
import qualified Data.Text as T
import GUI.Style
import GUI.Text.Font
import GUI.Text.Layout
import GUI.Types
import GUI.Widget
import System.IO.Unsafe (unsafePerformIO)

data Btn = Btn
  { btnText :: !(IORef T.Text)
  , btnClick :: !(IORef [IO ()])
  }

new :: T.Text -> IO Widget
new text = do
  btn <- Btn <$> newIORef text <*> newIORef []
  w <- newWidget (\self -> buttonOps self btn) buttonStyle
  modifyIORef' buttons ((w, btn) :)
  setCanFocus w True
  pure w

setText :: Widget -> T.Text -> IO ()
setText w text = do
  btn <- require w
  writeIORef (btnText btn) text
  queueDraw w

onClicked :: Widget -> IO () -> IO ()
onClicked w act = do
  btn <- require w
  modifyIORef' (btnClick btn) (++ [act])

buttonOps :: Widget -> Btn -> WidgetOps
buttonOps w btn = WidgetOps
  { opMeasure = \_ orient _ -> measure w btn orient
  , opPlace = setAllocation
  , opSnapshot = \_ -> snapshot w btn
  , opEvent = \_ ev -> onEvent w btn ev
  , opPrePress = \_ _ _ -> pure False
  }

measure :: Widget -> Btn -> Orientation -> IO SizeRequest
measure w btn orient = do
  st <- getStyle w
  text <- readIORef (btnText btn)
  font <- requireFont
  let fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      lay = layoutText face fs (-1) text
      content = if orient == Horizontal then tlWidth lay else tlHeight lay
      extra = outerExtra st orient
      size = max 1 content + extra
  pure (SizeRequest size size)

snapshot :: Widget -> Btn -> IO RenderNode
snapshot w btn = do
  st0 <- readState w
  st <- pure (stateStyle st0)
  text <- readIORef (btnText btn)
  font <- requireFont
  Rect _ _ rw rh <- getAllocation w
  let Rect cx cy cw ch = contentRect st rw rh
      fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      lay = layoutText face fs (if cw > 0 then cw else -1) text
      tx = cx + max 0 ((cw - tlWidth lay) `div` 2)
      ty = cy + max 0 ((ch - tlHeight lay) `div` 2)
      radius = styleRadius st
      borderW = uniformBorder (styleBorder st)
      (bg, borderC, fg) = chrome st0 st radius
      textNode = TextAt tx ty (-1) fs fg text False (styleVariant st)
  pure $ case borderW of
    Just bw | radius > 0 ->
      Clip (Rect 0 0 rw rh) (Forest [RoundRect (Rect 0 0 rw rh) radius bg bw borderC, textNode])
    _ -> framed rw rh bg (styleBorder st) borderC [textNode]

onEvent :: Widget -> Btn -> Event -> IO Bool
onEvent w btn ev = case ev of
  EvPointerButton LeftButton Press _ _ -> do
    setPressed w True
    queueDraw w
    pure True
  EvPointerButton LeftButton Release x y -> do
    hit <- inside w x y
    setPressed w False
    queueDraw w
    when hit (activate w btn)
    pure True
  EvPointerMove x y -> do
    hit <- inside w x y
    setPressed w hit
    queueDraw w
    pure True
  EvPointerEnter -> do
    setHover w True
    queueDraw w
    pure True
  EvPointerLeave -> do
    setHover w False
    setPressed w False
    queueDraw w
    pure True
  EvKey Press KeyReturn -> activate w btn >> pure True
  EvKey Press KeySpace -> activate w btn >> pure True
  _ -> pure False

activate :: Widget -> Btn -> IO ()
activate w btn = do
  sens <- stateSensitive <$> readState w
  when sens $ do
    hs <- readIORef (btnClick btn)
    sequence_ hs

inside :: Widget -> Int -> Int -> IO Bool
inside w x y = do
  Rect _ _ rw rh <- getAllocation w
  pure (rectContains (Rect 0 0 rw rh) x y)

-- AntdUI default button: the face stays white. Hover and press recolor the
-- border and the text. A square button keeps the previous flat highlight.
chrome :: WidgetState -> Style -> Int -> (Color, Color, Color)
chrome st0 st radius
  | radius <= 0 =
      let bg
            | not (stateSensitive st0) = styleBg st
            | statePressed st0 = pressedColor
            | stateHover st0 = hoverColor
            | otherwise = styleBg st
          borderC = focusBorder (stateFocused st0) st
          fg = if stateSensitive st0 then styleFg st else disabledFg
      in (bg, borderC, fg)
  | not (stateSensitive st0) =
      (Color 245 245 245 255, Color 217 217 217 255, Color 191 191 191 255)
  | statePressed st0 = (styleBg st, Color 9 88 217 255, Color 9 88 217 255)
  | stateHover st0 = (styleBg st, Color 64 150 255 255, Color 64 150 255 255)
  | stateFocused st0 = (styleBg st, Color 22 119 255 255, styleFg st)
  | otherwise = (styleBg st, styleBorderColor st, styleFg st)

uniformBorder :: Edges -> Maybe Int
uniformBorder (Edges t ri b l)
  | t == ri && ri == b && b == l && t >= 0 = Just t
  | otherwise = Nothing

{-# NOINLINE buttons #-}
buttons :: IORef [(Widget, Btn)]
buttons = unsafePerformIO (newIORef [])

require :: Widget -> IO Btn
require w = requireWidget buttons "HsGUI: not a button" w
