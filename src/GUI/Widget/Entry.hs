module GUI.Widget.Entry
  ( new
  , setText
  , getText
  , getCaret
  , setCaret
  , setPlaceholder
  , onChanged
  , onActivate
  , onComplete
  , onCancel
  , onIdleKey
  ) where

import Control.Monad (unless, when)
import Data.IORef
import qualified Data.Text as T
import GUI.Dispatch (focusWidget)
import GUI.HostHooks (Clipboard (..), getHostHooks, hookPaste)
import GUI.Style
import GUI.Text.Font
import GUI.Text.Layout
import GUI.Types
import GUI.Widget
import System.IO.Unsafe (unsafePerformIO)

data Undo = Undo !T.Text !Int

data Ent = Ent
  { entText :: !(IORef T.Text)
  , entCaret :: !(IORef Int)
  , entPlaceholder :: !(IORef T.Text)
  , entChanged :: !(IORef [T.Text -> IO ()])
  , entActivate :: !(IORef [IO ()])
  , entUndo :: !(IORef [Undo])
  , entComplete :: !(IORef [IO ()])
  , entCancel :: !(IORef [IO ()])
  , entIdle :: !(IORef [Key -> IO Bool])
  }

new :: T.Text -> IO Widget
new text = do
  ent <-
    Ent
      <$> newIORef text
      <*> newIORef (T.length text)
      <*> newIORef T.empty
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
  w <- newWidget (\self -> entryOps self ent) entryStyle
  setCanFocus w True
  modifyIORef' entries ((w, ent) :)
  pure w

setText :: Widget -> T.Text -> IO ()
setText w text = do
  ent <- require w
  writeIORef (entUndo ent) []
  caret <- readIORef (entCaret ent)
  writeIORef (entCaret ent) (clamp caret text)
  commit w ent text

getText :: Widget -> IO T.Text
getText w = readIORef . entText =<< require w

getCaret :: Widget -> IO Int
getCaret w = readIORef . entCaret =<< require w

setCaret :: Widget -> Int -> IO ()
setCaret w i = do
  ent <- require w
  text <- readIORef (entText ent)
  writeIORef (entCaret ent) (clamp i text)
  queueDraw w

setPlaceholder :: Widget -> T.Text -> IO ()
setPlaceholder w text = do
  ent <- require w
  writeIORef (entPlaceholder ent) text
  queueDraw w

onChanged :: Widget -> (T.Text -> IO ()) -> IO ()
onChanged w act = addHandler entChanged w act

onActivate :: Widget -> IO () -> IO ()
onActivate w act = addHandler entActivate w act

-- Tab stays in the field only when a handler is set. Otherwise focus moves on.
onComplete :: Widget -> IO () -> IO ()
onComplete w act = addHandler entComplete w act

-- Escape runs the handlers when at least one is set. Otherwise the key is left alone.
onCancel :: Widget -> IO () -> IO ()
onCancel w act = addHandler entCancel w act

-- A key press the entry does not use. The first handler that returns true takes it.
onIdleKey :: Widget -> (Key -> IO Bool) -> IO ()
onIdleKey w act = addHandler entIdle w act

addHandler :: (Ent -> IORef [a]) -> Widget -> a -> IO ()
addHandler field w act = do
  ent <- require w
  modifyIORef' (field ent) (++ [act])

entryOps :: Widget -> Ent -> WidgetOps
entryOps w ent = WidgetOps
  { opMeasure = \_ orient _ -> measure w orient
  , opPlace = setAllocation
  , opSnapshot = \_ -> snapshot w ent
  , opEvent = \_ ev -> onEvent w ent ev
  , opPrePress = \_ _ _ -> pure False
  }

measure :: Widget -> Orientation -> IO SizeRequest
measure w orient = do
  st <- getStyle w
  font <- requireFont
  let fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      line = tlHeight (layoutText face fs (-1) (T.pack "x"))
      extra = outerExtra st orient
      content = if orient == Horizontal then 8 * fs else max 1 line
  pure (SizeRequest (content + extra) (content + extra))

snapshot :: Widget -> Ent -> IO RenderNode
snapshot w ent = do
  st0 <- readState w
  let st = stateStyle st0
  text <- readIORef (entText ent)
  placeholder <- readIORef (entPlaceholder ent)
  caret <- readIORef (entCaret ent)
  font <- requireFont
  Rect _ _ rw rh <- getAllocation w
  let Rect cx cy cw ch = contentRect st rw rh
      fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      shown = if T.null text then placeholder else text
      hint = T.null text
      fg = if hint then disabledFg else styleFg st
      borderC = focusBorder (stateFocused st0) st
      lineH = lineHeight face fs shown
      ty = cy + max 0 ((ch - lineH) `div` 2)
      caretX = prefixWidth face fs text caret
      scroll = max 0 (caretX + 1 - max 0 cw)
      tx = cx - scroll
      textNode = TextAt tx ty (-1) fs fg shown False (styleVariant st)
      caretNode =
        [ Fill (Rect (tx + caretX) ty 1 lineH) accentColor
        | stateFocused st0
        , stateSensitive st0
        ]
  pure (framed rw rh (styleBg st) (styleBorder st) borderC (textNode : caretNode))

onEvent :: Widget -> Ent -> Event -> IO Bool
onEvent w ent ev = do
  st <- readState w
  if not (stateSensitive st)
    then pure False
    else case ev of
      EvPointerButton LeftButton Press x _ -> do
        focusWidget w
        placeCaret w ent x
        pure True
      EvUndo -> undoEdit w ent >> pure True
      EvPaste -> pasteText w ent >> pure True
      EvCut -> pure True
      EvCopy -> pure True
      EvSelectAll -> pure True
      EvKey Press (KeyChar c)
        | c /= ' ' -> insert w ent c >> pure True
      EvKey Press KeySpace -> insert w ent ' ' >> pure True
      EvKey Press KeyBackspace -> backspace w ent >> pure True
      EvKey Press KeyDelete -> deleteForward w ent >> pure True
      EvKey Press KeyLeft -> moveCaret w ent (subtract 1) >> pure True
      EvKey Press KeyRight -> moveCaret w ent (+ 1) >> pure True
      EvKey Press KeyHome -> moveCaret w ent (const 0) >> pure True
      EvKey Press KeyEnd -> do
        text <- readIORef (entText ent)
        moveCaret w ent (const (T.length text))
        pure True
      EvKey Press KeyReturn -> do
        hs <- readIORef (entActivate ent)
        sequence_ hs
        pure True
      EvKey Press KeyTab -> do
        hs <- readIORef (entComplete ent)
        if null hs
          then pure False
          else sequence_ hs >> pure True
      EvKey Press KeyEscape -> do
        hs <- readIORef (entCancel ent)
        if null hs
          then idleKeys ent KeyEscape
          else sequence_ hs >> pure True
      EvKey Press key -> idleKeys ent key
      _ -> pure False

idleKeys :: Ent -> Key -> IO Bool
idleKeys ent key = go =<< readIORef (entIdle ent)
  where
    go [] = pure False
    go (act : rest) = do
      used <- act key
      if used then pure True else go rest

insert :: Widget -> Ent -> Char -> IO ()
insert w ent c = do
  text <- readIORef (entText ent)
  i <- readIORef (entCaret ent)
  remember ent text i
  let (a, b) = T.splitAt i text
  writeIORef (entCaret ent) (T.length a + 1)
  commit w ent (a <> T.singleton c <> b)

backspace :: Widget -> Ent -> IO ()
backspace w ent = do
  i <- readIORef (entCaret ent)
  cutChar w ent (i - 1)

deleteForward :: Widget -> Ent -> IO ()
deleteForward w ent = do
  i <- readIORef (entCaret ent)
  cutChar w ent i

-- Drop the character at `at` and leave the caret there.
cutChar :: Widget -> Ent -> Int -> IO ()
cutChar w ent at = do
  text <- readIORef (entText ent)
  i <- readIORef (entCaret ent)
  when (at >= 0 && at < T.length text) $ do
    remember ent text i
    let (a, b) = T.splitAt at text
    writeIORef (entCaret ent) at
    commit w ent (a <> T.drop 1 b)

-- The field is one line, so a pasted break becomes a space.
pasteText :: Widget -> Ent -> IO ()
pasteText w ent = do
  hooks <- getHostHooks
  got <- hookPaste hooks
  case got of
    Just (ClipText t) -> do
      let clean = T.filter (/= '\0') (T.map oneLine t)
      unless (T.null clean) (insertText w ent clean)
    _ -> pure ()

oneLine :: Char -> Char
oneLine c
  | c == '\r' || c == '\n' = ' '
  | otherwise = c

insertText :: Widget -> Ent -> T.Text -> IO ()
insertText w ent s = do
  text <- readIORef (entText ent)
  i <- readIORef (entCaret ent)
  remember ent text i
  let (a, b) = T.splitAt i text
  writeIORef (entCaret ent) (T.length a + T.length s)
  commit w ent (a <> s <> b)

undoEdit :: Widget -> Ent -> IO ()
undoEdit w ent = do
  xs <- readIORef (entUndo ent)
  case xs of
    [] -> pure ()
    Undo text i : rest -> do
      writeIORef (entUndo ent) rest
      writeIORef (entCaret ent) (clamp i text)
      commit w ent text
      queueDraw w

remember :: Ent -> T.Text -> Int -> IO ()
remember ent text i =
  modifyIORef' (entUndo ent) (\xs -> take 100 (Undo text i : xs))

moveCaret :: Widget -> Ent -> (Int -> Int) -> IO ()
moveCaret w ent f = do
  text <- readIORef (entText ent)
  i <- readIORef (entCaret ent)
  writeIORef (entCaret ent) (clamp (f i) text)
  queueDraw w

placeCaret :: Widget -> Ent -> Int -> IO ()
placeCaret w ent x = do
  text <- readIORef (entText ent)
  font <- requireFont
  st <- getStyle w
  Rect _ _ rw _ <- getAllocation w
  caret <- readIORef (entCaret ent)
  let fs = max 1 (styleFontSize st)
      face = variantFont font (styleVariant st)
      Rect cx _ cw _ = contentRect st rw 0
      scroll = max 0 (prefixWidth face fs text caret + 1 - max 0 cw)
      rel = x - cx + scroll
  writeIORef (entCaret ent) (caretIndex face fs text rel)
  queueDraw w

commit :: Widget -> Ent -> T.Text -> IO ()
commit w ent text = do
  old <- readIORef (entText ent)
  when (old /= text) $ do
    writeIORef (entText ent) text
    i <- readIORef (entCaret ent)
    writeIORef (entCaret ent) (clamp i text)
    queueDraw w
    hs <- readIORef (entChanged ent)
    mapM_ ($ text) hs

clamp :: Int -> T.Text -> Int
clamp i text = max 0 (min i (T.length text))

prefixWidth :: Font -> Int -> T.Text -> Int -> Int
prefixWidth font fs text i =
  tlWidth (layoutText font fs (-1) (T.take (clamp i text) text))

lineHeight :: Font -> Int -> T.Text -> Int
lineHeight font fs text =
  let sample = if T.null text then T.pack "x" else text
  in max 1 (tlHeight (layoutText font fs (-1) sample))

caretIndex :: Font -> Int -> T.Text -> Int -> Int
caretIndex font fs text x
  | T.null text || x <= 0 = 0
  | otherwise = pick (tlCarets lay)
  where
    lay = layoutText font fs (-1) text
    pick [] = 0
    pick (c : cs) = go c cs
    go cur [] = tcIndex cur
    go cur (n : ns) =
      let mid = tcX cur + (tcX n - tcX cur) `div` 2
      in if x < mid then tcIndex cur else go n ns

{-# NOINLINE entries #-}
entries :: IORef [(Widget, Ent)]
entries = unsafePerformIO (newIORef [])

require :: Widget -> IO Ent
require w = requireWidget entries "HsGUI: not an entry" w
