{-# LANGUAGE NoOverloadedStrings #-}
-- X11 backend. Used when the Wayland socket does not connect.
-- The protocol is implemented in this package; libX11 is not linked.
module GUI.Backend.X11
  ( initHost
  , loopHost
  , quitHost
  ) where

import Control.Exception (onException)
import Data.Array.Storable (withStorableArray)
import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Bits ((.&.), shiftR)
import Data.Char (chr, isLetter, ord)
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.List (find)
import Data.Word
import Foreign.C.Types (CInt)
import Foreign.Ptr (Ptr)
import {-# SOURCE #-} GUI.Application (drainPosted, setHostWake)
import GUI.Backend.Wayland.Portal (chooseFile)
import GUI.Backend.Wayland.Socket
  ( openPipe
  , pollRead
  , readByte
  , setNonBlocking
  , writeByte
  )
import GUI.Backend.X11.Proto
import GUI.Dispatch
  ( copyEvent
  , keyEvent
  , pasteEvent
  , pointerButton
  , pointerLeave
  , pointerMove
  , pointerScroll
  , undoEvent
  )
import GUI.HostHooks (Clipboard (..), HostHooks (..), setHostHooks)
import GUI.Image (decodePng, encodePng, logicalImage)
import GUI.Modal (focusOwner, noteActive, parentOf, release)
import GUI.Platform (setHostUsesCSD)
import GUI.Render (renderWidget)
import GUI.Surface (Surface (..))
import GUI.Types
import GUI.Widget (Widget, sameWidget)
import GUI.Widget.Window
import GHC.Clock (getMonotonicTimeNSec)
import System.IO.Unsafe (unsafePerformIO)

data XHost = XHost
  { xhConn :: !XConn
  , xhQuit :: !(IORef Bool)
  , xhWins :: !(IORef [HostWindow])
  , xhWake :: !CInt
  , xhScale :: !Int
  , xhAtoms :: !Atoms
  , xhKeys :: !(IORef Keysyms)
  , xhTime :: !(IORef Word32)
  , xhRootX :: !(IORef Int)
  , xhRootY :: !(IORef Int)
  , xhClip :: !(IORef (Maybe Clipboard))
  , xhOwns :: !(IORef Bool)
  , xhSelWin :: !Word32
  }

data HostWindow = HostWindow
  { hwWidget :: !Widget
  , hwId :: !Word32
  , hwPw :: !(IORef Int)
  , hwPh :: !(IORef Int)
  , hwMax :: !(IORef Bool)
  , hwAlive :: !(IORef Bool)
  , hwDirty :: !(IORef Bool)
  , hwDrawing :: !(IORef Bool)
  }

data Atoms = Atoms
  { aUtf8 :: !Word32
  , aString :: !Word32
  , aAtom :: !Word32
  , aWindow :: !Word32
  , aWmName :: !Word32
  , aNetName :: !Word32
  , aWmClass :: !Word32
  , aSizeHints :: !Word32
  , aNormalHints :: !Word32
  , aProtocols :: !Word32
  , aDelete :: !Word32
  , aClipboard :: !Word32
  , aTargets :: !Word32
  , aPng :: !Word32
  , aIncr :: !Word32
  , aSelProp :: !Word32
  , aState :: !Word32
  , aMaxV :: !Word32
  , aMaxH :: !Word32
  , aMove :: !Word32
  , aChange :: !Word32
  , aTransient :: !Word32
  , aType :: !Word32
  , aNormal :: !Word32
  , aDialog :: !Word32
  }

{-# NOINLINE hostRef #-}
hostRef :: IORef (Maybe XHost)
hostRef = unsafePerformIO (newIORef Nothing)

initHost :: IO ()
initHost = do
  conn <- connectX
  setHostUsesCSD False
  (wakeRd, wakeWr) <- openPipe
  setNonBlocking wakeWr
  setHostWake (writeByte wakeWr)
  atoms <- loadAtoms conn
  keys <- readKeysyms conn
  sel <- createSimpleWindow conn (xRoot conn) 0 0 1 1 stdEventMask
  quit <- newIORef False
  wins <- newIORef []
  keyRef <- newIORef keys
  time <- newIORef 0
  rootX <- newIORef 0
  rootY <- newIORef 0
  clip <- newIORef Nothing
  owns <- newIORef False
  let x = XHost
        { xhConn = conn
        , xhQuit = quit
        , xhWins = wins
        , xhWake = wakeRd
        , xhScale = max 1 (xScale conn)
        , xhAtoms = atoms
        , xhKeys = keyRef
        , xhTime = time
        , xhRootX = rootX
        , xhRootY = rootY
        , xhClip = clip
        , xhOwns = owns
        , xhSelWin = sel
        }
  writeIORef hostRef (Just x)
  setHostHooks
    HostHooks
      { hookShow = showWindow x
      , hookPaste = readClipboard x
      , hookCopy = writeClipboard x
      , hookOpenFile = \t f d -> chooseFile False t f d ""
      , hookSaveFile = chooseFile True
      }

loadAtoms :: XConn -> IO Atoms
loadAtoms c =
  Atoms
    <$> internAtom c "UTF8_STRING"
    <*> internAtom c "STRING"
    <*> internAtom c "ATOM"
    <*> internAtom c "WINDOW"
    <*> internAtom c "WM_NAME"
    <*> internAtom c "_NET_WM_NAME"
    <*> internAtom c "WM_CLASS"
    <*> internAtom c "WM_SIZE_HINTS"
    <*> internAtom c "WM_NORMAL_HINTS"
    <*> internAtom c "WM_PROTOCOLS"
    <*> internAtom c "WM_DELETE_WINDOW"
    <*> internAtom c "CLIPBOARD"
    <*> internAtom c "TARGETS"
    <*> internAtom c "image/png"
    <*> internAtom c "INCR"
    <*> internAtom c "HSGUI_SELECTION"
    <*> internAtom c "_NET_WM_STATE"
    <*> internAtom c "_NET_WM_STATE_MAXIMIZED_VERT"
    <*> internAtom c "_NET_WM_STATE_MAXIMIZED_HORZ"
    <*> internAtom c "_NET_WM_MOVERESIZE"
    <*> internAtom c "WM_CHANGE_STATE"
    <*> internAtom c "WM_TRANSIENT_FOR"
    <*> internAtom c "_NET_WM_WINDOW_TYPE"
    <*> internAtom c "_NET_WM_WINDOW_TYPE_NORMAL"
    <*> internAtom c "_NET_WM_WINDOW_TYPE_DIALOG"

loopHost :: IO ()
loopHost = do
  x <- current
  let go = do
        q <- readIORef (xhQuit x)
        unless q $ do
          m <- takeOne (xhConn x)
          case m of
            Just ev -> do
              handle x ev
              go
            Nothing -> do
              -- Events only mark the window. Paint once after the batch,
              -- so a hover is not a full redraw on every motion.
              flushDirty x
              (xr, wr) <- pollRead (xFd (xhConn x)) (xhWake x) (-1)
              when wr $ do
                readByte (xhWake x)
                drainPosted
              when xr $ do
                ok <- ingest (xhConn x)
                unless ok (writeIORef (xhQuit x) True)
              go
  go

quitHost :: IO ()
quitHost = do
  m <- readIORef hostRef
  case m of
    Just x -> writeIORef (xhQuit x) True
    Nothing -> pure ()

current :: IO XHost
current = do
  m <- readIORef hostRef
  case m of
    Just x -> pure x
    Nothing -> fail "HsGUI: X11 is not initialised"

showWindow :: XHost -> Widget -> IO ()
showWindow x widget = do
  (dw, dh) <- getDefaultSize widget
  title <- getTitle widget
  let sc = xhScale x
      pw = max sc (max 1 dw * sc)
      ph = max sc (max 1 dh * sc)
  wid <- createSimpleWindow (xhConn x) (xRoot (xhConn x)) 0 0 pw ph stdEventMask
  hw <- newHost widget wid pw ph
  modifyIORef' (xhWins x) (hw :)
  parent <- parentX x widget
  applyProps x hw parent title pw ph
  attachSurface widget (native x hw)
  mapWindow (xhConn x) wid
  draw x hw

newHost :: Widget -> Word32 -> Int -> Int -> IO HostWindow
newHost widget wid pw ph = do
  wr <- newIORef pw
  hr <- newIORef ph
  mx <- newIORef False
  alive <- newIORef True
  dirty <- newIORef False
  drawing <- newIORef False
  pure HostWindow
    { hwWidget = widget
    , hwId = wid
    , hwPw = wr
    , hwPh = hr
    , hwMax = mx
    , hwAlive = alive
    , hwDirty = dirty
    , hwDrawing = drawing
    }

parentX :: XHost -> Widget -> IO (Maybe Word32)
parentX x widget = do
  mp <- parentOf widget
  case mp of
    Nothing -> pure Nothing
    Just parent -> fmap hwId <$> findWidget x parent

applyProps :: XHost -> HostWindow -> Maybe Word32 -> T.Text -> Int -> Int -> IO ()
applyProps x hw parent title pw ph = do
  let c = xhConn x
      a = xhAtoms x
      win = hwId hw
      kind = case parent of
        Just _ -> aDialog a
        Nothing -> aNormal a
  setXTitle x win title
  changeProp8 c win (aWmClass a) (aString a) (BC.pack "hsgui\0HsGUI\0")
  changeProp32 c win (aNormalHints a) (aSizeHints a) (sizeHints pw ph)
  changeProp32 c win (aProtocols a) (aAtom a) [aDelete a]
  changeProp32 c win (aType a) (aAtom a) [kind]
  case parent of
    Just pid -> changeProp32 c win (aTransient a) (aWindow a) [pid]
    Nothing -> pure ()

setXTitle :: XHost -> Word32 -> T.Text -> IO ()
setXTitle x win title = do
  let bs = TE.encodeUtf8 title
      a = xhAtoms x
      c = xhConn x
  changeProp8 c win (aNetName a) (aUtf8 a) bs
  changeProp8 c win (aWmName a) (aString a) bs

sizeHints :: Int -> Int -> [Word32]
sizeHints pw ph =
  let w = fromIntegral pw
      h = fromIntegral ph
      z = 0 :: Word32
  in [24, z, z, w, h, w, h, z, z, z, z, z, z, z, z, z, z, z]

native :: XHost -> HostWindow -> Surface
native x hw = Surface
  { surfaceInvalidate = markDirty hw
  , surfaceSetTitle = setXTitle x (hwId hw)
  , surfaceMove = moveResize x hw 8
  , surfaceResize = \edge -> moveResize x hw (ewmhDir edge)
  , surfaceMinimize = iconify x hw
  , surfaceToggleMaximize = toggleMax x hw
  , surfaceMaximized = readIORef (hwMax hw)
  , surfaceDestroy = forget x hw True
  }

moveResize :: XHost -> HostWindow -> Word32 -> IO ()
moveResize x hw dir = do
  rx <- readIORef (xhRootX x)
  ry <- readIORef (xhRootY x)
  sendClientMessage (xhConn x) (xRoot (xhConn x)) (hwId hw) (aMove (xhAtoms x))
    [fromIntegral (max 0 rx), fromIntegral (max 0 ry), dir, 1, 1]

iconify :: XHost -> HostWindow -> IO ()
iconify x hw =
  sendClientMessage (xhConn x) (xRoot (xhConn x)) (hwId hw) (aChange (xhAtoms x))
    [3, 0, 0, 0, 0]

toggleMax :: XHost -> HostWindow -> IO ()
toggleMax x hw = do
  maxed <- readIORef (hwMax hw)
  sendClientMessage (xhConn x) (xRoot (xhConn x)) (hwId hw) (aState (xhAtoms x))
    [2, aMaxV (xhAtoms x), aMaxH (xhAtoms x), 1, 0]
  writeIORef (hwMax hw) (not maxed)

ewmhDir :: ResizeEdge -> Word32
ewmhDir EdgeNW = 0
ewmhDir EdgeN = 1
ewmhDir EdgeNE = 2
ewmhDir EdgeE = 3
ewmhDir EdgeSE = 4
ewmhDir EdgeS = 5
ewmhDir EdgeSW = 6
ewmhDir EdgeW = 7

forget :: XHost -> HostWindow -> Bool -> IO ()
forget x hw destroy = do
  alive <- readIORef (hwAlive hw)
  when alive $ do
    writeIORef (hwAlive hw) False
    release (hwWidget hw)
    when destroy (xDestroyWindow (xhConn x) (hwId hw))
    modifyIORef' (xhWins x) (filter (\w -> hwId w /= hwId hw))
    rest <- readIORef (xhWins x)
    when (null rest) (writeIORef (xhQuit x) True)

findId :: XHost -> Word32 -> IO (Maybe HostWindow)
findId x wid = find (\hw -> hwId hw == wid) <$> readIORef (xhWins x)

findWidget :: XHost -> Widget -> IO (Maybe HostWindow)
findWidget x widget =
  find (\hw -> sameWidget (hwWidget hw) widget) <$> readIORef (xhWins x)

withWin :: XHost -> Word32 -> (HostWindow -> IO ()) -> IO ()
withWin x wid f = do
  mh <- findId x wid
  case mh of
    Just hw -> f hw
    Nothing -> pure ()

markDirty :: HostWindow -> IO ()
markDirty hw = do
  alive <- readIORef (hwAlive hw)
  when alive (writeIORef (hwDirty hw) True)

flushDirty :: XHost -> IO ()
flushDirty x = do
  wins <- readIORef (xhWins x)
  mapM_ (paintIfDirty x) wins

paintIfDirty :: XHost -> HostWindow -> IO ()
paintIfDirty x hw = do
  alive <- readIORef (hwAlive hw)
  dirty <- readIORef (hwDirty hw)
  when (alive && dirty) (draw x hw)

draw :: XHost -> HostWindow -> IO ()
draw x hw = do
  alive <- readIORef (hwAlive hw)
  when alive $ do
    busy <- readIORef (hwDrawing hw)
    if busy
      then writeIORef (hwDirty hw) True
      else do
        writeIORef (hwDrawing hw) True
        writeIORef (hwDirty hw) False
        paint x hw `onException` writeIORef (hwDrawing hw) False
        writeIORef (hwDrawing hw) False
        again <- readIORef (hwDirty hw)
        when again (draw x hw)

paint :: XHost -> HostWindow -> IO ()
paint x hw = do
  pw <- readIORef (hwPw hw)
  ph <- readIORef (hwPh hw)
  let sc = max 1 (xhScale x)
      lw = max 1 (pw `div` sc)
      lh = max 1 (ph `div` sc)
  when (pw > 0 && ph > 0 && pw <= 8192 && ph <= 8192) $ do
    _ <- consumeDamage (hwWidget hw)
    frame <- renderWidget (hwWidget hw) lw lh sc pw ph
    withStorableArray frame $ \ptr ->
      putImageBGRA (xhConn x) (hwId hw) (ptr :: Ptr Word8) pw ph

handle :: XHost -> XEvent -> IO ()
handle x ev = case ev of
  XKey press code time _ex _ey state wid ->
    withWin x wid $ \hw -> onKey x hw press code time state
  XButton press button time ex ey rx ry wid ->
    withWin x wid $ \hw -> onButton x hw press button time ex ey rx ry
  XMotion ex ey rx ry wid ->
    withWin x wid $ \hw -> onMotion x hw ex ey rx ry
  XLeave wid ->
    withWin x wid onLeave
  XFocus gained wid ->
    when gained $ withWin x wid $ \hw -> do
      covered <- bringModal x (hwWidget hw)
      unless covered (noteActive (hwWidget hw))
  XExpose wid count ->
    when (count == 0) (withWin x wid markDirty)
  XConfigure wid w h ->
    when (w > 0 && h > 0) $ withWin x wid $ \hw -> do
      writeIORef (hwPw hw) w
      writeIORef (hwPh hw) h
      markDirty hw
  XDestroy wid -> do
    mh <- findId x wid
    case mh of
      Just hw -> forget x hw False
      Nothing -> pure ()
  XClient win typ d0 _d1 _d2 _d3 _d4
    | typ == aProtocols (xhAtoms x) && d0 == aDelete (xhAtoms x) ->
        withWin x win $ \hw -> requestClose (hwWidget hw)
  XClient _ _ _ _ _ _ _ -> pure ()
  XSelRequest _ _ _ _ _ _ -> answerRequest x ev
  XSelClear time sel -> clearSelection x time sel
  XSelNotify _ _ _ _ _ -> pure ()
  XProperty _ _ _ -> pure ()
  XMapping -> do
    keys <- readKeysyms (xhConn x)
    writeIORef (xhKeys x) keys
  XOther _ -> pure ()

onKey :: XHost -> HostWindow -> Bool -> Int -> Word32 -> Int -> IO ()
onKey x hw press code time state = do
  writeIORef (xhTime x) time
  let widget = hwWidget hw
  covered <- bringModal x widget
  unless covered $ do
    noteActive widget
    keys <- readIORef (xhKeys x)
    let (lo, up) = groupSyms keys code state
        ctrl = state .&. 4 /= 0
    if ctrl && isLatin 'c' lo up
      then when press (copyEvent widget)
      else if ctrl && isLatin 'v' lo up
        then when press (pasteEvent widget)
        else if ctrl && isLatin 'z' lo up
          then when press (undoEvent widget)
          else case toKey (chosen lo up state) of
            Nothing -> pure ()
            Just key ->
              keyEvent widget (if press then Press else Release) key

onButton
  :: XHost -> HostWindow -> Bool -> Int -> Word32 -> Int -> Int -> Int -> Int -> IO ()
onButton x hw press button time ex ey rx ry = do
  writeIORef (xhTime x) time
  noteRoot x rx ry
  let widget = hwWidget hw
      at = pointerScroll widget (place x ex) (place x ey) ScrollLines
  case button of
    4 | press -> swallow widget (at (-120))
    5 | press -> swallow widget (at 120)
    n | n >= 1 && n <= 3 ->
      let act = pointerButton widget (toButton n)
            (if press then Press else Release) (place x ex) (place x ey)
      in if press
        then do
          covered <- bringModal x widget
          unless covered $ do
            noteActive widget
            act
        else swallow widget act
    _ -> pure ()

onMotion :: XHost -> HostWindow -> Int -> Int -> Int -> Int -> IO ()
onMotion x hw ex ey rx ry = do
  noteRoot x rx ry
  swallow (hwWidget hw) (pointerMove (hwWidget hw) (place x ex) (place x ey))

onLeave :: HostWindow -> IO ()
onLeave hw = swallow (hwWidget hw) (pointerLeave (hwWidget hw))

swallow :: Widget -> IO () -> IO ()
swallow widget act = do
  covered <- coveredByModal widget
  unless covered act

noteRoot :: XHost -> Int -> Int -> IO ()
noteRoot x rx ry = do
  writeIORef (xhRootX x) rx
  writeIORef (xhRootY x) ry

place :: XHost -> Int -> Int
place x v = v `div` max 1 (xhScale x)

toButton :: Int -> MouseButton
toButton 1 = LeftButton
toButton 2 = MiddleButton
toButton _ = RightButton

bringModal :: XHost -> Widget -> IO Bool
bringModal x widget = do
  m <- focusOwner widget
  case m of
    Nothing -> pure False
    Just modal -> do
      mh <- findWidget x modal
      case mh of
        Just hw -> do
          raiseWindow (xhConn x) (hwId hw)
          t <- readIORef (xhTime x)
          setInputFocus (xhConn x) (hwId hw) t
        Nothing -> pure ()
      pure True

coveredByModal :: Widget -> IO Bool
coveredByModal widget = do
  m <- focusOwner widget
  case m of
    Nothing -> pure False
    Just _ -> pure True

groupSyms :: Keysyms -> Int -> Int -> (Word32, Word32)
groupSyms keys code state =
  let group = fromIntegral ((state `shiftR` 13) .&. 3) :: Int
      base = group * 2
      lo0 = keysymOf keys code base
      up0 = keysymOf keys code (base + 1)
  in if lo0 == 0 && up0 == 0 && base /= 0
    then (keysymOf keys code 0, keysymOf keys code 1)
    else (lo0, up0)

chosen :: Word32 -> Word32 -> Int -> Word32
chosen lo up state =
  let shift = state .&. 1 /= 0
      lock = state .&. 2 /= 0
      letters = letterSym lo && letterSym up
      upper = if letters then shift /= lock else shift
  in if upper && up /= 0 then up else lo

letterSym :: Word32 -> Bool
letterSym ks
  | ks >= 0x41 && ks <= 0x5A = True
  | ks >= 0x61 && ks <= 0x7A = True
  | ks >= 0x6C0 && ks <= 0x6FF = True
  | ks == 0x6A3 || ks == 0x6B3 = True
  | ks >= 0x01000000 && ks <= 0x0100FFFF =
      isLetter (chr (fromIntegral (ks - 0x01000000)))
  | otherwise = False

isLatin :: Char -> Word32 -> Word32 -> Bool
isLatin ch lo up = letter lo == Just ch || letter up == Just ch

letter :: Word32 -> Maybe Char
letter ks
  | ks >= 65 && ks <= 90 = Just (chr (fromIntegral (ks + 32)))
  | ks >= 97 && ks <= 122 = Just (chr (fromIntegral ks))
  | otherwise = Nothing

toKey :: Word32 -> Maybe Key
toKey ks
  | ks == 0 || isModifier ks = Nothing
  | otherwise = Just $ case special ks of
      Just key -> key
      Nothing -> case cyr ks of
        Just ch -> KeyChar ch
        Nothing -> case uni ks of
          Just ch -> KeyChar ch
          Nothing -> KeyUnknown

isModifier :: Word32 -> Bool
isModifier ks =
  (ks >= 0xFFE0 && ks <= 0xFFEE) || ks == 0xFE03 || ks == 0xFF7E

special :: Word32 -> Maybe Key
special ks
  | ks == 0xFF1B = Just KeyEscape
  | ks == 0xFF09 = Just KeyTab
  | ks == 0xFF0D || ks == 0xFF8D = Just KeyReturn
  | ks == 0xFF08 = Just KeyBackspace
  | ks == 0xFFFF || ks == 0xFF9F = Just KeyDelete
  | ks == 0xFF50 || ks == 0xFF95 = Just KeyHome
  | ks == 0xFF57 || ks == 0xFF9C = Just KeyEnd
  | ks == 0xFF51 || ks == 0xFF96 = Just KeyLeft
  | ks == 0xFF53 || ks == 0xFF98 = Just KeyRight
  | ks == 0xFF52 || ks == 0xFF97 = Just KeyUp
  | ks == 0xFF54 || ks == 0xFF99 = Just KeyDown
  | ks == 0xFF55 || ks == 0xFF9A = Just KeyPageUp
  | ks == 0xFF56 || ks == 0xFF9B = Just KeyPageDown
  | ks == 0x20 || ks == 0xFF80 = Just KeySpace
  | ks >= 0xFFB0 && ks <= 0xFFB9 =
      Just (KeyChar (chr (ord '0' + fromIntegral (ks - 0xFFB0))))
  | otherwise = Nothing

cyr :: Word32 -> Maybe Char
cyr ks
  | ks >= 0x6C0 && ks <= 0x6DF = charAt cyrLower (fromIntegral (ks - 0x6C0))
  | ks >= 0x6E0 && ks <= 0x6FF = charAt cyrUpper (fromIntegral (ks - 0x6E0))
  | ks == 0x6A3 = Just 'ё'
  | ks == 0x6B3 = Just 'Ё'
  | otherwise = Nothing

cyrLower :: String
cyrLower = "юабцдефгхийклмнопярстужвьызшэщчъ"

cyrUpper :: String
cyrUpper = "ЮАБЦДЕФГХИЙКЛМНОПЯРСТУЖВЬЫЗШЭЩЧЪ"

charAt :: String -> Int -> Maybe Char
charAt xs i
  | i < 0 || i >= length xs = Nothing
  | otherwise = Just (xs !! i)

uni :: Word32 -> Maybe Char
uni ks
  | ks >= 32 && ks < 127 = Just (chr (fromIntegral ks))
  | ks >= 0xA0 && ks <= 0xFF = Just (chr (fromIntegral ks))
  | ks >= 0x01000000 && ks <= 0x0110FFFF =
      Just (chr (fromIntegral (ks - 0x01000000)))
  | otherwise = Nothing

writeClipboard :: XHost -> Clipboard -> IO ()
writeClipboard x clip = do
  writeIORef (xhClip x) (Just clip)
  writeIORef (xhOwns x) True
  t <- readIORef (xhTime x)
  setSelectionOwner (xhConn x) (xhSelWin x) (aClipboard (xhAtoms x)) t

readClipboard :: XHost -> IO (Maybe Clipboard)
readClipboard x = do
  owns <- readIORef (xhOwns x)
  if owns
    then readIORef (xhClip x)
    else do
      img <- fetchTarget x (aPng (xhAtoms x))
      case img >>= decodeImage x of
        Just clip -> pure (Just clip)
        Nothing -> do
          utf <- fetchTarget x (aUtf8 (xhAtoms x))
          case utf >>= cleanText of
            Just clip -> pure (Just clip)
            Nothing -> do
              str <- fetchTarget x (aString (xhAtoms x))
              pure (str >>= cleanText)

fetchTarget :: XHost -> Word32 -> IO (Maybe B.ByteString)
fetchTarget x target = do
  let conn = xhConn x
      win = xhSelWin x
      prop = aSelProp (xhAtoms x)
      sel = aClipboard (xhAtoms x)
  t <- readIORef (xhTime x)
  convertSelection conn win sel target prop t
  dl <- deadline 2000
  mp <- pumpUntil x (matchNotify win sel target) dl
  case mp of
    Nothing -> pure Nothing
    Just 0 -> pure Nothing
    Just p -> do
      (typ, _, bs) <- getProperty conn win p True
      if typ == aIncr (xhAtoms x)
        then Just <$> readIncr x win p
        else pure (Just bs)

readIncr :: XHost -> Word32 -> Word32 -> IO B.ByteString
readIncr x win prop = do
  dl <- deadline 8000
  go B.empty 0 dl
  where
    go acc n dl
      | n >= 8 * 1024 * 1024 = pure acc
      | otherwise = do
          m <- pumpUntil x (matchProp win prop) dl
          case m of
            Nothing -> pure acc
            Just () -> do
              (_, _, chunk) <- getProperty (xhConn x) win prop True
              if B.null chunk
                then pure acc
                else go (acc <> chunk) (n + B.length chunk) dl

matchNotify :: Word32 -> Word32 -> Word32 -> XEvent -> Maybe Word32
matchNotify win sel target (XSelNotify _ req s tg prop)
  | req == win && s == sel && tg == target = Just prop
matchNotify _ _ _ _ = Nothing

matchProp :: Word32 -> Word32 -> XEvent -> Maybe ()
matchProp win prop (XProperty w a False)
  | w == win && a == prop = Just ()
matchProp _ _ _ = Nothing

pumpUntil :: XHost -> (XEvent -> Maybe a) -> Word64 -> IO (Maybe a)
pumpUntil x accept dl = do
  held <- newIORef ([] :: [XEvent])
  let finish r = do
        evs <- readIORef held
        pushEvents (xhConn x) evs
        pure r
      loop = do
        m <- takeOne (xhConn x)
        case m of
          Just ev -> case accept ev of
            Just a -> finish (Just a)
            Nothing -> case ev of
              XSelRequest _ _ _ _ _ _ -> do
                answerRequest x ev
                loop
              XSelClear time sel -> do
                clearSelection x time sel
                loop
              other -> do
                modifyIORef' held (\q -> q ++ [other])
                loop
          Nothing -> do
            ms <- remaining dl
            if ms <= 0
              then finish Nothing
              else do
                (xr, wr) <- pollRead (xFd (xhConn x)) (xhWake x) ms
                when wr $ do
                  readByte (xhWake x)
                  drainPosted
                if not xr
                  then finish Nothing
                  else do
                    ok <- ingest (xhConn x)
                    if ok then loop else finish Nothing
  loop

deadline :: Int -> IO Word64
deadline ms = do
  now <- getMonotonicTimeNSec
  pure (now + fromIntegral ms * 1000000)

remaining :: Word64 -> IO Int
remaining dl = do
  now <- getMonotonicTimeNSec
  if now >= dl
    then pure 0
    else pure (fromIntegral (min 600000 ((dl - now) `div` 1000000)))

answerRequest :: XHost -> XEvent -> IO ()
answerRequest x (XSelRequest time _owner requestor sel target prop0) = do
  let atoms = xhAtoms x
      conn = xhConn x
      prop = if prop0 == 0 then target else prop0
      reply p = sendSelectionNotify conn requestor time requestor sel target p
  clip <- readIORef (xhClip x)
  let mine = sel == aClipboard atoms
  case clip of
    Just c | mine && target == aTargets atoms -> do
      changeProp32 conn requestor prop (aAtom atoms) (targetList atoms c)
      reply prop
    Just (ClipText t) | mine && isText atoms target -> do
      changeProp8 conn requestor prop target (encodeText t)
      reply prop
    Just (ClipImage w h px) | mine && target == aPng atoms -> do
      changeProp8 conn requestor prop target (encodePng w h px)
      reply prop
    _ -> reply 0
answerRequest _ _ = pure ()

isText :: Atoms -> Word32 -> Bool
isText a target = target == aUtf8 a || target == aString a

targetList :: Atoms -> Clipboard -> [Word32]
targetList a (ClipText _) = [aTargets a, aUtf8 a, aString a]
targetList a (ClipImage _ _ _) = [aTargets a, aPng a]

clearSelection :: XHost -> Word32 -> Word32 -> IO ()
clearSelection x _time sel =
  when (sel == aClipboard (xhAtoms x)) $ do
    writeIORef (xhOwns x) False
    writeIORef (xhClip x) Nothing

encodeText :: T.Text -> B.ByteString
encodeText t =
  TE.encodeUtf8
    (T.replace (T.pack "\r\n") (T.pack "\n") (T.filter (/= '\0') t))

cleanText :: B.ByteString -> Maybe Clipboard
cleanText bs = case TE.decodeUtf8' (B.takeWhile (/= 0) bs) of
  Left _ -> Nothing
  Right t ->
    let s = T.filter (/= '\0')
          (T.replace (T.pack "\r") (T.pack "\n")
            (T.replace (T.pack "\r\n") (T.pack "\n") t))
    in if T.null s then Nothing else Just (ClipText s)

decodeImage :: XHost -> B.ByteString -> Maybe Clipboard
decodeImage x bs = do
  (w, h, px) <- decodePng bs
  (lw, lh, logical) <- logicalImage (max 1 (xhScale x)) w h px
  pure (ClipImage lw lh logical)
