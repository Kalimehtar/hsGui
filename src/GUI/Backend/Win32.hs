module GUI.Backend.Win32
  ( initHost
  , loopHost
  , quitHost
  ) where

import Control.Exception (SomeException, onException, try)
import Control.Monad (unless, void, when)
import Data.Array.Storable (withStorableArray)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.ByteString as B
import Data.Bits
import Data.Int (Int16, Int32, Int64)
import Data.IORef
import Data.Word (Word8, Word16, Word32)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.Types (CIntPtr (..), CSize (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (IntPtr, Ptr, castPtr, intPtrToPtr, nullPtr)
import Foreign.Storable (peek, peekByteOff, poke, pokeByteOff)
import Graphics.Win32 hiding
  ( nullPtr
  , try
  , c_OpenClipboard
  , c_CloseClipboard
  , c_GetClipboardData
  )
import {-# SOURCE #-} GUI.Application (drainPosted, setHostWake)
import GUI.Dispatch
  ( copyEvent
  , cutEvent
  , keyEvent
  , pasteEvent
  , pointerButton
  , pointerLeave
  , pointerMove
  , pointerScroll
  , selectAllEvent
  , undoEvent
  )
import GUI.HostHooks (Clipboard (..), HostHooks (..), setHostHooks)
import GUI.Image (logicalImage)
import GUI.Modal (focusOwner, noteActive, parentOf, release)
import GUI.Render (renderWidget)
import GUI.Surface (Surface (..))
import GUI.Types
import GUI.Widget (Widget, lookupWidget)
import GUI.Widget.Window
import System.IO.Unsafe (unsafePerformIO)
import System.Win32.DLL (getModuleHandle)

foreign import ccall unsafe "SetProcessDpiAwarenessContext"
  c_SetProcessDpiAwarenessContext :: Ptr () -> IO Bool

foreign import ccall unsafe "GetDpiForWindow"
  c_GetDpiForWindow :: HWND -> IO Word32

foreign import ccall unsafe "GetDpiForSystem"
  c_GetDpiForSystem :: IO Word32

foreign import ccall unsafe "PostQuitMessage"
  c_PostQuitMessage :: Int32 -> IO ()

-- safe: both send WM_CAPTURECHANGED into this thread before returning.
foreign import ccall safe "SetCapture"
  c_SetCapture :: HWND -> IO HWND

foreign import ccall safe "ReleaseCapture"
  c_ReleaseCapture :: IO Bool

foreign import ccall unsafe "IsZoomed"
  c_IsZoomed :: HWND -> IO Bool

foreign import ccall unsafe "LoadCursorW"
  c_LoadCursorW :: HINSTANCE -> Ptr () -> IO HCURSOR

foreign import ccall unsafe "CreateDIBSection"
  c_CreateDIBSection
    :: HDC -> Ptr () -> Word32 -> Ptr (Ptr Word8) -> Ptr () -> Word32 -> IO HBITMAP

foreign import ccall unsafe "TrackMouseEvent"
  c_TrackMouseEvent :: Ptr () -> IO Bool

foreign import ccall unsafe "GetKeyState"
  c_GetKeyState :: Int32 -> IO Int16

foreign import ccall unsafe "GetAsyncKeyState"
  c_GetAsyncKeyState :: Int32 -> IO Int16

foreign import ccall unsafe "SystemParametersInfoW"
  c_SystemParametersInfoW :: Word32 -> Word32 -> Ptr Word32 -> Word32 -> IO Bool

wM_MOUSEWHEEL :: WindowMessage
wM_MOUSEWHEEL = 0x020A

foreign import ccall unsafe "OpenClipboard"
  c_OpenClipboard :: Ptr () -> IO Bool

foreign import ccall unsafe "CloseClipboard"
  c_CloseClipboard :: IO Bool

foreign import ccall unsafe "IsClipboardFormatAvailable"
  c_IsClipboardFormatAvailable :: Word32 -> IO Bool

foreign import ccall unsafe "GetClipboardData"
  c_GetClipboardData :: Word32 -> IO (Ptr ())

foreign import ccall unsafe "GlobalAlloc"
  c_GlobalAlloc :: Word32 -> CSize -> IO (Ptr ())

foreign import ccall unsafe "GlobalFree"
  c_GlobalFree :: Ptr () -> IO (Ptr ())

foreign import ccall unsafe "GlobalLock"
  c_GlobalLock :: Ptr () -> IO (Ptr Word8)

foreign import ccall unsafe "GlobalUnlock"
  c_GlobalUnlock :: Ptr () -> IO Bool

foreign import ccall unsafe "GlobalSize"
  c_GlobalSize :: Ptr () -> IO CSize

foreign import ccall safe "comdlg32.dll GetOpenFileNameW"
  c_GetOpenFileNameW :: Ptr () -> IO Bool

foreign import ccall safe "comdlg32.dll GetSaveFileNameW"
  c_GetSaveFileNameW :: Ptr () -> IO Bool

foreign import ccall unsafe "comdlg32.dll CommDlgExtendedError"
  c_CommDlgExtendedError :: IO Word32

wM_MOUSELEAVE :: WindowMessage
wM_MOUSELEAVE = 0x02A3

wM_CAPTURECHANGED :: WindowMessage
wM_CAPTURECHANGED = 0x0215

wM_DPICHANGED :: WindowMessage
wM_DPICHANGED = 0x02E0

data HostWin = HostWin
  { hwWidget :: !Widget
  , hwScale :: !(IORef Int)
  , hwMem :: !(IORef (Maybe (HDC, HBITMAP, Ptr Word8, Int, Int)))
  , hwTrack :: !(IORef Bool)
  , hwPainting :: !(IORef Bool)
  }

{-# NOINLINE classRef #-}
classRef :: IORef (Maybe ClassName)
classRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE clipScale #-}
clipScale :: IORef Int
clipScale = unsafePerformIO (newIORef 1)

{-# NOINLINE hostHwnd #-}
hostHwnd :: IORef (Maybe HWND)
hostHwnd = unsafePerformIO (newIORef Nothing)

-- Every live top-level window. Closing one quits only when it was the last.
{-# NOINLINE hostWindows #-}
hostWindows :: IORef [HWND]
hostWindows = unsafePerformIO (newIORef [])

{-# NOINLINE shownWindows #-}
shownWindows :: IORef [(Widget, HWND)]
shownWindows = unsafePerformIO (newIORef [])

initHost :: IO ()
initHost = do
  setHostWake wakeWindow
  _ <- c_SetProcessDpiAwarenessContext (intPtrToPtr (-4))
  hinst <- getModuleHandle Nothing
  cursor <- c_LoadCursorW nullPtr (intPtrToPtr 32512)
  brush <- getStockBrush nULL_BRUSH
  let cls = mkClassName "HsGUI"
  atom <- registerClass
    (cS_HREDRAW .|. cS_VREDRAW, hinst, Nothing, Just cursor, Just brush, Nothing, cls)
  case atom of
    Nothing -> fail "HsGUI: RegisterClass failed"
    Just _ -> pure ()
  writeIORef classRef (Just cls)
  setHostHooks
    HostHooks
      { hookShow = showWidget hinst cls
      , hookPaste = readClipboard
      , hookCopy = writeClipboard
      , hookOpenFile = \t f d -> chooseFile False t f d ""
      , hookSaveFile = chooseFile True
      }

quitHost :: IO ()
quitHost = c_PostQuitMessage 0

wakeWindow :: IO ()
wakeWindow = do
  mh <- readIORef hostHwnd
  case mh of
    Nothing -> pure ()
    Just hwnd -> postMessage (Just hwnd) wM_APP 0 0

loopHost :: IO ()
loopHost = allocaMessage $ \msg -> do
  continue <- getMessage msg Nothing
  when continue $ do
    _ <- translateMessage msg
    _ <- dispatchMessage msg
    loopHost

showWidget :: HINSTANCE -> ClassName -> Widget -> IO ()
showWidget hinst cls widget = do
  title <- getTitle widget
  (lw, lh) <- getDefaultSize widget
  dpi <- c_GetDpiForSystem
  let scale = dpiScale dpi
      physW = lw * scale
      physH = lh * scale
  writeIORef clipScale scale
  (winW, winH) <- frameSize physW physH
  host <-
    HostWin widget
      <$> newIORef scale
      <*> newIORef Nothing
      <*> newIORef False
      <*> newIORef False
  owner <- parentHwnd widget
  hwnd <- createWindow
    cls
    (T.unpack title)
    wS_OVERLAPPEDWINDOW
    Nothing
    Nothing
    (Just winW)
    (Just winH)
    owner
    Nothing
    hinst
    (wndProc host)
  modifyIORef' hostWindows (hwnd :)
  modifyIORef' shownWindows ((widget, hwnd) :)
  writeIORef hostHwnd (Just hwnd)
  wakeWindow
  attachSurface widget (makeSurface host hwnd)
  _ <- showWindow hwnd sW_SHOW
  invalidateRect (Just hwnd) Nothing True

forgetWindow :: HWND -> IO ()
forgetWindow hwnd = do
  modifyIORef' hostWindows (filter (/= hwnd))
  modifyIORef' shownWindows (filter (\(_, h) -> h /= hwnd))
  rest <- readIORef hostWindows
  cur <- readIORef hostHwnd
  when (cur == Just hwnd) (writeIORef hostHwnd (listToMaybe rest))
  when (null rest) quitHost

parentHwnd :: Widget -> IO (Maybe HWND)
parentHwnd widget = do
  mp <- parentOf widget
  case mp of
    Nothing -> pure Nothing
    Just parent -> lookupShown parent

lookupShown :: Widget -> IO (Maybe HWND)
lookupShown widget = lookupWidget widget <$> readIORef shownWindows

-- Move the foreground to the modal form that covers this window.
bringModal :: Widget -> IO Bool
bringModal widget = do
  m <- focusOwner widget
  case m of
    Nothing -> pure False
    Just modal -> do
      mh <- lookupShown modal
      case mh of
        Just hwnd -> void (c_SetForegroundWindow hwnd)
        Nothing -> pure ()
      pure True

coveredByModal :: Widget -> IO Bool
coveredByModal widget = do
  m <- focusOwner widget
  case m of
    Nothing -> pure False
    Just _ -> pure True

passClick :: HostWin -> IO () -> IO ()
passClick host act = do
  covered <- bringModal (hwWidget host)
  unless covered $ do
    noteActive (hwWidget host)
    act

makeSurface :: HostWin -> HWND -> Surface
makeSurface host hwnd = Surface
  { surfaceInvalidate = do
      invalidateRect (Just hwnd) Nothing True
      -- WM_PAINT is postponed while the mouse keeps moving, so a hover
      -- highlight waited until the pointer stopped. Paint it now.
      painting <- readIORef (hwPainting host)
      unless painting $ void (c_UpdateWindow hwnd)
  , surfaceSetTitle = setWindowText hwnd . T.unpack
  , surfaceMove = pure ()
  , surfaceResize = \_ -> pure ()
  , surfaceMinimize = do
      _ <- showWindow hwnd sW_MINIMIZE
      pure ()
  , surfaceToggleMaximize = do
      zoomed <- c_IsZoomed hwnd
      _ <- showWindow hwnd (if zoomed then sW_RESTORE else sW_MAXIMIZE)
      pure ()
  , surfaceMaximized = c_IsZoomed hwnd
  , surfaceDestroy = destroyWindow hwnd
  }

wndProc :: HostWin -> HWND -> WindowMessage -> WPARAM -> LPARAM -> IO LRESULT
wndProc host hwnd msg wp lp
  | msg == wM_ERASEBKGND = pure 1
  | msg == wM_SIZE = pure 0
  | msg == wM_PAINT = do
      paintHost host hwnd
      pure 0
  | msg == wM_CLOSE = do
      requestClose (hwWidget host)
      pure 0
  | msg == wM_DESTROY = do
      freeDib host
      release (hwWidget host)
      forgetWindow hwnd
      pure 0
  | msg == wM_ACTIVATE = do
      let active = (fromIntegral wp :: Word32) .&. 0xFFFF /= 0
      when active $ do
        covered <- bringModal (hwWidget host)
        unless covered (noteActive (hwWidget host))
      defWindowProc (Just hwnd) msg wp lp
  | msg == wM_MOUSEMOVE = do
      covered <- coveredByModal (hwWidget host)
      unless covered $ do
        trackLeave hwnd host
        (x, y) <- scaledPoint host lp
        pointerMove (hwWidget host) x y
      pure 0
  | msg == wM_LBUTTONDOWN = do
      covered <- bringModal (hwWidget host)
      unless covered $ do
        noteActive (hwWidget host)
        _ <- c_SetCapture hwnd
        click host LeftButton lp Press
      pure 0
  | msg == wM_LBUTTONUP = do
      covered <- coveredByModal (hwWidget host)
      unless covered $ do
        _ <- c_ReleaseCapture
        click host LeftButton lp Release
      pure 0
  | msg == wM_CAPTURECHANGED = pure 0
  | msg == wM_RBUTTONDOWN = do
      passClick host (click host RightButton lp Press)
      pure 0
  | msg == wM_RBUTTONUP = do
      covered <- coveredByModal (hwWidget host)
      unless covered (click host RightButton lp Release)
      pure 0
  | msg == wM_MBUTTONDOWN = do
      passClick host (click host MiddleButton lp Press)
      pure 0
  | msg == wM_MBUTTONUP = do
      covered <- coveredByModal (hwWidget host)
      unless covered (click host MiddleButton lp Release)
      pure 0
  | msg == wM_MOUSEWHEEL = do
      covered <- coveredByModal (hwWidget host)
      unless covered (wheel host hwnd wp lp)
      pure 0
  | msg == wM_MOUSELEAVE = do
      covered <- coveredByModal (hwWidget host)
      unless covered $ do
        writeIORef (hwTrack host) False
        pointerLeave (hwWidget host)
      pure 0
  | msg == wM_KEYDOWN = do
      covered <- bringModal (hwWidget host)
      unless covered $ do
        noteActive (hwWidget host)
        syncCtrl <- c_GetKeyState 0x11
        asyncCtrl <- c_GetAsyncKeyState 0x11
        -- Async as well as the queued state: injected Ctrl is visible either way.
        let vk = fromIntegral wp :: Word32
            ctrl = syncCtrl < 0 || asyncCtrl < 0
        if ctrl && vk == 0x56
          then pasteEvent (hwWidget host)
          else if ctrl && vk == 0x43
            then copyEvent (hwWidget host)
            else if ctrl && vk == 0x58
              then cutEvent (hwWidget host)
              else if ctrl && vk == 0x41
                then selectAllEvent (hwWidget host)
                else if ctrl && vk == 0x5A
                  then undoEvent (hwWidget host)
              else do
                let key = vkKey (fromIntegral wp)
                when (key /= KeyUnknown && (not (keyRepeat lp) || keyRepeats key)) $
                  keyEvent (hwWidget host) Press key
      pure 0
  | msg == wM_KEYUP = do
      covered <- bringModal (hwWidget host)
      unless covered $ do
        let key = vkKey (fromIntegral wp)
        case key of
          KeyUnknown -> pure ()
          other -> keyEvent (hwWidget host) Release other
      pure 0
  | msg == wM_CHAR = do
      covered <- bringModal (hwWidget host)
      unless covered $ do
        let c = toEnum (fromIntegral wp) :: Char
        when (c >= ' ' && c /= '\DEL') $
          keyEvent (hwWidget host) Press (KeyChar c)
      pure 0
  | msg == wM_APP = do
      drainPosted
      pure 0
  | msg == wM_DPICHANGED = do
      dpi <- c_GetDpiForWindow hwnd
      let scale = dpiScale dpi
      writeIORef (hwScale host) scale
      writeIORef clipScale scale
      applySuggested hwnd lp
      invalidateRect (Just hwnd) Nothing True
      pure 0
  | otherwise = defWindowProc (Just hwnd) msg wp lp

click :: HostWin -> MouseButton -> LPARAM -> Press -> IO ()
click host button lp press = do
  (x, y) <- scaledPoint host lp
  pointerButton (hwWidget host) button press x y

scaledPoint :: HostWin -> LPARAM -> IO (Int, Int)
scaledPoint host lp = do
  scale <- readIORef (hwScale host)
  let (x, y) = clientPoint lp
  pure (x `div` scale, y `div` scale)

-- lParam is a screen point. One notch is ±120; the sign is away from the user.
wheel :: HostWin -> HWND -> WPARAM -> LPARAM -> IO ()
wheel host hwnd wp lp = do
  let delta = wheelDelta wp
  when (delta /= 0) $ do
    linesN <- wheelLines
    when (linesN /= 0) $ do
      scale <- readIORef (hwScale host)
      let (sx, sy) = clientPoint lp
          toward = -delta
          (unit, amount)
            | linesN < 0 = (ScrollPages, toward)
            | otherwise = (ScrollLines, toward * linesN)
      (cx, cy) <- screenToClient hwnd (fromIntegral sx, fromIntegral sy)
      pointerScroll
        (hwWidget host)
        (fromIntegral cx `div` scale)
        (fromIntegral cy `div` scale)
        unit
        amount

wheelDelta :: WPARAM -> Int
wheelDelta wp =
  let w = fromIntegral wp :: Int64
      hi = fromIntegral ((w `shiftR` 16) .&. 0xFFFF) :: Int
  in if hi >= 32768 then hi - 65536 else hi

-- SPI_GETWHEELSCROLLLINES. A page setting comes back as all bits set.
wheelLines :: IO Int
wheelLines = alloca $ \p -> do
  poke p (3 :: Word32)
  ok <- c_SystemParametersInfoW 0x0068 0 p 0
  n <- peek p
  pure (if not ok then 3 else if n == 0xFFFFFFFF then -1 else fromIntegral n)

paintHost :: HostWin -> HWND -> IO ()
paintHost host hwnd = do
  writeIORef (hwPainting host) True
  draw `onException` writeIORef (hwPainting host) False
  writeIORef (hwPainting host) False
  where
    draw = allocaPAINTSTRUCT $ \ps -> do
      hdc <- beginPaint hwnd ps
      (pw, ph) <- clientPixels hwnd
      scale <- readIORef (hwScale host)
      let s = max 1 scale
          lw = max 1 (pw `div` s)
          lh = max 1 (ph `div` s)
      when (pw > 0 && ph > 0) $ do
        (mem, bits) <- ensureDib host hdc pw ph
        _ <- consumeDamage (hwWidget host)
        frame <- renderWidget (hwWidget host) lw lh s pw ph
        withStorableArray frame $ \src -> copyBytes bits src (pw * ph * 4)
        bitBlt hdc 0 0 (fromIntegral pw) (fromIntegral ph) mem 0 0 sRCCOPY
      endPaint hwnd ps

ensureDib :: HostWin -> HDC -> Int -> Int -> IO (HDC, Ptr Word8)
ensureDib host hdc pw ph = do
  cur <- readIORef (hwMem host)
  case cur of
    Just (mem, _, bits, w, h) | w == pw && h == ph -> pure (mem, bits)
    _ -> do
      freeDib host
      mem <- createCompatibleDC (Just hdc)
      (bmp, bits) <- alloca $ \pp -> allocaBytes 44 $ \info -> do
        pokeByteOff info 0 (40 :: Word32)
        pokeByteOff info 4 (fromIntegral pw :: Int32)
        pokeByteOff info 8 (fromIntegral (negate ph) :: Int32)
        pokeByteOff info 12 (1 :: Word16)
        pokeByteOff info 14 (32 :: Word16)
        pokeByteOff info 16 (0 :: Word32)
        pokeByteOff info 20 (fromIntegral (pw * ph * 4) :: Word32)
        pokeByteOff info 24 (0 :: Int32)
        pokeByteOff info 28 (0 :: Int32)
        pokeByteOff info 32 (0 :: Word32)
        pokeByteOff info 36 (0 :: Word32)
        poke pp nullPtr
        bmp <- c_CreateDIBSection hdc info 0 pp nullPtr 0
        bits <- peek pp
        when (bmp == nullPtr || bits == nullPtr) $
          fail "HsGUI: CreateDIBSection failed"
        pure (bmp, bits)
      _ <- selectBitmap mem bmp
      writeIORef (hwMem host) (Just (mem, bmp, bits, pw, ph))
      pure (mem, bits)

freeDib :: HostWin -> IO ()
freeDib host = do
  cur <- readIORef (hwMem host)
  writeIORef (hwMem host) Nothing
  case cur of
    Nothing -> pure ()
    Just (mem, bmp, _, _, _) -> do
      deleteBitmap bmp
      deleteDC mem

clientPixels :: HWND -> IO (Int, Int)
clientPixels hwnd = do
  (l, t, r, b) <- getClientRect hwnd
  pure (fromIntegral (r - l), fromIntegral (b - t))

frameSize :: Int -> Int -> IO (Int, Int)
frameSize physW physH = do
  (l, t, r, b) <- adjustWindowRectEx
    (0, 0, fromIntegral physW, fromIntegral physH)
    wS_OVERLAPPEDWINDOW
    False
    0
  pure (fromIntegral (r - l), fromIntegral (b - t))

dpiScale :: Word32 -> Int
dpiScale dpi = max 1 (round (fromIntegral dpi / 96 :: Double))

clientPoint :: LPARAM -> (Int, Int)
clientPoint (CIntPtr ip) =
  let v = fromIntegral ip :: Int64
  in (signed16 v, signed16 (v `shiftR` 16))

signed16 :: Int64 -> Int
signed16 v =
  let w = fromIntegral (v .&. 0xFFFF) :: Int
  in if w >= 32768 then w - 65536 else w

keyRepeat :: LPARAM -> Bool
keyRepeat (CIntPtr ip) = fromIntegral ip .&. (0x40000000 :: Int64) /= 0

-- Letters repeat through WM_CHAR. These keys have no character message.
keyRepeats :: Key -> Bool
keyRepeats KeyBackspace = True
keyRepeats KeyDelete = True
keyRepeats KeyLeft = True
keyRepeats KeyRight = True
keyRepeats KeyUp = True
keyRepeats KeyDown = True
keyRepeats KeyPageUp = True
keyRepeats KeyPageDown = True
keyRepeats KeyHome = True
keyRepeats KeyEnd = True
keyRepeats _ = False

vkKey :: Word32 -> Key
vkKey vk
  | vk == vK_TAB = KeyTab
  | vk == vK_RETURN = KeyReturn
  | vk == vK_SPACE = KeySpace
  | vk == vK_ESCAPE = KeyEscape
  | vk == vK_BACK = KeyBackspace
  | vk == vK_DELETE = KeyDelete
  | vk == vK_HOME = KeyHome
  | vk == vK_END = KeyEnd
  | vk == vK_LEFT = KeyLeft
  | vk == vK_RIGHT = KeyRight
  | vk == vK_UP = KeyUp
  | vk == vK_DOWN = KeyDown
  | vk == vK_PRIOR = KeyPageUp
  | vk == vK_NEXT = KeyPageDown
  | otherwise = KeyUnknown

trackLeave :: HWND -> HostWin -> IO ()
trackLeave hwnd host = do
  tracked <- readIORef (hwTrack host)
  unless tracked $ do
    ok <- allocaBytes 24 $ \p -> do
      pokeByteOff p 0 (24 :: Word32)
      pokeByteOff p 4 (2 :: Word32)
      pokeByteOff p 8 hwnd
      pokeByteOff p 16 (0 :: Word32)
      c_TrackMouseEvent p
    when ok (writeIORef (hwTrack host) True)

applySuggested :: HWND -> LPARAM -> IO ()
applySuggested hwnd (CIntPtr ip) = do
  let p = intPtrToPtr (fromIntegral ip :: IntPtr) :: Ptr Int32
  left <- peekByteOff p 0
  top <- peekByteOff p 4
  right <- peekByteOff p 8
  bottom <- peekByteOff p 12
  moveWindow hwnd (fromIntegral (left :: Int32)) (fromIntegral (top :: Int32))
    (fromIntegral (right - left)) (fromIntegral (bottom - top)) True

-- CF_UNICODETEXT, or CF_DIB for an image. The image is scaled up so a later
-- paste divides by the same DPI and lands on the original logical size.
writeClipboard :: Clipboard -> IO ()
writeClipboard clip = do
  r <- try writeOpened
  case r of
    Left (_ :: SomeException) -> pure ()
    Right _ -> pure ()
  where
    writeOpened = do
      opened <- c_OpenClipboard nullPtr
      when opened $ do
        _ <- c_EmptyClipboard
        putClip clip `onException` c_CloseClipboard
        _ <- c_CloseClipboard
        pure ()

putClip :: Clipboard -> IO ()
putClip (ClipText text) = setGlobal 13 (utf16 (windowsNewlines text))
putClip (ClipImage lw lh px) = do
  scale <- max 1 <$> readIORef clipScale
  let s = if lw * scale <= 8192 && lh * scale <= 8192 then scale else 1
  case dibBytes s lw lh px of
    Nothing -> pure ()
    Just bs -> setGlobal 8 bs

windowsNewlines :: T.Text -> T.Text
windowsNewlines t =
  T.replace "\n" "\r\n" (T.replace "\r\n" "\n" (T.filter (/= '\0') t))

utf16 :: T.Text -> B.ByteString
utf16 t = TE.encodeUtf16LE t <> B.pack [0, 0]

setGlobal :: Word32 -> B.ByteString -> IO ()
setGlobal fmt bs = do
  h <- c_GlobalAlloc 0x0002 (fromIntegral (B.length bs))
  if h == nullPtr
    then pure ()
    else do
      p <- c_GlobalLock h
      if p == nullPtr
        then void (c_GlobalFree h)
        else do
          B.useAsCStringLen bs $ \(src, n) -> copyBytes p (castPtr src) n
          _ <- c_GlobalUnlock h
          owned <- c_SetClipboardData fmt h
          when (owned == nullPtr) (void (c_GlobalFree h))

dibBytes :: Int -> Int -> Int -> B.ByteString -> Maybe B.ByteString
dibBytes scale lw lh px
  | scale < 1 || lw < 1 || lh < 1 || B.length px < lw * lh * 4 = Nothing
  | otherwise = Just (header <> pixels)
  where
    pw = lw * scale
    ph = lh * scale
    header = B.concat
      [ le32 40
      , le32 pw
      , le32 ph
      , le16 1
      , le16 32
      , le32 0
      , le32 (pw * ph * 4)
      , le32 0
      , le32 0
      , le32 0
      , le32 0
      ]
    pixels = B.concat [row y | y <- [ph - 1, ph - 2 .. 0]]
    row y = B.concat [pixel (x `div` scale) (y `div` scale) | x <- [0 .. pw - 1]]
    pixel x y =
      let i = (y * lw + x) * 4
      in B.take 4 (B.drop i px)

le32 :: Int -> B.ByteString
le32 n = B.pack
  [ fromIntegral n
  , fromIntegral (n `shiftR` 8)
  , fromIntegral (n `shiftR` 16)
  , fromIntegral (n `shiftR` 24)
  ]

le16 :: Int -> B.ByteString
le16 n = B.pack [fromIntegral n, fromIntegral (n `shiftR` 8)]

-- CF_DIB, then CF_DIBV5. Text is CF_UNICODETEXT when neither decodes.
readClipboard :: IO (Maybe Clipboard)
readClipboard = do
  r <- try readClipboard'
  case r of
    Left (_ :: SomeException) -> pure Nothing
    Right v -> pure v

readClipboard' :: IO (Maybe Clipboard)
readClipboard' = do
  opened <- c_OpenClipboard nullPtr
  if not opened
    then pure Nothing
    else do
      r <- grab `onException` c_CloseClipboard
      _ <- c_CloseClipboard
      pure r
  where
    grab = do
      scale <- max 1 <$> readIORef clipScale
      img <- firstImage scale
      case img of
        Just clip -> pure (Just clip)
        Nothing -> clipboardText

firstImage :: Int -> IO (Maybe Clipboard)
firstImage scale = do
  dib <- formatBytes 8
  v5 <- if B.null dib then formatBytes 17 else pure B.empty
  let raw = if B.null dib then v5 else dib
  pure (if B.null raw then Nothing else decodeDib scale raw)

formatBytes :: Word32 -> IO B.ByteString
formatBytes fmt = do
  ok <- c_IsClipboardFormatAvailable fmt
  if not ok
    then pure B.empty
    else do
      h <- c_GetClipboardData fmt
      copyGlobal h

clipboardText :: IO (Maybe Clipboard)
clipboardText = do
  raw <- formatBytes 13
  if B.null raw
    then pure Nothing
    else do
      let n = B.length raw
          evenN = if odd n then n - 1 else n
          t = TE.decodeUtf16LE (B.take evenN raw)
          clean = T.filter (/= '\0') (T.replace "\r" "\n" (T.replace "\r\n" "\n" t))
          body = case T.uncons clean of
            Just ('\xFEFF', rest) -> rest
            _ -> clean
      pure (if T.null body then Nothing else Just (ClipText body))

copyGlobal :: Ptr () -> IO B.ByteString
copyGlobal h
  | h == nullPtr = pure B.empty
  | otherwise = do
      p <- c_GlobalLock h
      if p == nullPtr
        then pure B.empty
        else do
          bs <- (do
            n <- c_GlobalSize h
            if n <= 0 || n > 64 * 1024 * 1024
              then pure B.empty
              else B.packCStringLen (castPtr p, fromIntegral n))
            `onException` c_GlobalUnlock h
          _ <- c_GlobalUnlock h
          pure bs

decodeDib :: Int -> B.ByteString -> Maybe Clipboard
decodeDib scale bs
  | B.length bs < 40 = Nothing
  | bits /= 24 && bits /= 32 = Nothing
  | comp /= 0 && comp /= 3 = Nothing
  | width < 1 || physH < 1 || width > 8192 || physH > 8192 = Nothing
  | pixOff < 40 || pixOff >= B.length bs = Nothing
  | otherwise = do
      px <- readPixels bs pixOff width physH bits bottomUp masks
      (lw, lh, logical) <- logicalImage scale width physH px
      pure (ClipImage lw lh logical)
  where
    biSize = wordLE bs 0
    width = intLE bs 4
    height = intLE bs 8
    bits = word16LE bs 14
    comp = wordLE bs 16
    physH = abs height
    bottomUp = height > 0
    pixOff
      | comp == 3 && biSize == 40 = 52
      | otherwise = biSize
    masks
      | comp == 3 && B.length bs >= 52 =
          (wordLE bs 40, wordLE bs 44, wordLE bs 48, if biSize >= 56 then wordLE bs 52 else 0)
      | otherwise = (0, 0, 0, 0)

readPixels
  :: B.ByteString -> Int -> Int -> Int -> Int -> Bool -> (Int, Int, Int, Int)
  -> Maybe B.ByteString
readPixels bs off width height bits bottomUp (rm, gm, bm, am)
  | stride <= 0 || off + height * stride > B.length bs = Nothing
  | otherwise = Just packed
  where
    stride = ((width * bits + 31) `div` 32) * 4
    packed = B.pack
      [ channel
      | y <- [0 .. height - 1]
      , x <- [0 .. width - 1]
      , channel <- pixel x y
      ]
    pixel x y =
      let srcY = if bottomUp then height - 1 - y else y
          i = off + srcY * stride + x * (bits `div` 8)
      in if bits == 24
           then [B.index bs i, B.index bs (i + 1), B.index bs (i + 2), 255]
           else
             let w = wordLE bs i
             in if rm == 0
                  then [B.index bs i, B.index bs (i + 1), B.index bs (i + 2), 255]
                  else
                    [ maskByte w bm
                    , maskByte w gm
                    , maskByte w rm
                    , if am == 0 then 255 else maskByte w am
                    ]

maskByte :: Int -> Int -> Word8
maskByte w m =
  let sh = countTrailing (fromIntegral m :: Word32)
      n = (w .&. m) `shiftR` sh
      width = popCount (fromIntegral m :: Word32)
  in if width >= 8
       then fromIntegral (n .&. 255)
       else fromIntegral (n `shiftL` (8 - width))

countTrailing :: Word32 -> Int
countTrailing 0 = 0
countTrailing n
  | n .&. 1 == 1 = 0
  | otherwise = 1 + countTrailing (n `shiftR` 1)

wordLE :: B.ByteString -> Int -> Int
wordLE bs i =
  let b n = fromIntegral (B.index bs (i + n)) :: Int
  in b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)

word16LE :: B.ByteString -> Int -> Int
word16LE bs i =
  fromIntegral (B.index bs i) .|. (fromIntegral (B.index bs (i + 1)) `shiftL` 8)

intLE :: B.ByteString -> Int -> Int
intLE bs i =
  let u = wordLE bs i
  in if u >= 0x80000000 then u - 0x100000000 else u

-- x86_64 OPENFILENAMEW is 152 bytes. The dialog runs its own message loop.
chooseFile
  :: Bool -> T.Text -> [(T.Text, T.Text)] -> FilePath -> FilePath -> IO (Maybe FilePath)
chooseFile saving title filters dir name = do
  owner <- fromMaybe nullPtr <$> readIORef hostHwnd
  let flags =
        ofnExplorer .|. ofnPathMustExist .|. ofnHideReadOnly .|. ofnNoChangeDir
          .|. ofnEnableSizing
          .|. if saving then ofnOverwritePrompt else ofnFileMustExist
  withTString (T.unpack title) $ \titleP ->
    withTString (filterString filters) $ \filtP ->
      withOpt dir $ \dirP ->
        withOpt (if saving then defaultExt filters else "") $ \extP ->
          allocaArray 32768 $ \fileP -> do
            fillBytes fileP 0 (32768 * 2)
            seedFile fileP name
            allocaBytes 152 $ \ofn -> do
              fillBytes ofn 0 152
              pokeByteOff ofn 0 (152 :: Word32)
              pokeByteOff ofn 8 owner
              pokeByteOff ofn 16 nullPtr
              pokeByteOff ofn 24 filtP
              pokeByteOff ofn 32 nullPtr
              pokeByteOff ofn 40 (0 :: Word32)
              pokeByteOff ofn 44 (1 :: Word32)
              pokeByteOff ofn 48 fileP
              pokeByteOff ofn 56 (32768 :: Word32)
              pokeByteOff ofn 64 nullPtr
              pokeByteOff ofn 72 (0 :: Word32)
              pokeByteOff ofn 80 dirP
              pokeByteOff ofn 88 titleP
              pokeByteOff ofn 96 flags
              pokeByteOff ofn 100 (0 :: Word16)
              pokeByteOff ofn 102 (0 :: Word16)
              pokeByteOff ofn 104 extP
              pokeByteOff ofn 112 (0 :: Int64)
              pokeByteOff ofn 120 nullPtr
              pokeByteOff ofn 128 nullPtr
              pokeByteOff ofn 136 nullPtr
              pokeByteOff ofn 144 (0 :: Word32)
              pokeByteOff ofn 148 (0 :: Word32)
              ok <-
                if saving then c_GetSaveFileNameW ofn else c_GetOpenFileNameW ofn
              if ok
                then Just <$> peekTString (castPtr fileP)
                else do
                  err <- c_CommDlgExtendedError
                  if err == 0
                    then pure Nothing
                    else fail ("HsGUI: file dialog error " ++ show err)

ofnExplorer, ofnFileMustExist, ofnPathMustExist, ofnHideReadOnly, ofnOverwritePrompt, ofnNoChangeDir, ofnEnableSizing :: Word32
ofnExplorer = 0x00080000
ofnFileMustExist = 0x00001000
ofnPathMustExist = 0x00000800
ofnHideReadOnly = 0x00000004
ofnOverwritePrompt = 0x00000002
ofnNoChangeDir = 0x00000008
ofnEnableSizing = 0x00800000

filterString :: [(T.Text, T.Text)] -> String
filterString fs =
  concat [unpack n ++ "\0" ++ unpack p ++ "\0" | (n, p) <- fs] ++ "\0"
  where
    unpack = T.unpack . T.filter (/= '\0')

defaultExt :: [(T.Text, T.Text)] -> String
defaultExt ((_, pat) : _) =
  case T.unpack (T.filter (/= '\0') pat) of
    '*' : '.' : ext
      | not (null ext) && all (\c -> c /= ';' && c /= '*' && c /= '?') ext ->
          take 32 ext
    _ -> ""
defaultExt [] = ""

withOpt :: String -> (Ptr a -> IO b) -> IO b
withOpt s f
  | null s = f nullPtr
  | otherwise = withTString s (f . castPtr)

seedFile :: Ptr Word16 -> String -> IO ()
seedFile _ "" = pure ()
seedFile p name = do
  let bs = TE.encodeUtf16LE (T.take 32767 (T.pack name)) <> B.pack [0, 0]
  B.useAsCStringLen bs $ \(src, n) -> copyBytes (castPtr p) src n
