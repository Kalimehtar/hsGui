{-# LANGUAGE NoOverloadedStrings #-}
-- Wayland client: xdg-shell, shm buffers, pointer, XKB keymap, client decorations.
-- The socket and the protocol messages are implemented in this package.
module GUI.Backend.Wayland
  ( initHost
  , loopHost
  , quitHost
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, onException, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Array.Storable (withStorableArray)
import Data.Bits ((.&.))
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (find)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word
import Foreign.C.Types (CInt)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr)
import {-# SOURCE #-} GUI.Application (drainPosted, setHostWake)
import GUI.Backend.Wayland.Portal (chooseFile)
import GUI.Backend.Wayland.Protocol
import GUI.Backend.Wayland.Socket
import GUI.Backend.Wayland.Wire
import GUI.Backend.Wayland.Xkb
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
import GUI.Image (decodePng, encodePng, logicalImage)
import GUI.Modal (focusOwner, noteActive, parentOf, release)
import GUI.Render (renderWidget)
import GUI.Surface (Surface (..))
import GUI.Types
import GUI.Widget (Widget, sameWidget)
import GUI.Widget.Window
import System.IO.Unsafe (unsafePerformIO)

data Client = Client
  { clConn :: !Conn
  , clQuit :: !(IORef Bool)
  , clScale :: !(IORef Int)
  , clWins :: !(IORef [HostWindow])
  , clSerial :: !(IORef Word32)
  , clX :: !(IORef Int)
  , clY :: !(IORef Int)
  , clPointer :: !(IORef (Maybe Word32))
  , clKeyboard :: !(IORef (Maybe Word32))
  , clXkb :: !(IORef Xkb)
  , clShift :: !(IORef Bool)
  , clCtrl :: !(IORef Bool)
  , clGroup :: !(IORef Int)
  , clSeat :: !(IORef Word32)
  , clOffer :: !(IORef (Maybe Word32))
  , clMimes :: !(IORef (IM.IntMap [B.ByteString]))
  , clShm :: !(IORef Word32)
  , clCompVer :: !(IORef Word32)
  , clGotPointer :: !(IORef Bool)
  , clGotKeyboard :: !(IORef Bool)
  , clWheel :: !(IORef Double)
  , clDataMgr :: !(IORef (Maybe Word32))
  , clDataDev :: !(IORef (Maybe Word32))
  , clSource :: !(IORef (Maybe Word32))
  }

data HostWindow = HostWindow
  { hwWidget :: !Widget
  , hwSurface :: !Word32
  , hwXdg :: !Word32
  , hwTop :: !Word32
  , hwDeco :: !(Maybe Word32)
  , hwW :: !(IORef Int)
  , hwH :: !(IORef Int)
  , hwPendingW :: !(IORef Int)
  , hwPendingH :: !(IORef Int)
  , hwMax :: !(IORef Bool)
  , hwConfigured :: !(IORef Bool)
  , hwAlive :: !(IORef Bool)
  , hwBufs :: !(IORef [ShmBuf])
  , hwFrame :: !(IORef Bool)
  , hwDirty :: !(IORef Bool)
  , hwDrawing :: !(IORef Bool)
  }

data ShmBuf = ShmBuf
  { sbId :: !Word32
  , sbPool :: !Word32
  , sbFd :: !CInt
  , sbPtr :: !(Ptr Word8)
  , sbBytes :: !Int
  , sbW :: !Int
  , sbH :: !Int
  , sbBusy :: !(IORef Bool)
  }

{-# NOINLINE clientRef #-}
clientRef :: IORef (Maybe Client)
clientRef = unsafePerformIO (newIORef Nothing)

initHost :: IO ()
initHost = do
  (wakeRd, wakeWr) <- openPipe
  setNonBlocking wakeWr
  setHostWake (writeByte wakeWr)
  conn <- connectConn
  setWakePipe conn wakeRd drainPosted
  register conn 1
    [ EventDef [TObject, TUInt, TString] (onDisplayError)
    , EventDef [TUInt] (onDelete conn)
    ]
  reg <- allocId conn
  globals <- newIORef []
  register conn reg
    [ EventDef [TUInt, TString, TUInt] (remember globals)
    , EventDef [TUInt] (\_ -> pure ())
    ]
  sendReq conn 1 1 [OUInt reg]
  sync conn
  gs <- readIORef globals
  comp <- requireGlobal conn reg gs (BC.pack "wl_compositor") 6
  shm <- requireGlobal conn reg gs (BC.pack "wl_shm") 1
  wm <- requireGlobal conn reg gs (BC.pack "xdg_wm_base") 4
  seat <- requireGlobal conn reg gs (BC.pack "wl_seat") 7
  output <- bindGlobal conn reg gs (BC.pack "wl_output") 3
  deco <- bindGlobal conn reg gs (BC.pack "zxdg_decoration_manager_v1") 1
  c <- newClient conn (fst shm) (snd comp) (fst seat)
  register conn (fst shm) [EventDef [TUInt] (\_ -> pure ())]
  register conn (fst wm) [EventDef [TUInt] (onPing c (fst wm))]
  register conn (fst seat)
    [ EventDef [TUInt] (onCaps c (fst seat))
    , EventDef [TString] (\_ -> pure ())
    ]
  case output of
    Just (oid, _) -> register conn oid (outputEvents c)
    Nothing -> pure ()
  setupClipboard c conn reg gs (fst seat)
  sync conn
  setHostHooks
    HostHooks
      { hookShow = showWindow c (fst comp) (fst wm) (fmap fst deco)
      , hookPaste = readClipboard c
      , hookCopy = writeClipboard c
      , hookOpenFile = \t f d -> chooseFile False t f d ""
      , hookSaveFile = chooseFile True
      }
  writeIORef clientRef (Just c)

newClient :: Conn -> Word32 -> Word32 -> Word32 -> IO Client
newClient conn shm ver seat = do
  quit <- newIORef False
  scale <- newIORef 1
  wins <- newIORef []
  serial <- newIORef 0
  x <- newIORef 0
  y <- newIORef 0
  pointer <- newIORef Nothing
  keyboard <- newIORef Nothing
  xkb <- newIORef emptyXkb
  shift <- newIORef False
  ctrl <- newIORef False
  group <- newIORef 0
  offerRef <- newIORef Nothing
  mimes <- newIORef IM.empty
  seatR <- newIORef seat
  shmR <- newIORef shm
  verR <- newIORef ver
  gotP <- newIORef False
  gotK <- newIORef False
  wheel <- newIORef 0
  dataMgr <- newIORef Nothing
  dataDev <- newIORef Nothing
  source <- newIORef Nothing
  pure Client
    { clConn = conn
    , clQuit = quit
    , clScale = scale
    , clWins = wins
    , clSerial = serial
    , clX = x
    , clY = y
    , clPointer = pointer
    , clKeyboard = keyboard
    , clXkb = xkb
    , clShift = shift
    , clCtrl = ctrl
    , clGroup = group
    , clSeat = seatR
    , clOffer = offerRef
    , clMimes = mimes
    , clShm = shmR
    , clCompVer = verR
    , clGotPointer = gotP
    , clGotKeyboard = gotK
    , clWheel = wheel
    , clDataMgr = dataMgr
    , clDataDev = dataDev
    , clSource = source
    }

loopHost :: IO ()
loopHost = do
  c <- current
  let go = do
        q <- readIORef (clQuit c)
        unless q $ do
          pumpOnce (clConn c)
          go
  go

quitHost :: IO ()
quitHost = do
  m <- readIORef clientRef
  case m of
    Just c -> writeIORef (clQuit c) True
    Nothing -> pure ()

current :: IO Client
current = do
  m <- readIORef clientRef
  case m of
    Just c -> pure c
    Nothing -> fail "HsGUI: Wayland is not initialised"

showWindow :: Client -> Word32 -> Word32 -> Maybe Word32 -> Widget -> IO ()
showWindow c comp wm decoMgr widget = do
  (dw, dh) <- getDefaultSize widget
  title <- getTitle widget
  conn <- pure (clConn c)
  sid <- allocId conn
  xid <- allocId conn
  tid <- allocId conn
  hw <- newHost c widget sid xid tid dw dh
  let verRef = clCompVer c
  ver <- readIORef verRef
  sendReq conn comp 0 [OUInt sid]
  sendReq conn wm 2 [OUInt xid, OUInt sid]
  sendReq conn xid 1 [OUInt tid]
  sendReq conn tid 2 [OString (TE.encodeUtf8 title)]
  sendReq conn tid 3 [OString (BC.pack "hsgui")]
  sitAboveParent c conn tid widget
  decoId <- case decoMgr of
    Nothing -> pure Nothing
    Just mgr -> do
      did <- allocId conn
      register conn did [EventDef [TUInt] (\_ -> pure ())]
      sendReq conn mgr 1 [OUInt did, OUInt tid]
      sendReq conn did 1 [OUInt 1]
      pure (Just did)
  let hw' = hw { hwDeco = decoId }
  register conn sid (surfaceEvents c ver)
  register conn xid [EventDef [TUInt] (\vs -> onXdgConfigure c hw' vs)]
  register conn tid (toplevelEvents hw')
  modifyIORef' (clWins c) (hw' :)
  attachSurface widget (nativeSurface c hw')
  sendReq conn sid 6 []
  waitUntil c (hwConfigured hw')

newHost :: Client -> Widget -> Word32 -> Word32 -> Word32 -> Int -> Int -> IO HostWindow
newHost _ widget sid xid tid dw dh = do
  w <- newIORef (max 1 dw)
  h <- newIORef (max 1 dh)
  pw <- newIORef (max 1 dw)
  ph <- newIORef (max 1 dh)
  mx <- newIORef False
  conf <- newIORef False
  alive <- newIORef True
  bufs <- newIORef []
  frame <- newIORef False
  dirty <- newIORef False
  drawing <- newIORef False
  pure HostWindow
    { hwWidget = widget
    , hwSurface = sid
    , hwXdg = xid
    , hwTop = tid
    , hwDeco = Nothing
    , hwW = w
    , hwH = h
    , hwPendingW = pw
    , hwPendingH = ph
    , hwMax = mx
    , hwConfigured = conf
    , hwAlive = alive
    , hwBufs = bufs
    , hwFrame = frame
    , hwDirty = dirty
    , hwDrawing = drawing
    }

nativeSurface :: Client -> HostWindow -> Surface
nativeSurface c hw = Surface
  { surfaceInvalidate = schedule c hw
  , surfaceSetTitle = \title ->
      sendReq (clConn c) (hwTop hw) 2 [OString (TE.encodeUtf8 title)]
  , surfaceMove = withSeat c $ \seat serial ->
      sendReq (clConn c) (hwTop hw) 5 [OUInt seat, OUInt serial]
  , surfaceResize = \edge -> withSeat c $ \seat serial ->
      sendReq (clConn c) (hwTop hw) 6
        [OUInt seat, OUInt serial, OUInt (fromIntegral (edgeBits edge))]
  , surfaceMinimize =
      sendReq (clConn c) (hwTop hw) 13 []
  , surfaceToggleMaximize = do
      maxed <- readIORef (hwMax hw)
      sendReq (clConn c) (hwTop hw) (if maxed then 10 else 9) []
  , surfaceMaximized = readIORef (hwMax hw)
  , surfaceDestroy = destroyWindow c hw
  }

withSeat :: Client -> (Word32 -> Word32 -> IO ()) -> IO ()
withSeat c act = do
  seat <- readIORef (clSeat c)
  serial <- readIORef (clSerial c)
  when (seat /= 0) (act seat serial)

waitUntil :: Client -> IORef Bool -> IO ()
waitUntil c flag = do
  ok <- readIORef flag
  q <- readIORef (clQuit c)
  unless (ok || q) $ do
    pumpOnce (clConn c)
    waitUntil c flag

schedule :: Client -> HostWindow -> IO ()
schedule c hw = do
  alive <- readIORef (hwAlive hw)
  when alive $ do
    writeIORef (hwDirty hw) True
    flush c hw

flush :: Client -> HostWindow -> IO ()
flush c hw = do
  alive <- readIORef (hwAlive hw)
  drawing <- readIORef (hwDrawing hw)
  frame <- readIORef (hwFrame hw)
  dirty <- readIORef (hwDirty hw)
  when (alive && dirty && not drawing && not frame) (draw c hw)

draw :: Client -> HostWindow -> IO ()
draw c hw = do
  writeIORef (hwDirty hw) False
  writeIORef (hwDrawing hw) True
  paint `onException` writeIORef (hwDrawing hw) False
  writeIORef (hwDrawing hw) False
  where
    paint = do
      w <- readIORef (hwW hw)
      h <- readIORef (hwH hw)
      sc0 <- readIORef (clScale c)
      ver <- readIORef (clCompVer c)
      let sc = if ver >= 6 then max 1 sc0 else 1
          pw = max 1 (w * sc)
          ph = max 1 (h * sc)
      mb <- acquire c hw pw ph
      case mb of
        Nothing -> writeIORef (hwDirty hw) True
        Just buf -> do
          _ <- consumeDamage (hwWidget hw)
          frame <- renderWidget (hwWidget hw) w h sc pw ph
          withStorableArray frame $ \src -> copyBytes (sbPtr buf) src (pw * ph * 4)
          let conn = clConn c
          sendReq conn (hwSurface hw) 1 [OUInt (sbId buf), OInt 0, OInt 0]
          when (ver >= 6) $
            sendReq conn (hwSurface hw) 8 [OInt (fromIntegral sc)]
          sendReq conn (hwSurface hw) 2
            [ OInt 0
            , OInt 0
            , OInt (fromIntegral w)
            , OInt (fromIntegral h)
            ]
          cid <- allocId conn
          register conn cid [EventDef [TUInt] (\_ -> onFrame c hw)]
          sendReq conn (hwSurface hw) 3 [OUInt cid]
          sendReq conn (hwSurface hw) 6 []
          writeIORef (hwFrame hw) True

onFrame :: Client -> HostWindow -> IO ()
onFrame c hw = do
  writeIORef (hwFrame hw) False
  flush c hw

acquire :: Client -> HostWindow -> Int -> Int -> IO (Maybe ShmBuf)
acquire c hw pw ph = do
  bufs <- readIORef (hwBufs hw)
  found <- findMatch bufs
  case found of
    Just b -> do
      writeIORef (sbBusy b) True
      pure (Just b)
    Nothing -> reuseOrCreate bufs
  where
    findMatch [] = pure Nothing
    findMatch (b : bs) = do
      busy <- readIORef (sbBusy b)
      if not busy && sbW b == pw && sbH b == ph
        then pure (Just b)
        else findMatch bs
    reuseOrCreate bufs = do
      dropped <- dropWrong bufs
      case dropped of
        True -> fresh
        False -> do
          n <- length <$> readIORef (hwBufs hw)
          if n < 2 then fresh else pure Nothing
    dropWrong [] = pure False
    dropWrong (b : bs) = do
      busy <- readIORef (sbBusy b)
      if not busy && (sbW b /= pw || sbH b /= ph)
        then do
          modifyIORef' (hwBufs hw) (filter (\x -> sbId x /= sbId b))
          destroyBuf c b
          pure True
        else dropWrong bs
    fresh = do
      b <- createBuf c hw pw ph
      modifyIORef' (hwBufs hw) (b :)
      writeIORef (sbBusy b) True
      pure (Just b)

createBuf :: Client -> HostWindow -> Int -> Int -> IO ShmBuf
createBuf c hw pw ph = do
  shm <- readIORef (clShm c)
  let stride = pw * 4
      bytes = max 1 (stride * ph)
  (fd, ptr) <- sharedMemory bytes
  let conn = clConn c
  pool <- allocId conn
  bid <- allocId conn
  register conn pool []
  sendPool conn shm pool fd bytes
  busy <- newIORef False
  let buf = ShmBuf
        { sbId = bid
        , sbPool = pool
        , sbFd = fd
        , sbPtr = ptr
        , sbBytes = bytes
        , sbW = pw
        , sbH = ph
        , sbBusy = busy
        }
  register conn bid [EventDef [] (\_ -> releaseBuf c hw bid)]
  sendReq conn pool 0
    [ OUInt bid
    , OInt 0
    , OInt (fromIntegral pw)
    , OInt (fromIntegral ph)
    , OInt (fromIntegral stride)
    , OUInt 0
    ]
  pure buf

releaseBuf :: Client -> HostWindow -> Word32 -> IO ()
releaseBuf c hw bid = do
  bufs <- readIORef (hwBufs hw)
  case [b | b <- bufs, sbId b == bid] of
    b : _ -> writeIORef (sbBusy b) False
    [] -> pure ()
  flush c hw

destroyBuf :: Client -> ShmBuf -> IO ()
destroyBuf c b = do
  let conn = clConn c
  forget conn (sbId b)
  sendReq conn (sbId b) 0 []
  forget conn (sbPool b)
  sendReq conn (sbPool b) 1 []
  unmapMemory (sbPtr b) (sbBytes b)
  closeFd (sbFd b)

-- xdg_toplevel.set_parent. A modal form stays above the window that opened it.
sitAboveParent :: Client -> Conn -> Word32 -> Widget -> IO ()
sitAboveParent c conn tid widget = do
  mp <- parentOf widget
  case mp of
    Nothing -> pure ()
    Just parent -> do
      wins <- readIORef (clWins c)
      case find (\hw -> sameWidget (hwWidget hw) parent) wins of
        Just phw -> sendReq conn tid 1 [OUInt (hwTop phw)]
        Nothing -> pure ()

destroyWindow :: Client -> HostWindow -> IO ()
destroyWindow c hw = do
  alive <- readIORef (hwAlive hw)
  when alive $ do
    writeIORef (hwAlive hw) False
    release (hwWidget hw)
    bufs <- readIORef (hwBufs hw)
    writeIORef (hwBufs hw) []
    mapM_ (destroyBuf c) bufs
    let conn = clConn c
        dropObj i = forget conn i >> sendReq conn i 0 []
    case hwDeco hw of
      Just d -> dropObj d
      Nothing -> pure ()
    dropObj (hwTop hw)
    dropObj (hwXdg hw)
    dropObj (hwSurface hw)
    modifyIORef' (clWins c) (filter (\w -> hwSurface w /= hwSurface hw))
    rest <- readIORef (clWins c)
    when (null rest) (writeIORef (clQuit c) True)

remember :: IORef [(Word32, B.ByteString, Word32)] -> [WireVal] -> IO ()
remember ref [VUInt name, VString iface, VUInt ver] =
  modifyIORef' ref ((name, iface, ver) :)
remember _ _ = pure ()

onDelete :: Conn -> [WireVal] -> IO ()
onDelete conn [VUInt i] = forget conn i
onDelete _ _ = pure ()

onDisplayError :: [WireVal] -> IO ()
onDisplayError [_, VUInt code, VString msg] =
  fail ("HsGUI: wayland error " ++ show code ++ ": " ++ BC.unpack msg)
onDisplayError _ = fail "HsGUI: wayland error"

onPing :: Client -> Word32 -> [WireVal] -> IO ()
onPing c wm [VUInt serial] = sendReq (clConn c) wm 3 [OUInt serial]
onPing _ _ _ = pure ()

onCaps :: Client -> Word32 -> [WireVal] -> IO ()
onCaps c seat [VUInt caps] = do
  when (caps .&. 1 /= 0) $ ensureDevice c (clGotPointer c) $ \pid -> do
    register (clConn c) pid pointerEvents
    sendReq (clConn c) seat 0 [OUInt pid]
  when (caps .&. 2 /= 0) $ ensureDevice c (clGotKeyboard c) $ \kid -> do
    register (clConn c) kid keyboardEvents
    sendReq (clConn c) seat 1 [OUInt kid]
  where
    pointerEvents =
      [ EventDef [TUInt, TObject, TFixed, TFixed] (onEnter c)
      , EventDef [TUInt, TObject] (onLeave c)
      , EventDef [TUInt, TFixed, TFixed] (onMotion c)
      , EventDef [TUInt, TUInt, TUInt, TUInt] (onButton c)
      , EventDef [TUInt, TUInt, TFixed] (onAxis c)
      , EventDef [] (\_ -> pure ())
      , EventDef [TUInt] (\_ -> pure ())
      , EventDef [TUInt, TUInt] (\_ -> pure ())
      , EventDef [TUInt, TInt] (\_ -> pure ())
      ]
    keyboardEvents =
      [ EventDef [TUInt, TFd, TUInt] (onKeymap c)
      , EventDef [TUInt, TObject, TArray] (onKeyEnter c)
      , EventDef [TUInt, TObject] (onKeyLeave c)
      , EventDef [TUInt, TUInt, TUInt, TUInt] (onKey c)
      , EventDef [TUInt, TUInt, TUInt, TUInt, TUInt] (onMods c)
      , EventDef [TInt, TInt] (\_ -> pure ())
      ]
onCaps _ _ _ = pure ()

ensureDevice :: Client -> IORef Bool -> (Word32 -> IO ()) -> IO ()
ensureDevice c flag setup = do
  done <- readIORef flag
  unless done $ do
    writeIORef flag True
    i <- allocId (clConn c)
    setup i

outputEvents :: Client -> [EventDef]
outputEvents c =
  [ EventDef [TInt, TInt, TInt, TInt, TInt, TString, TString, TInt] (\_ -> pure ())
  , EventDef [TUInt, TInt, TInt, TInt] (\_ -> pure ())
  , EventDef [] (\_ -> pure ())
  , EventDef [TInt] (oneInt (setScale c))
  ]

surfaceEvents :: Client -> Word32 -> [EventDef]
surfaceEvents c ver =
  [ EventDef [TObject] (\_ -> pure ())
  , EventDef [TObject] (\_ -> pure ())
  ] ++
  [ EventDef [TInt] (oneInt (setScale c))
  | ver >= 6
  ] ++
  [ EventDef [TUInt] (\_ -> pure ())
  | ver >= 6
  ]

toplevelEvents :: HostWindow -> [EventDef]
toplevelEvents hw =
  [ EventDef [TInt, TInt, TArray] (onTopConfigure hw)
  , EventDef [] (\_ -> requestClose (hwWidget hw))
  , EventDef [TInt, TInt] (\_ -> pure ())
  ]

onTopConfigure :: HostWindow -> [WireVal] -> IO ()
onTopConfigure hw [VInt w, VInt h, VArray states] = do
  when (w > 0) (writeIORef (hwPendingW hw) (fromIntegral w))
  when (h > 0) (writeIORef (hwPendingH hw) (fromIntegral h))
  writeIORef (hwMax hw) (hasState 1 states)
onTopConfigure _ _ = pure ()

onXdgConfigure :: Client -> HostWindow -> [WireVal] -> IO ()
onXdgConfigure c hw [VUInt serial] = do
  w <- readIORef (hwPendingW hw)
  h <- readIORef (hwPendingH hw)
  writeIORef (hwW hw) w
  writeIORef (hwH hw) h
  let conn = clConn c
  sendReq conn (hwXdg hw) 4 [OUInt serial]
  sendReq conn (hwXdg hw) 3
    [OInt 0, OInt 0, OInt (fromIntegral w), OInt (fromIntegral h)]
  writeIORef (hwConfigured hw) True
  draw c hw
onXdgConfigure _ _ _ = pure ()

setScale :: Client -> Int -> IO ()
setScale c n = do
  let s = max 1 n
  old <- readIORef (clScale c)
  when (s /= old) $ do
    writeIORef (clScale c) s
    wins <- readIORef (clWins c)
    mapM_ (schedule c) wins

onEnter :: Client -> [WireVal] -> IO ()
onEnter c [VUInt serial, VObject surf, VFixed x, VFixed y] = do
  writeIORef (clSerial c) serial
  writeIORef (clPointer c) (Just surf)
  let px = round x
      py = round y
  writeIORef (clX c) px
  writeIORef (clY c) py
  withSurface c surf $ \hw -> do
    covered <- coveredByModal hw
    unless covered (pointerMove (hwWidget hw) px py)
onEnter _ _ = pure ()

onLeave :: Client -> [WireVal] -> IO ()
onLeave c [_, VObject surf] = do
  cur <- readIORef (clPointer c)
  when (cur == Just surf) (writeIORef (clPointer c) Nothing)
  withSurface c surf $ \hw -> do
    covered <- coveredByModal hw
    unless covered (pointerLeave (hwWidget hw))
onLeave _ _ = pure ()

onMotion :: Client -> [WireVal] -> IO ()
onMotion c [_, VFixed x, VFixed y] = do
  let px = round x
      py = round y
  writeIORef (clX c) px
  writeIORef (clY c) py
  mf <- readIORef (clPointer c)
  case mf of
    Just surf -> withSurface c surf $ \hw -> do
      covered <- coveredByModal hw
      unless covered (pointerMove (hwWidget hw) px py)
    Nothing -> pure ()
onMotion _ _ = pure ()

onButton :: Client -> [WireVal] -> IO ()
onButton c [VUInt serial, _, VUInt button, VUInt state] = do
  writeIORef (clSerial c) serial
  px <- readIORef (clX c)
  py <- readIORef (clY c)
  mf <- readIORef (clPointer c)
  case mf of
    Just surf -> withSurface c surf $ \hw -> do
      covered <- bringModal hw
      unless covered $ do
        noteActive (hwWidget hw)
        pointerButton (hwWidget hw) (mouseButton button) (pressOf state) px py
    Nothing -> pure ()
onButton _ _ = pure ()

-- Vertical axis value is in surface pixels. Positive is down.
onAxis :: Client -> [WireVal] -> IO ()
onAxis c [_, VUInt 0, VFixed value] = do
  acc <- readIORef (clWheel c)
  let total = acc + value
      px = round total :: Int
  writeIORef (clWheel c) (total - fromIntegral px)
  when (px /= 0) $ do
    px0 <- readIORef (clX c)
    py0 <- readIORef (clY c)
    mf <- readIORef (clPointer c)
    case mf of
      Just surf -> withSurface c surf $ \hw -> do
        covered <- coveredByModal hw
        unless covered (pointerScroll (hwWidget hw) px0 py0 ScrollPixels px)
      Nothing -> pure ()
onAxis _ _ = pure ()

onKeymap :: Client -> [WireVal] -> IO ()
onKeymap c [VUInt fmt, VFd fd, VUInt size] = do
  let cfd = fromIntegral fd
  if fmt == 1 && size > 0 && size < 16777216
    then do
      bs <- readExact cfd (fromIntegral size)
      writeIORef (clXkb c) (parseKeymap bs)
    else pure ()
  closeFd cfd
onKeymap _ _ = pure ()

onKeyEnter :: Client -> [WireVal] -> IO ()
onKeyEnter c [_, VObject surf, _] = withSurface c surf $ \hw -> do
  covered <- bringModal hw
  unless covered $ do
    noteActive (hwWidget hw)
    writeIORef (clKeyboard c) (Just surf)
onKeyEnter _ _ = pure ()

onKeyLeave :: Client -> [WireVal] -> IO ()
onKeyLeave c [_, VObject surf] = do
  cur <- readIORef (clKeyboard c)
  when (cur == Just surf) (writeIORef (clKeyboard c) Nothing)
onKeyLeave _ _ = pure ()

onKey :: Client -> [WireVal] -> IO ()
onKey c [VUInt serial, _, VUInt key, VUInt state] = do
  writeIORef (clSerial c) serial
  xkb <- readIORef (clXkb c)
  shift <- readIORef (clShift c)
  ctrl <- readIORef (clCtrl c)
  group <- readIORef (clGroup c)
  mf <- readIORef (clKeyboard c)
  let k = lookupKey xkb (fromIntegral key) group shift
      press = pressOf state
  case mf of
    Just surf -> withSurface c surf $ \hw -> do
      covered <- bringModal hw
      unless covered $
        -- evdev KEY_A, KEY_C, KEY_V, KEY_X, KEY_Z. Ctrl follows the physical key.
        if press == Press && ctrl && key == 46
          then copyEvent (hwWidget hw)
          else if press == Press && ctrl && key == 47
            then pasteEvent (hwWidget hw)
            else if press == Press && ctrl && key == 45
              then cutEvent (hwWidget hw)
              else if press == Press && ctrl && key == 30
                then selectAllEvent (hwWidget hw)
                else if press == Press && ctrl && key == 44
                  then undoEvent (hwWidget hw)
              else keyEvent (hwWidget hw) press k
    Nothing -> pure ()
onKey _ _ = pure ()

onMods :: Client -> [WireVal] -> IO ()
onMods c [_, VUInt depressed, _, _, VUInt group] = do
  writeIORef (clShift c) (depressed .&. 1 /= 0)
  writeIORef (clCtrl c) (depressed .&. 4 /= 0)
  writeIORef (clGroup c) (fromIntegral group)
onMods _ _ = pure ()

-- wl_data_device, the same read wl-paste uses: selection offer, then receive
-- into a pipe. image/png first, otherwise the text types wl-paste picks.
setupClipboard :: Client -> Conn -> Word32 -> [(Word32, B.ByteString, Word32)] -> Word32 -> IO ()
setupClipboard c conn registry gs seatId = do
  m <- bindGlobal conn registry gs (BC.pack "wl_data_device_manager") 1
  case m of
    Nothing -> pure ()
    Just (mgr, _) -> do
      did <- allocId conn
      writeIORef (clDataMgr c) (Just mgr)
      writeIORef (clDataDev c) (Just did)
      register conn did (dataDeviceEvents c)
      sendReq conn mgr 1 [OUInt did, OUInt seatId]

dataDeviceEvents :: Client -> [EventDef]
dataDeviceEvents c =
  [ EventDef [TObject] (onDataOffer c)
  , EventDef [TUInt, TObject, TFixed, TFixed, TObject] (\_ -> pure ())
  , EventDef [] (\_ -> pure ())
  , EventDef [TUInt, TFixed, TFixed] (\_ -> pure ())
  , EventDef [] (\_ -> pure ())
  , EventDef [TObject] (onSelection c)
  ]

onDataOffer :: Client -> [WireVal] -> IO ()
onDataOffer c [VObject oid] = do
  register (clConn c) oid [EventDef [TString] (onMime c oid)]
  modifyIORef' (clMimes c) (IM.insert (fromIntegral oid) [])
onDataOffer _ _ = pure ()

onMime :: Client -> Word32 -> [WireVal] -> IO ()
onMime c oid [VString mime] =
  modifyIORef' (clMimes c) $
    IM.insertWith (\_ old -> old ++ [mime]) (fromIntegral oid) [mime]
onMime _ _ _ = pure ()

onSelection :: Client -> [WireVal] -> IO ()
onSelection c [VObject oid] = do
  prev <- readIORef (clOffer c)
  case prev of
    Just old | old /= oid && old /= 0 -> do
      sendReq (clConn c) old 2 []
      forget (clConn c) old
      modifyIORef' (clMimes c) (IM.delete (fromIntegral old))
    _ -> pure ()
  writeIORef (clOffer c) (if oid == 0 then Nothing else Just oid)
onSelection _ _ = pure ()

writeClipboard :: Client -> Clipboard -> IO ()
writeClipboard c clip = do
  r <- try (offerClip c clip)
  case r of
    Left (_ :: SomeException) -> pure ()
    Right _ -> pure ()

-- offer, then set_selection. A later paste receives this source.
offerClip :: Client -> Clipboard -> IO ()
offerClip c clip = do
  mgr <- readIORef (clDataMgr c)
  dev <- readIORef (clDataDev c)
  case (mgr, dev) of
    (Just manager, Just device) -> do
      prev <- readIORef (clSource c)
      case prev of
        Just old -> forget (clConn c) old
        Nothing -> pure ()
      sid <- allocId (clConn c)
      register (clConn c) sid (sourceEvents c sid clip)
      -- create_data_source, then offer, then set_selection.
      sendReq (clConn c) manager 0 [OUInt sid]
      mapM_ (offer (clConn c) sid) (clipMimes clip)
      serial <- readIORef (clSerial c)
      sendReq (clConn c) device 1 [OUInt sid, OUInt serial]
      writeIORef (clSource c) (Just sid)
    _ -> pure ()

offer :: Conn -> Word32 -> B.ByteString -> IO ()
offer conn sid mime = sendReq conn sid 0 [OString mime]

clipMimes :: Clipboard -> [B.ByteString]
clipMimes (ClipText _) = textTypes
clipMimes (ClipImage _ _ _) = [BC.pack "image/png"]

sourceEvents :: Client -> Word32 -> Clipboard -> [EventDef]
sourceEvents c sid clip =
  [ EventDef [TString] (\_ -> pure ())
  , EventDef [TString, TFd] (onSend clip)
  , EventDef [] (\_ -> onCancelled c sid)
  ]

onSend :: Clipboard -> [WireVal] -> IO ()
onSend clip [VString mime, VFd fd0] = do
  r <- try send
  case r of
    Left (_ :: SomeException) -> pure ()
    Right _ -> pure ()
  where
    send = do
      let fd = fromIntegral fd0
      writeAll fd (payload mime clip) `onException` closeFd fd
      closeFd fd
onSend _ _ = pure ()

onCancelled :: Client -> Word32 -> IO ()
onCancelled c sid = do
  cur <- readIORef (clSource c)
  when (cur == Just sid) (writeIORef (clSource c) Nothing)
  forget (clConn c) sid

payload :: B.ByteString -> Clipboard -> B.ByteString
payload mime (ClipText t)
  | mime `elem` textTypes = TE.encodeUtf8 (unixNewlines t)
payload mime (ClipImage w h px)
  | mime == BC.pack "image/png" = encodePng w h px
payload _ _ = B.empty

unixNewlines :: T.Text -> T.Text
unixNewlines t = T.replace (T.pack "\r\n") (T.pack "\n") (T.filter (/= '\0') t)

readClipboard :: Client -> IO (Maybe Clipboard)
readClipboard c = do
  r <- try (readOffer c)
  case r of
    Left (_ :: SomeException) -> pure Nothing
    Right v -> pure v

readOffer :: Client -> IO (Maybe Clipboard)
readOffer c = do
  m <- readIORef (clOffer c)
  case m of
    Nothing -> pure Nothing
    Just oid -> do
      mimes <- IM.findWithDefault [] (fromIntegral oid) <$> readIORef (clMimes c)
      if BC.pack "image/png" `elem` mimes
        then do
          bs <- receive c oid (BC.pack "image/png")
          sc <- max 1 <$> readIORef (clScale c)
          case decodePng bs >>= \(w, h, px) -> logicalImage sc w h px of
            Just (lw, lh, px) -> pure (Just (ClipImage lw lh px))
            Nothing -> textOffer c oid mimes
        else textOffer c oid mimes

textOffer :: Client -> Word32 -> [B.ByteString] -> IO (Maybe Clipboard)
textOffer c oid mimes =
  case find (`elem` mimes) textTypes of
    Nothing -> pure Nothing
    Just mime -> do
      bs <- receive c oid mime
      case TE.decodeUtf8' (B.takeWhile (/= 0) bs) of
        Left _ -> pure Nothing
        Right t ->
          let clean =
                T.filter (/= '\0')
                  (T.replace (T.pack "\r") (T.pack "\n")
                    (T.replace (T.pack "\r\n") (T.pack "\n") t))
          in pure (if T.null clean then Nothing else Just (ClipText clean))

textTypes :: [B.ByteString]
textTypes =
  map BC.pack ["text/plain;charset=utf-8", "text/plain", "UTF8_STRING"]

receive :: Client -> Word32 -> B.ByteString -> IO B.ByteString
receive c oid mime = do
  (rd, wr) <- openPipe
  sendReqFds (clConn c) oid 1 [OString mime] [wr]
  closeFd wr
  box <- newEmptyMVar
  _ <- forkIO $ do
    got <- try (readAll rd)
    closeFd rd
    putMVar box (got :: Either SomeException B.ByteString)
  sync (clConn c) `onException` pure ()
  got <- takeMVar box
  case got of
    Left _ -> pure B.empty
    Right bs -> pure bs

coveredByModal :: HostWindow -> IO Bool
coveredByModal hw = do
  m <- focusOwner (hwWidget hw)
  case m of
    Nothing -> pure False
    Just _ -> pure True

-- The compositor keeps a modal child above its parent via set_parent.
-- Input on the parent is dropped either way.
bringModal :: HostWindow -> IO Bool
bringModal = coveredByModal

withSurface :: Client -> Word32 -> (HostWindow -> IO ()) -> IO ()
withSurface c sid act = do
  wins <- readIORef (clWins c)
  case [w | w <- wins, hwSurface w == sid] of
    hw : _ -> do
      alive <- readIORef (hwAlive hw)
      when alive (act hw)
    [] -> pure ()

oneInt :: (Int -> IO ()) -> [WireVal] -> IO ()
oneInt f [VInt n] = f (fromIntegral n)
oneInt _ _ = pure ()

pressOf :: Word32 -> Press
pressOf 1 = Press
pressOf _ = Release

mouseButton :: Word32 -> MouseButton
mouseButton 0x111 = RightButton
mouseButton 0x112 = MiddleButton
mouseButton _ = LeftButton

hasState :: Word32 -> B.ByteString -> Bool
hasState want bs = want `elem` stateWords bs 0

stateWords :: B.ByteString -> Int -> [Word32]
stateWords bs i
  | i + 4 > B.length bs = []
  | otherwise = readWord32 bs i : stateWords bs (i + 4)

bindGlobal :: Conn -> Word32 -> [(Word32, B.ByteString, Word32)] -> B.ByteString -> Word32 -> IO (Maybe (Word32, Word32))
bindGlobal conn registry gs iface wanted =
  case [(n, v) | (n, name, v) <- gs, name == iface] of
    (name, ver) : _ -> do
      i <- allocId conn
      let use = min ver wanted
      sendBind conn registry name iface use i
      pure (Just (i, use))
    [] -> pure Nothing

requireGlobal :: Conn -> Word32 -> [(Word32, B.ByteString, Word32)] -> B.ByteString -> Word32 -> IO (Word32, Word32)
requireGlobal conn registry gs iface wanted = do
  m <- bindGlobal conn registry gs iface wanted
  case m of
    Just b -> pure b
    Nothing -> fail ("HsGUI: compositor is missing " ++ BC.unpack iface)
