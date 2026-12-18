{-# LANGUAGE CPP #-}
module GUI.Application
  ( run
  , quit
  , post
  , setHostWake
  , drainPosted
  ) where

import Control.Exception (IOException, catch)
import Control.Monad (when)
import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import GUI.Text.Font (loadDefaultFont)
import System.IO.Unsafe (unsafePerformIO)
#if defined(mingw32_HOST_OS)
import GUI.Backend.Win32 (initHost, loopHost, quitHost)
#elif defined(linux_HOST_OS)
import qualified GUI.Backend.Wayland as Wayland
import qualified GUI.Backend.X11 as X11
#else
#error "HsGUI supports Windows and Linux only"
#endif

run :: IO () -> IO ()
run user = do
  _ <- loadDefaultFont
  initHost
  user
  loopHost

quit :: IO ()
quit = quitHost

#if defined(linux_HOST_OS)
data Backend = BackendWayland | BackendX11

{-# NOINLINE backendRef #-}
backendRef :: IORef Backend
backendRef = unsafePerformIO (newIORef BackendWayland)

initHost :: IO ()
initHost =
  Wayland.initHost `catch` \(_ :: IOException) -> do
    X11.initHost
    atomicWriteIORef backendRef BackendX11

loopHost :: IO ()
loopHost = do
  which <- readIORef backendRef
  case which of
    BackendWayland -> Wayland.loopHost
    BackendX11 -> X11.loopHost

quitHost :: IO ()
quitHost = do
  which <- readIORef backendRef
  case which of
    BackendWayland -> Wayland.quitHost
    BackendX11 -> X11.quitHost
#endif

-- Actions posted from any thread. The flag is set while a wakeup is already
-- queued, so post does not wait and does not run the action itself.
data Posted = Posted !(Seq (IO ())) !Bool

{-# NOINLINE posted #-}
posted :: IORef Posted
posted = unsafePerformIO (newIORef (Posted Seq.empty False))

{-# NOINLINE hostWake #-}
hostWake :: IORef (IO ())
hostWake = unsafePerformIO (newIORef (pure ()))

setHostWake :: IO () -> IO ()
setHostWake act = atomicWriteIORef hostWake act

post :: IO () -> IO ()
post act = do
  send <- atomicModifyIORef' posted $ \(Posted q sent) ->
    (Posted (q |> act) True, not sent)
  when send $ do
    wake <- readIORef hostWake
    wake

-- One pass over the actions queued before this call. A post from an action
-- stays queued for the next wakeup instead of running nested.
drainPosted :: IO ()
drainPosted = do
  acts <- atomicModifyIORef' posted $ \(Posted q _) ->
    (Posted Seq.empty False, toList q)
  mapM_ runPosted acts

runPosted :: IO () -> IO ()
runPosted act = act `catch` \(_ :: IOException) -> pure ()
