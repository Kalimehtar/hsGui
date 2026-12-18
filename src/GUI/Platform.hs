{-# LANGUAGE CPP #-}
module GUI.Platform
  ( hostUsesCSD
  , setHostUsesCSD
  ) where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

-- Wayland has no reliable server-side frame, so the client draws one.
-- Windows and X11 leave the frame to the window manager.
{-# NOINLINE csdRef #-}
csdRef :: IORef Bool
csdRef = unsafePerformIO (newIORef defaultCSD)

defaultCSD :: Bool
#if defined(mingw32_HOST_OS)
defaultCSD = False
#else
defaultCSD = True
#endif

hostUsesCSD :: IO Bool
hostUsesCSD = readIORef csdRef

setHostUsesCSD :: Bool -> IO ()
setHostUsesCSD = writeIORef csdRef
