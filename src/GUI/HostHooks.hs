module GUI.HostHooks
  ( HostHooks (..)
  , Clipboard (..)
  , setHostHooks
  , getHostHooks
  ) where

import qualified Data.ByteString as B
import Data.IORef
import qualified Data.Text as T
import GUI.Widget (Widget)
import System.IO.Unsafe (unsafePerformIO)

data Clipboard
  = ClipText !T.Text
  | ClipImage !Int !Int !B.ByteString

data HostHooks = HostHooks
  { hookShow :: Widget -> IO ()
  , hookPaste :: IO (Maybe Clipboard)
  , hookCopy :: Clipboard -> IO ()
  , hookOpenFile :: T.Text -> [(T.Text, T.Text)] -> FilePath -> IO (Maybe FilePath)
  , hookSaveFile
      :: T.Text -> [(T.Text, T.Text)] -> FilePath -> FilePath -> IO (Maybe FilePath)
  }

{-# NOINLINE hostHooksRef #-}
hostHooksRef :: IORef (Maybe HostHooks)
hostHooksRef = unsafePerformIO (newIORef Nothing)

setHostHooks :: HostHooks -> IO ()
setHostHooks = writeIORef hostHooksRef . Just

getHostHooks :: IO HostHooks
getHostHooks = do
  m <- readIORef hostHooksRef
  case m of
    Just h -> pure h
    Nothing -> fail "HsGUI: present called outside GUI.run"
