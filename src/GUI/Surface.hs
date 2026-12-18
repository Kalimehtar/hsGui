module GUI.Surface
  ( Surface (..)
  ) where

import qualified Data.Text as T
import GUI.Types (ResizeEdge)

-- One native toplevel. Invalidating marks the whole frame damaged.
data Surface = Surface
  { surfaceInvalidate :: IO ()
  , surfaceSetTitle :: T.Text -> IO ()
  , surfaceMove :: IO ()
  , surfaceResize :: ResizeEdge -> IO ()
  , surfaceMinimize :: IO ()
  , surfaceToggleMaximize :: IO ()
  , surfaceMaximized :: IO Bool
  , surfaceDestroy :: IO ()
  }
