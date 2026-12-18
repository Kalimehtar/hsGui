module GUI.Widget.Header
  ( HeaderActions (..)
  , buildHeader
  ) where

import Data.IORef
import Data.Word (Word64)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTimeNSec)
import GUI.Style
import GUI.Types (Align (..))
import GUI.Widget
import GUI.Widget.Box (Orientation (..))
import qualified GUI.Widget.Box as Box
import qualified GUI.Widget.Button as Button
import qualified GUI.Widget.Label as Label

data HeaderActions = HeaderActions
  { haMove :: IO ()
  , haMinimize :: IO ()
  , haMaximize :: IO ()
  , haClose :: IO ()
  }

-- Title label is returned so the window can update it.
buildHeader :: T.Text -> HeaderActions -> IO (Widget, Widget)
buildHeader title actions = do
  bar <- Box.new Horizontal 4
  setStyle bar headerStyle
  setHExpand bar True
  titleL <- Label.new title
  setHExpand titleL True
  setVAlign titleL AlignCenter
  bMin <- small "—"
  bMax <- small "□"
  bClose <- small "×"
  Button.onClicked bMin (haMinimize actions)
  Button.onClicked bMax (haMaximize actions)
  Button.onClicked bClose (haClose actions)
  Box.append bar titleL
  Box.append bar bMin
  Box.append bar bMax
  Box.append bar bClose
  lastClick <- newIORef (0 :: Word64)
  setPointerPress bar $ do
    now <- getMonotonicTimeNSec
    prev <- readIORef lastClick
    writeIORef lastClick now
    if prev /= 0 && now - prev < 400000000
      then haMaximize actions
      else haMove actions
  pure (bar, titleL)
  where
    small label = do
      b <- Button.new label
      setStyle b headerButtonStyle
      setCanFocus b False
      pure b
