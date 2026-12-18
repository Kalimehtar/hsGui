module GUI.Form
  ( Form
  , new
  , setChild
  , setDefaultSize
  , setResult
  , onAccept
  , accept
  , cancel
  , present
  , setMenu
  , setContext
  ) where

import Control.Monad (unless, when)
import Data.IORef
import qualified Data.Text as T
import GUI.Menu (Menu, attach, context)
import GUI.Modal (activeWindow, block, release)
import GUI.Widget (Widget, sameWidget)
import qualified GUI.Widget.Window as Window

-- A top-level window. Several forms can be open at once: they all share
-- the single event loop started by `GUI.run`. `onAccept` is the handler
-- that runs when a value is chosen in this form.
data Form = Form
  { formWin :: !Widget
  , formRead :: !(IORef (IO T.Text))
  , formAccept :: !(IORef [T.Text -> IO ()])
  , formOpen :: !(IORef Bool)
  }

new :: T.Text -> IO Form
new title = do
  win <- Window.new title
  form <-
    Form win
      <$> newIORef (pure T.empty)
      <*> newIORef []
      <*> newIORef False
  Window.onCloseRequest win $ do
    writeIORef (formOpen form) False
    release win
    pure False
  pure form

setChild :: Form -> Widget -> IO ()
setChild form child = Window.setChild (formWin form) child

setDefaultSize :: Form -> Int -> Int -> IO ()
setDefaultSize form width height =
  Window.setDefaultSize (formWin form) width height

-- Puts a menu bar at the top of the form. An empty menu removes it.
setMenu :: Form -> Menu -> IO ()
setMenu form m = attach (formWin form) m

-- Right-click on the form opens this menu. An empty menu removes it.
-- A child that takes the right-click, or has its own context menu, wins.
setContext :: Form -> Menu -> IO ()
setContext form m = context (formWin form) m

-- Read when the user confirms. The text is passed to the accept handlers.
setResult :: Form -> IO T.Text -> IO ()
setResult form act = writeIORef (formRead form) act

-- Run this action when a value is chosen in this form, before the window closes.
-- Each form has its own handlers, so two open forms do not share them.
onAccept :: Form -> (T.Text -> IO ()) -> IO ()
onAccept form act = modifyIORef' (formAccept form) (++ [act])

accept :: Form -> IO ()
accept form = do
  readV <- readIORef (formRead form)
  value <- readV
  handlers <- readIORef (formAccept form)
  mapM_ (\handler -> handler value) handlers
  closeForm form

cancel :: Form -> IO ()
cancel form = closeForm form

-- Shows the form and returns at once. `True` opens it modally over the window
-- that is active now: that parent ignores the mouse, and if it is activated
-- it gives focus to this form. `False` leaves every window responsive.
present :: Form -> Bool -> IO ()
present form modal = do
  open <- readIORef (formOpen form)
  unless open $ do
    when modal $ do
      parent <- activeWindow
      case parent of
        Just owner | not (sameWidget owner (formWin form)) ->
          block owner (formWin form)
        _ -> pure ()
    writeIORef (formOpen form) True
    Window.present (formWin form)

closeForm :: Form -> IO ()
closeForm form = do
  open <- readIORef (formOpen form)
  when open $ do
    writeIORef (formOpen form) False
    Window.requestClose (formWin form)
