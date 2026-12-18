module GUI
  ( run
  , quit
  , post
  , copyEvent
  , cutEvent
  , pasteEvent
  , undoEvent
  , selectAllEvent
  , deleteEvent
  ) where

import GUI.Application (post, quit, run)
import GUI.Dispatch
  ( copyEvent
  , cutEvent
  , deleteEvent
  , pasteEvent
  , selectAllEvent
  , undoEvent
  )
