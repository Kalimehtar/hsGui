module GUI.Dialog
  ( FileFilter (..)
  , FileDialog (..)
  , openFile
  , saveFile
  ) where

import qualified Data.Text as T
import GUI.HostHooks (getHostHooks, hookOpenFile, hookSaveFile)

data FileFilter = FileFilter
  { filterName :: !T.Text
  , filterPattern :: !T.Text
  }

data FileDialog = FileDialog
  { dialogTitle :: !T.Text
  , dialogFilters :: ![FileFilter]
  , dialogDirectory :: !FilePath
  , dialogName :: !FilePath
  }

openFile :: FileDialog -> IO (Maybe FilePath)
openFile d = do
  hooks <- getHostHooks
  hookOpenFile hooks (dialogTitle d) (pairs d) (dialogDirectory d)

saveFile :: FileDialog -> IO (Maybe FilePath)
saveFile d = do
  hooks <- getHostHooks
  hookSaveFile hooks (dialogTitle d) (pairs d) (dialogDirectory d) (dialogName d)

pairs :: FileDialog -> [(T.Text, T.Text)]
pairs d =
  case dialogFilters d of
    [] -> [(T.pack "Все файлы", T.pack "*.*")]
    fs -> [(filterName f, filterPattern f) | f <- fs]
