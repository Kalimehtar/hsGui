module Main where

import qualified Data.Text as T
import GUI (run)
import GUI.Text.Font (requireFont, useWidestFallbacks)
import GUI.Widget (setHExpand, setVExpand)
import qualified GUI.Widget.Notebook as Notebook
import qualified GUI.Widget.TextView as TextView
import qualified GUI.Widget.Window as Window

main :: IO ()
main = run $ do
  font <- requireFont
  useWidestFallbacks font
  w <- Window.new "Текст"
  nb <- Notebook.new
  Notebook.setTabStyle nb Notebook.closableTabs
  setHExpand nb True
  setVExpand nb True
  first <- TextView.new $ T.intercalate "\n"
    [ "Первая строка достаточно длинная, чтобы перенестись."
    , "Вторая строка."
    , "Запасной шрифт: 一 😀"
    ]
  second <- TextView.new "Вторая вкладка."
  setHExpand first True
  setVExpand first True
  setHExpand second True
  setVExpand second True
  _ <- Notebook.appendPage nb "Первый" first
  _ <- Notebook.appendPage nb "Второй" second
  Window.setChild w nb
  Window.setDefaultSize w 360 240
  Window.present w
