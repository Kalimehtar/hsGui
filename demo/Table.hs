module Main where

import Data.IORef (newIORef, readIORef, writeIORef)
import GUI (run)
import qualified GUI.Form as Form
import qualified GUI.Menu as Menu
import GUI.Widget (Widget, setHExpand, setVExpand)
import qualified GUI.Widget.Box as Box
import qualified GUI.Widget.Button as Button
import qualified GUI.Widget.Combo as Combo
import qualified GUI.Widget.Table as Table
import qualified GUI.Widget.Window as Window

main :: IO ()
main = run $ do
  w <- Window.new "Таблица"
  table <- Table.new
  setHExpand table True
  setVExpand table True
  Table.setColumns table
    [ Table.Column "Код" False Nothing
    , Table.Column "Имя" True Nothing
    , Table.Column "Город" True (Just (openCity table))
    ]
  Table.setRows table
    [ ["1", "Анна", "Москва"]
    , ["2", "Борис", "Казань"]
    , ["3", "Вера", ""]
    , ["4", "Глеб", "Пермь"]
    , ["5", "Дарья", "Тверь"]
    , ["6", "Егор", "Москва"]
    , ["7", "Жанна", "Казань"]
    , ["8", "Илья", ""]
    , ["9", "Кира", "Пермь"]
    , ["10", "Лев", "Тверь"]
    , ["11", "Мария", "Москва"]
    , ["12", "Никита", ""]
    ]
  Window.setChild w table
  Menu.context table $ Menu.menu
    [ Menu.item "Добавить строку" $ do
        _ <- Table.appendRow table ["", "", ""]
        pure ()
    , Menu.submenu "Ещё"
        [ Menu.item "Пустая строка" $ do
            _ <- Table.appendRow table ["", "", ""]
            pure ()
        ]
    ]
  Window.setDefaultSize w 460 280
  Window.present w

-- Each click opens its own form. `True` opens it modally: the table ignores
-- the mouse until the form closes, and focus returns to the form.
openCity :: Widget -> Int -> IO ()
openCity table row = do
  form <- cityForm
  Form.onAccept form $ \city ->
    Table.setCell table row 2 city
  Form.present form True

cityForm :: IO Form.Form
cityForm = do
  form <- Form.new "Город"
  Form.setDefaultSize form 220 340
  picked <- newIORef ""
  Form.setResult form (readIORef picked)
  let choose name = do
        writeIORef picked name
        Form.accept form
  Form.setMenu form $ Menu.menu
    [ Menu.submenu "Ещё"
        [ Menu.item "Пермь" (choose "Пермь")
        , Menu.separator
        , Menu.item "Отмена" (Form.cancel form)
        ]
    ]
  Form.setContext form $ Menu.menu
    [ Menu.item "Тверь" (choose "Тверь")
    , Menu.submenu "Ещё"
        [ Menu.item "Пермь" (choose "Пермь")
        , Menu.separator
        , Menu.item "Отмена" (Form.cancel form)
        ]
    ]
  box <- Box.new Box.Vertical 6
  combo <- Combo.new ""
  setHExpand combo True
  Combo.setPlaceholder combo "город"
  Combo.setItems combo ["Москва", "Казань", "Пермь", "Тверь"]
  Combo.onSelected combo choose
  Box.append box combo
  let add name = do
        b <- Button.new name
        setHExpand b True
        Button.onClicked b (choose name)
        Box.append box b
  mapM_ add ["Москва", "Казань", "Пермь", "Тверь"]
  cancel <- Button.new "Отмена"
  setHExpand cancel True
  Button.onClicked cancel (Form.cancel form)
  Box.append box cancel
  Form.setChild form box
  pure form
