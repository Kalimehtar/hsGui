module Main where

import GUI (run)
import GUI.Widget (Widget, setHExpand, setVExpand)
import qualified GUI.Widget.Tree as Tree
import qualified GUI.Widget.Window as Window

main :: IO ()
main = run $ do
  w <- Window.new "Дерево"
  tree <- Tree.new
  setHExpand tree True
  setVExpand tree True
  Tree.setItems tree
    [ Tree.TreeItem "Проект"
        [ Tree.TreeItem "src"
            [ Tree.TreeItem "Main.hs" []
            , Tree.TreeItem "GUI"
                [ Tree.TreeItem "Tree.hs" []
                ]
            ]
        , Tree.TreeItem "README" []
        ]
    ]
  roots <- Tree.getRoots tree
  mapM_ (expandAll tree) roots
  Window.setChild w tree
  Window.setDefaultSize w 280 320
  Window.present w

expandAll :: Widget -> Tree.Node -> IO ()
expandAll tree node = do
  kids <- Tree.getChildren tree node
  if null kids
    then pure ()
    else do
      Tree.setExpanded tree node True
      mapM_ (expandAll tree) kids
