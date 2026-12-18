module Main where

import Control.Monad (forM_)
import Data.IORef
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import GUI (run)
import GUI.Style (entryStyle, styleFontSize, stylePadding)
import GUI.Types (Edges (..))
import GUI.Widget (setCanFocus, setHExpand, setStyle, setVExpand)
import qualified GUI.Widget.Button as Button
import qualified GUI.Widget.Grid as Grid
import qualified GUI.Widget.Label as Label
import qualified GUI.Widget.Window as Window
import Text.Printf (printf)

data Op = Add | Sub | Mul | Div

data St = St
  { stAcc :: !(Maybe Double)
  , stOp :: !(Maybe Op)
  , stEntry :: !T.Text
  , stFresh :: !Bool
  }

main :: IO ()
main = run $ do
  ref <- newIORef (St Nothing Nothing "0" True)
  w <- Window.new "Калькулятор"
  grid <- Grid.new 6 6
  Grid.setColumnHomogeneous grid True
  display <- Label.new "0"
  setStyle display $
    entryStyle
      { styleFontSize = 28
      , stylePadding = Edges 10 12 10 12
      }
  setHExpand display True
  let redraw = do
        st <- readIORef ref
        Label.setText display (stEntry st)
      apply f = do
        modifyIORef' ref f
        redraw
  Grid.attach grid display 0 0 4 1
  forM_
    (zip [0 ..] (keys (apply . pushDigit) (apply . pressOp) (apply pressEq) (apply (const blank))))
    $ \(row, specs) ->
      forM_ (zip [0 ..] specs) $ \(col, (caption, act)) -> do
        b <- Button.new caption
        setHExpand b True
        setVExpand b True
        setCanFocus b False
        Button.onClicked b act
        Grid.attach grid b col (row + 1) 1 1
  Window.setChild w grid
  Window.setDefaultSize w 300 380
  Window.present w

keys :: (Char -> IO ()) -> (Op -> IO ()) -> IO () -> IO () -> [[(T.Text, IO ())]]
keys digit oper eq clr =
  [ [("7", digit '7'), ("8", digit '8'), ("9", digit '9'), ("/", oper Div)]
  , [("4", digit '4'), ("5", digit '5'), ("6", digit '6'), ("*", oper Mul)]
  , [("1", digit '1'), ("2", digit '2'), ("3", digit '3'), ("-", oper Sub)]
  , [("C", clr), ("0", digit '0'), ("=", eq), ("+", oper Add)]
  ]

blank :: St
blank = St Nothing Nothing "0" True

failed :: St
failed = St Nothing Nothing "Ошибка" True

pushDigit :: Char -> St -> St
pushDigit d st
  | stFresh st || stEntry st == "0" || stEntry st == "Ошибка" =
      st { stEntry = T.singleton d, stFresh = False }
  | T.length (stEntry st) >= 12 = st
  | otherwise = st { stEntry = stEntry st <> T.singleton d, stFresh = False }

pressOp :: Op -> St -> St
pressOp o st =
  case number st of
    Nothing -> failed
    Just n
      | stFresh st -> st { stAcc = Just (fromMaybe n (stAcc st)), stOp = Just o }
      | otherwise ->
          case (stAcc st, stOp st) of
            (Just a, Just g) -> store o (combine g a n) st
            _ -> st { stAcc = Just n, stOp = Just o, stFresh = True }

pressEq :: St -> St
pressEq st
  | stFresh st = st
  | otherwise =
      case (stAcc st, stOp st, number st) of
        (Just a, Just g, Just n) ->
          case combine g a n of
            Nothing -> failed
            Just r ->
              St Nothing Nothing (format r) True
        _ -> st { stFresh = True }

store :: Op -> Maybe Double -> St -> St
store _ Nothing _ = failed
store o (Just r) st = st { stAcc = Just r, stOp = Just o, stEntry = format r, stFresh = True }

combine :: Op -> Double -> Double -> Maybe Double
combine o a b
  | isNaN r || isInfinite r = Nothing
  | otherwise = Just r
  where
    r = case o of
      Add -> a + b
      Sub -> a - b
      Mul -> a * b
      Div -> a / b

number :: St -> Maybe Double
number st = case reads (T.unpack (stEntry st)) of
  [(n, "")] -> Just n
  _ -> Nothing

format :: Double -> T.Text
format n = T.pack (trim (printf "%.12g" n))

trim :: String -> String
trim s =
  let (mant, expo) = break (`elem` ("eE" :: String)) s
      mant' =
        if '.' `elem` mant
          then reverse (dropWhile (== '.') (dropWhile (== '0') (reverse mant)))
          else mant
  in mant' ++ expo
