{-# LANGUAGE NoOverloadedStrings #-}
-- Enough of an XKB keymap to turn evdev keycodes into characters.
-- libxkbcommon is not used. AltGr and dead keys are left unresolved.
module GUI.Backend.Wayland.Xkb
  ( Xkb
  , emptyXkb
  , parseKeymap
  , lookupKey
  ) where

import Data.Char (chr, digitToInt, isHexDigit)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import GUI.Types (Key (..))

-- keycode -> group -> level -> key
newtype Xkb = Xkb (IntMap (IntMap [Key]))

emptyXkb :: Xkb
emptyXkb = Xkb IM.empty

-- evdev is the code from wl_keyboard.key. XKB keycodes are usually evdev + 8.
lookupKey :: Xkb -> Int -> Int -> Bool -> Key
lookupKey (Xkb m) evdev group shift =
  let code = evdev + 8
      levels = case IM.lookup code m of
        Just gs -> case IM.lookup group gs of
          Just ls -> ls
          Nothing -> IM.findWithDefault [] 0 gs
        Nothing -> []
      idx = if shift && length levels > 1 then 1 else 0
  in if idx < length levels then levels !! idx else KeyUnknown

parseKeymap :: B.ByteString -> Xkb
parseKeymap bs =
  let text = BC.unpack bs
      names = keycodes text
      syms = symbols text
      table = IM.fromList
        [ (code, groups)
        | (name, groups) <- Map.toList syms
        , Just code <- [Map.lookup name names]
        ]
  in Xkb table

keycodes :: String -> Map String Int
keycodes s = Map.fromList (go s)
  where
    go [] = []
    go ('<' : rest) =
      case break (== '>') rest of
        (name, '>' : after) -> case dropWhile (\c -> c == ' ' || c == '\t') after of
          '=' : more ->
            let (num, rest') = span (\c -> c >= '0' && c <= '9') (dropWhile (== ' ') more)
            in if null num then go rest' else (name, read num) : go rest'
          _ -> go after
        _ -> []
    go (_ : rest) = go rest

-- name -> group -> levels
symbols :: String -> Map String (IntMap [Key])
symbols s = Map.fromListWith IM.union (findKeys s)
  where
    findKeys [] = []
    findKeys rest
      | "key" `isPrefix` dropSpace rest =
          let afterKey = dropSpace (drop 3 (dropSpace rest))
          in case afterKey of
               '<' : more ->
                 case break (== '>') more of
                   (name, '>' : after) ->
                     let (body, rest') = takeBlock after
                         groups = parseBody body
                     in (name, groups) : findKeys rest'
                   _ -> findKeys more
               _ -> findKeys (drop 1 rest)
      | otherwise = findKeys (drop 1 rest)
    isPrefix p xs = take (length p) xs == p
    dropSpace = dropWhile (\c -> c == ' ' || c == '\n' || c == '\r' || c == '\t')

takeBlock :: String -> (String, String)
takeBlock s = case dropWhile (/= '{') s of
  '{' : rest ->
    let (body, after) = scan (1 :: Int) rest
    in (body, after)
  _ -> ("", s)
  where
    scan 0 rest = ("", rest)
    scan _ [] = ("", [])
    scan n ('{' : rest) =
      let (b, r) = scan (n + 1) rest
      in ('{' : b, r)
    scan n ('}' : rest)
      | n == 1 = ("", rest)
      | otherwise =
          let (b, r) = scan (n - 1) rest
          in ('}' : b, r)
    scan n (c : rest) =
      let (b, r) = scan n rest
      in (c : b, r)

parseBody :: String -> IntMap [Key]
parseBody body
  | not (null explicit) = IM.fromList explicit
  | otherwise = case brackets body of
      [syms] -> singleList (map keyFromSym syms) (typeName body)
      _ -> IM.empty
  where
    explicit = groupAssigns body

groupAssigns :: String -> [(Int, [Key])]
groupAssigns s = go s
  where
    go [] = []
    go rest
      | "symbols[Group" `isPrefix` rest =
          let after = drop (length "symbols[Group") rest
              (num, more) = span (\c -> c >= '0' && c <= '9') after
          in case dropWhile (/= '[') more of
               '[' : inside ->
                 let (content, rest') = break (== ']') inside
                     keys = map keyFromSym (splitSyms content)
                     g = if null num then 0 else read num - 1
                 in (g, keys) : go (drop 1 rest')
               _ -> go (drop 1 rest)
      | otherwise = go (drop 1 rest)
    isPrefix p xs = take (length p) xs == p

brackets :: String -> [[String]]
brackets s = case dropWhile (/= '[') s of
  '[' : rest ->
    let (content, more) = break (== ']') rest
    in splitSyms content : brackets (drop 1 more)
  _ -> []

splitSyms :: String -> [String]
splitSyms s =
  [ trim t
  | t <- pieces s
  , not (null (trim t))
  ]
  where
    pieces [] = [""]
    pieces (',' : rest) = "" : pieces rest
    pieces (c : rest) = case pieces rest of
      [] -> [[c]]
      h : t -> (c : h) : t
    trim = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse

singleList :: [Key] -> String -> IntMap [Key]
singleList syms typ
  | "FOUR_LEVEL" `substr` typ = IM.singleton 0 syms
  | length syms >= 4 && even (length syms) && "ALPHABETIC" `substr` typ =
      pairs 0 syms
  | length syms == 4 && "FOUR_LEVEL" `notSubstr` typ && "PC" `notSubstr` typ =
      -- Compact form [a, A, Cyrillic_a, Cyrillic_A] is two groups of two.
      pairs 0 syms
  | otherwise = IM.singleton 0 syms
  where
    pairs _ [] = IM.empty
    pairs i (a : b : rest) = IM.insert i [a, b] (pairs (i + 1) rest)
    pairs i [a] = IM.singleton i [a]
    substr needle hay = any (needle ==) (windows (length needle) hay)
    notSubstr n h = not (substr n h)
    windows n xs
      | length xs < n = []
      | otherwise = take n xs : windows n (drop 1 xs)

typeName :: String -> String
typeName s = case dropWhile (/= '"') s of
  '"' : rest -> takeWhile (/= '"') rest
  _ -> ""

keyFromSym :: String -> Key
keyFromSym name = case Map.lookup name keysymNames of
  Just k -> k
  Nothing -> case name of
    [c] -> KeyChar c
    'U' : hex | all isHexDigit hex && not (null hex) ->
      KeyChar (chr (hexInt hex))
    _ -> KeyUnknown

hexInt :: String -> Int
hexInt = foldl (\a c -> a * 16 + digitToInt c) 0

keysymNames :: Map String Key
keysymNames = Map.fromList $
  [ ("space", KeySpace)
  , ("Escape", KeyEscape)
  , ("Tab", KeyTab)
  , ("Return", KeyReturn)
  , ("KP_Enter", KeyReturn)
  , ("BackSpace", KeyBackspace)
  , ("Delete", KeyDelete)
  , ("Home", KeyHome)
  , ("End", KeyEnd)
  , ("Left", KeyLeft)
  , ("Right", KeyRight)
  , ("Up", KeyUp)
  , ("Down", KeyDown)
  , ("Prior", KeyPageUp)
  , ("Next", KeyPageDown)
  , ("Page_Up", KeyPageUp)
  , ("Page_Down", KeyPageDown)
  , ("KP_Prior", KeyPageUp)
  , ("KP_Next", KeyPageDown)
  ]
  ++ [(n, KeyChar c) | (n, c) <- cyrillic]

cyrillic :: [(String, Char)]
cyrillic =
  [ ("Cyrillic_a", 'а'), ("Cyrillic_be", 'б'), ("Cyrillic_ve", 'в')
  , ("Cyrillic_ghe", 'г'), ("Cyrillic_de", 'д'), ("Cyrillic_ie", 'е')
  , ("Cyrillic_zhe", 'ж'), ("Cyrillic_ze", 'з'), ("Cyrillic_i", 'и')
  , ("Cyrillic_shorti", 'й'), ("Cyrillic_ka", 'к'), ("Cyrillic_el", 'л')
  , ("Cyrillic_em", 'м'), ("Cyrillic_en", 'н'), ("Cyrillic_o", 'о')
  , ("Cyrillic_pe", 'п'), ("Cyrillic_er", 'р'), ("Cyrillic_es", 'с')
  , ("Cyrillic_te", 'т'), ("Cyrillic_u", 'у'), ("Cyrillic_ef", 'ф')
  , ("Cyrillic_ha", 'х'), ("Cyrillic_tse", 'ц'), ("Cyrillic_che", 'ч')
  , ("Cyrillic_sha", 'ш'), ("Cyrillic_shcha", 'щ'), ("Cyrillic_hardsign", 'ъ')
  , ("Cyrillic_yeru", 'ы'), ("Cyrillic_softsign", 'ь'), ("Cyrillic_e", 'э')
  , ("Cyrillic_yu", 'ю'), ("Cyrillic_ya", 'я'), ("Cyrillic_io", 'ё')
  , ("Cyrillic_A", 'А'), ("Cyrillic_BE", 'Б'), ("Cyrillic_VE", 'В')
  , ("Cyrillic_GHE", 'Г'), ("Cyrillic_DE", 'Д'), ("Cyrillic_IE", 'Е')
  , ("Cyrillic_ZHE", 'Ж'), ("Cyrillic_ZE", 'З'), ("Cyrillic_I", 'И')
  , ("Cyrillic_SHORTI", 'Й'), ("Cyrillic_KA", 'К'), ("Cyrillic_EL", 'Л')
  , ("Cyrillic_EM", 'М'), ("Cyrillic_EN", 'Н'), ("Cyrillic_O", 'О')
  , ("Cyrillic_PE", 'П'), ("Cyrillic_ER", 'Р'), ("Cyrillic_ES", 'С')
  , ("Cyrillic_TE", 'Т'), ("Cyrillic_U", 'У'), ("Cyrillic_EF", 'Ф')
  , ("Cyrillic_HA", 'Х'), ("Cyrillic_TSE", 'Ц'), ("Cyrillic_CHE", 'Ч')
  , ("Cyrillic_SHA", 'Ш'), ("Cyrillic_SHCHA", 'Щ'), ("Cyrillic_HARDSIGN", 'Ъ')
  , ("Cyrillic_YERU", 'Ы'), ("Cyrillic_SOFTSIGN", 'Ь'), ("Cyrillic_E", 'Э')
  , ("Cyrillic_YU", 'Ю'), ("Cyrillic_YA", 'Я')  , ("Cyrillic_IO", 'Ё')
  , ("Cyrillic_shcha", 'щ')
  , ("Cyrillic_SHCHA", 'Щ')
  ]
