module Main where

import Control.Monad (unless)
import Data.Char (toLower)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Bits
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word32)
import GUI.Backend.DBus
import GUI.Backend.Wayland.Wire
import GUI.Backend.Wayland.Xkb
import GUI.Image (decodePng, encodePng, logicalImage)
import qualified GUI.Widget.Combo as Combo
import qualified GUI.Form as Form
import qualified GUI.Menu as Menu
import qualified GUI.Widget.Table as Table
import GUI.Text.Font
  ( fontTtf
  , gbWidth
  , glyphBitmap
  , glyphHasInk
  , loadDefaultFont
  , loadFontFile
  , useWidestFallbacks
  , variantFont
  , widestFallbackPaths
  )
import GUI.Text.Ttf
  ( Pt (..)
  , parseTtf
  , ttfAdvance
  , ttfGlyphId
  , ttfHasGlyph
  , ttfKern
  , ttfOutline
  , ttfUnitsPerEm
  , readCmapCount
  )
import GUI.Style (defaultStyle, stylePadding)
import GUI.Types
  ( Align (..)
  , Edges (..)
  , FontVariant (..)
  , Key (..)
  , Orientation (..)
  , Rect (..)
  , SizeRequest (..)
  )
import GUI.Widget
  ( Widget
  , WidgetOps (..)
  , getAllocation
  , newWidget
  , noopOps
  , setHAlign
  , setHExpand
  , setStyle
  , setVExpand
  , widgetMeasure
  , widgetPlace
  )
import qualified GUI.Widget.Grid as Grid
import System.Exit (exitFailure)

main :: IO ()
main = do
  testWire
  testXkb
  testGlyphs
  testPng
  testDBus
  testTable
  testMenu
  testCombo
  testGrid
  putStrLn "ok"

testWire :: IO ()
testWire = do
  let msg = encodeMsg 7 3 [OString (BC.pack "hi"), OUInt 9]
  case splitMessage msg of
    Right (Just (obj, op, body, rest)) -> do
      check "object" (obj == 7)
      check "opcode" (op == 3)
      check "tail" (B.null rest)
      case decodeArgs [TString, TUInt] [] body of
        Right ([VString s, VUInt n], [], leftover) -> do
          check "string" (s == BC.pack "hi")
          check "uint" (n == 9)
          check "body tail" (B.null leftover)
        other -> fail ("decode " ++ show other)
    other -> fail ("split " ++ show other)
  let bound = encodeBind 2 5 (BC.pack "wl_compositor") 4 8
  check "bind name" (B.isInfixOf (BC.pack "wl_compositor") bound)
  case splitMessage bound of
    Right (Just (reg, 0, body, rest)) -> do
      check "registry id" (reg == 2)
      check "bind tail" (B.null rest)
      case decodeArgs [TUInt, TString, TUInt, TUInt] [] body of
        Right ([VUInt name, VString iface, VUInt ver, VUInt newId], [], _) -> do
          check "bind global" (name == 5)
          check "bind iface" (iface == BC.pack "wl_compositor")
          check "bind ver" (ver == 4)
          check "bind id" (newId == 8)
        other -> fail ("bind decode " ++ show other)
    other -> fail ("bind split " ++ show other)
  -- "a" + NUL is length 2, padded to 4 data bytes. Header is 8, length word is 4.
  let padded = encodeMsg 1 0 [OString (BC.pack "a")]
  check "string padding" (B.length padded == 16)

testXkb :: IO ()
testXkb = do
  let km = BC.pack $ unlines
        [ "xkb_keymap {"
        , "xkb_keycodes { <AD01> = 24; };"
        , "xkb_symbols {"
        , "key <AD01> { symbols[Group1]= [ q, Q ], symbols[Group2]= [ Cyrillic_shorti, Cyrillic_SHORTI ] };"
        , "};"
        , "}"
        ]
      xkb = parseKeymap km
  -- evdev 16 + 8 = xkb keycode 24
  check "xkb q" (lookupKey xkb 16 0 False == KeyChar 'q')
  check "xkb Q" (lookupKey xkb 16 0 True == KeyChar 'Q')
  check "xkb shorti" (lookupKey xkb 16 1 False == KeyChar 'й')

testGlyphs :: IO ()
testGlyphs = do
  font <- loadFontFile "C:\\Windows\\Fonts\\segoeui.ttf"
  mapM_ (one font) ['A', 'Ж']
  let t = fontTtf font
      a = ttfGlyphId t 'A'
      v = ttfGlyphId t 'V'
      eCs = fromMaybe [] (ttfOutline t (ttfGlyphId t 'e'))
      eaCs = fromMaybe [] (ttfOutline t (ttfGlyphId t 'é'))
      ymax cs = maximum (0 : [y | c <- cs, Pt _ y _ <- c])
  check "kern AV" (ttfKern t a v < 0)
  check "eacute parts" (length eaCs > length eCs)
  check "eacute accent" (ymax eaCs > ymax eCs)
  b128 <- glyphBitmap font 128 'W'
  b256 <- glyphBitmap font 256 'W'
  check "large glyph" (gbWidth b256 > 192)
  check "large scales" (gbWidth b256 > gbWidth b128 + gbWidth b128 `div` 2)
  let bold = fontTtf (variantFont font Bold)
      italic = fontTtf (variantFont font Italic)
      both = fontTtf (variantFont font BoldItalic)
      adv f ch = ttfAdvance f (ttfGlyphId f ch)
  check "bold wider" (adv bold 'H' > adv t 'H')
  check "italic outline"
    (ttfOutline italic (ttfGlyphId italic 'A') /= ttfOutline t (ttfGlyphId t 'A'))
  check "bold italic wider" (adv both 'H' > adv t 'H')
  check "smiley absent" (not (ttfHasGlyph t '\x263A'))
  tofu <- glyphHasInk font 48 '\x263A'
  check "no tofu" (not tofu)
  hanAlone <- glyphHasInk font 48 '\x4E00'
  check "han not a box" (not hanAlone)
  face <- loadDefaultFont
  ink <- glyphHasInk face 48 '\x263A'
  check "fallback smiley" ink
  han <- glyphHasInk face 48 '\x4E00'
  check "fallback han" han
  let primary = "C:\\Windows\\Fonts\\segoeui.ttf"
      known =
        [ "C:\\Windows\\Fonts\\arial.ttf"
        , "C:\\Windows\\Fonts\\malgun.ttf"
        , "C:\\Windows\\Fonts\\msgothic.ttc"
        , "C:\\Windows\\Fonts\\msyh.ttc"
        , "C:\\Windows\\Fonts\\YuGothR.ttc"
        , "C:\\Windows\\Fonts\\seguisym.ttf"
        ]
  chain <- widestFallbackPaths primary
  counts <- mapM readCmapCount chain
  scores <- mapM readCmapCount known
  segoeN <- readCmapCount primary
  let best = maximum (0 : scores)
  check "widest chain" $
    length chain <= 8
      && not (null counts)
      && counts == sort counts
      && last counts == maximum counts
      && last counts >= best
      && best > segoeN
      && segoeN > 100
      && all (\p -> map toLower p /= map toLower primary) chain
  emojiFont <- loadFontFile primary
  useWidestFallbacks emojiFont
  grin <- glyphHasInk emojiFont 48 '\x1F600'
  check "emoji" grin
  ttc <- B.readFile "C:\\Windows\\Fonts\\msgothic.ttc"
  case parseTtf ttc of
    Left err -> fail ("ttc " ++ err)
    Right tt -> check "ttc face" (ttfUnitsPerEm tt > 0 && ttfHasGlyph tt 'A')
  where
    one font ch = do
      let gid = ttfGlyphId (fontTtf font) ch
      check ("glyph id " ++ [ch]) (gid /= 0)
      ink <- glyphHasInk font 32 ch
      check ("glyph ink " ++ [ch]) ink

testPng :: IO ()
testPng = do
  let red = B.pack [0, 0, 255, 255]
  case decodePng (encodePng 1 1 red) of
    Just (w, h, px) -> do
      check "png encode size" (w == 1 && h == 1 && B.length px == 4)
      check "png encode red" (px == red)
    Nothing -> fail "png encode"
  -- 2x2 RGB. Second row uses the Sub filter: blue, then white.
  let raw = B.pack
        [ 0, 255, 0, 0, 0, 255, 0
        , 1, 0, 0, 255, 255, 255, 0
        ]
      png = pngFile 2 2 2 raw
  case decodePng png of
    Nothing -> fail "png decode"
    Just (w, h, px) -> do
      check "png size" (w == 2 && h == 2 && B.length px == 16)
      check "png red" (B.take 4 px == B.pack [0, 0, 255, 255])
      check "png green" (B.take 4 (B.drop 4 px) == B.pack [0, 255, 0, 255])
      check "png blue" (B.take 4 (B.drop 8 px) == B.pack [255, 0, 0, 255])
      check "png white" (B.drop 12 px == B.pack [255, 255, 255, 255])
  -- System.Drawing PNG: dynamic Huffman, colour type 6, ancillary chunks.
  let dyn = B.pack
        [ 137, 80, 78, 71, 13, 10, 26, 10, 0, 0, 0, 13, 73, 72, 68, 82
        , 0, 0, 0, 2, 0, 0, 0, 2, 8, 6, 0, 0, 0, 114, 182, 13
        , 36, 0, 0, 0, 1, 115, 82, 71, 66, 0, 174, 206, 28, 233, 0, 0
        , 0, 4, 103, 65, 77, 65, 0, 0, 177, 143, 11, 252, 97, 5, 0, 0
        , 0, 9, 112, 72, 89, 115, 0, 0, 14, 195, 0, 0, 14, 195, 1, 199
        , 111, 168, 100, 0, 0, 0, 19, 73, 68, 65, 84, 24, 87, 99, 248
        , 207, 192, 240, 31, 12, 25, 24, 254, 131, 1, 0, 73, 200, 9, 247
        , 150, 222, 77, 46, 0, 0, 0, 0, 73, 69, 78, 68, 174, 66, 96, 130
        ]
  case decodePng dyn of
    Just (2, 2, px) -> do
      check "dyn red" (B.take 4 px == B.pack [0, 0, 255, 255])
      check "dyn green" (B.take 4 (B.drop 4 px) == B.pack [0, 255, 0, 255])
      check "dyn blue" (B.take 4 (B.drop 8 px) == B.pack [255, 0, 0, 255])
      check "dyn white" (B.drop 12 px == B.pack [255, 255, 255, 255])
    other -> fail ("dynamic png " ++ show other)
  case logicalImage 2 2 2 pxOf of
    Just (1, 1, one) -> check "scale" (one == B.pack [1, 2, 3, 4])
    _ -> fail "logical image"
  where
    pxOf = B.pack
      [ 1, 2, 3, 4, 0, 0, 0, 0
      , 0, 0, 0, 0, 0, 0, 0, 0
      ]

pngFile :: Int -> Int -> Int -> B.ByteString -> B.ByteString
pngFile w h color raw =
  B.pack [137, 80, 78, 71, 13, 10, 26, 10]
    <> chunk "IHDR" (be w <> be h <> B.pack [8, fromIntegral color, 0, 0, 0])
    <> chunk "IDAT" (zlibStore raw)
    <> chunk "IEND" B.empty

chunk :: String -> B.ByteString -> B.ByteString
chunk kind dat =
  let body = B.pack (map (fromIntegral . fromEnum) kind) <> dat
  in be (B.length dat) <> body <> be (crc body)

zlibStore :: B.ByteString -> B.ByteString
zlibStore raw =
  let n = B.length raw
      nlen = n `xor` 0xFFFF
      block =
        B.pack
          [ 1
          , fromIntegral (n .&. 255)
          , fromIntegral ((n `shiftR` 8) .&. 255)
          , fromIntegral (nlen .&. 255)
          , fromIntegral ((nlen `shiftR` 8) .&. 255)
          ]
          <> raw
  in B.pack [0x78, 0x01] <> block <> be (adler raw)

adler :: B.ByteString -> Int
adler bs =
  let (a, b) = B.foldl' step (1 :: Word32, 0 :: Word32) bs
      step (s1, s2) w =
        let s1' = (s1 + fromIntegral w) `mod` 65521
            s2' = (s2 + s1') `mod` 65521
        in (s1', s2')
  in fromIntegral ((b `shiftL` 16) .|. a)

crc :: B.ByteString -> Int
crc bs = fromIntegral (complement (B.foldl' step 0xFFFFFFFF bs) :: Word32)
  where
    step c w =
      let i = fromIntegral ((c `xor` fromIntegral w) .&. 0xFF) :: Int
      in (table !! i) `xor` (c `shiftR` 8)
    table = map entry [0 .. 255 :: Int]
    entry n = go (8 :: Int) (fromIntegral n :: Word32)
    go 0 c = c
    go k c
      | c .&. 1 /= 0 = go (k - 1) ((c `shiftR` 1) `xor` 0xEDB88320)
      | otherwise = go (k - 1) (c `shiftR` 1)

be :: Int -> B.ByteString
be n = B.pack
  [ fromIntegral ((n `shiftR` 24) .&. 255)
  , fromIntegral ((n `shiftR` 16) .&. 255)
  , fromIntegral ((n `shiftR` 8) .&. 255)
  , fromIntegral (n .&. 255)
  ]

testDBus :: IO ()
testDBus = do
  let hello = encodeCall 1
        (BC.pack "/org/freedesktop/DBus")
        (BC.pack "org.freedesktop.DBus")
        (BC.pack "org.freedesktop.DBus")
        (BC.pack "Hello")
        []
  check "hello endian" (B.index hello 0 == 0x6C)
  case decodeMessage hello of
    Left err -> fail err
    Right msg -> do
      check "hello type" (inType msg == 1)
      check "hello serial" (inSerial msg == 1)
      check "hello member" (inMember msg == BC.pack "Hello")
      check "hello path" (inPath msg == BC.pack "/org/freedesktop/DBus")
      check "hello empty" (null (inBody msg))
      check "hello no reply" (inReply msg == Nothing)
  let uri = BC.pack "file:///tmp/a%20b"
      vals =
        [ DVUInt 0
        , DVDict [(BC.pack "uris", DVArray "s" [DVString uri])]
        ]
      response = encodeCall 7
        (BC.pack "/request/hsgui")
        (BC.pack "org.freedesktop.portal.Desktop")
        (BC.pack "org.freedesktop.portal.Request")
        (BC.pack "Response")
        vals
      filt =
        DVArray "(sa(us))"
          [ DVStruct
              [ DVString (BC.pack "Haskell")
              , DVArray "(us)"
                  [ DVStruct [DVUInt 0, DVString (BC.pack "*.hs")]
                  , DVStruct [DVUInt 0, DVString (BC.pack "*.lhs")]
                  ]
              ]
          ]
      folder = DVBytes (BC.pack "/tmp")
  roundTrip "response" response vals
  roundTrip "bytes" (encodeCall 1 (BC.pack "/p") (BC.pack "d") (BC.pack "i") (BC.pack "m") [folder]) [folder]
  roundTrip "filter" (encodeCall 1 (BC.pack "/p") (BC.pack "d") (BC.pack "i") (BC.pack "m") [filt]) [filt]

roundTrip :: String -> B.ByteString -> [DValue] -> IO ()
roundTrip name bs expect =
  case decodeMessage bs of
    Left err -> fail (name ++ ": " ++ err)
    Right msg -> check name (inBody msg == expect)

testTable :: IO ()
testTable = do
  t <- Table.new
  Table.setColumns t
    [ Table.Column "a" True Nothing
    , Table.Column "b" False (Just (\_ -> pure ()))
    ]
  Table.setRows t [["1"], ["2", "3", "extra"]]
  rows <- Table.getRows t
  check "pad" (rows == [["1", ""], ["2", "3"]])
  Table.setCell t 0 1 "q"
  v <- Table.getCell t 0 1
  check "cell" (v == "q")
  missing <- Table.getCell t 5 0
  check "missing" (missing == "")
  Table.setCell t 9 0 "no"
  after <- Table.getRows t
  check "untouched" (after == [["1", "q"], ["2", "3"]])
  i <- Table.appendRow t ["4"]
  check "index" (i == 2)
  got <- Table.getCell t 2 0
  check "appended" (got == "4")
  Table.setChooser t 0 (Just (\_ -> pure ()))

testMenu :: IO ()
testMenu = do
  form <- Form.new "m"
  let bar =
        Menu.menu
          [ Menu.item "A" (pure ())
          , Menu.submenu "B" [Menu.separator, Menu.item "C" (pure ())]
          ]
  Form.setMenu form bar
  Form.setMenu form (Menu.menu [])

testCombo :: IO ()
testCombo = do
  c <- Combo.new "a"
  Combo.setItems c ["a", "b"]
  items <- Combo.getItems c
  check "combo items" (items == ["a", "b"])
  Combo.setText c "b"
  text <- Combo.getText c
  check "combo text" (text == "b")
  Combo.setPlaceholder c "hint"

testGrid :: IO ()
testGrid = do
  wide <- fixed 10 8
  narrow <- fixed 20 8
  setHExpand wide True
  setHExpand narrow True
  setVExpand wide True
  setVExpand narrow True
  grid <- Grid.new 4 4
  Grid.attach grid wide 0 0 1 1
  Grid.attach grid narrow 1 0 1 1
  SizeRequest mn nat <- widgetMeasure grid Horizontal (-1)
  check "grid width" (mn == 34 && nat == 34)
  widgetPlace grid (Rect 0 0 54 8)
  aw <- getAllocation wide
  an <- getAllocation narrow
  check "grid place" (aw == Rect 0 0 20 8 && an == Rect 24 0 30 8)

  left <- fixed 10 4
  right <- fixed 10 4
  spanW <- fixed 41 6
  spanGrid <- Grid.new 0 0
  Grid.attach spanGrid left 0 0 1 1
  Grid.attach spanGrid right 1 0 1 1
  Grid.attach spanGrid spanW 0 0 2 1
  SizeRequest spanMin spanNat <- widgetMeasure spanGrid Horizontal (-1)
  check "grid span size" (spanMin == 41 && spanNat == 41)
  widgetPlace spanGrid (Rect 0 0 41 6)
  al <- getAllocation left
  ar <- getAllocation right
  aspan <- getAllocation spanW
  check "grid span" (al == Rect 0 0 21 6 && ar == Rect 21 0 20 6 && aspan == Rect 0 0 41 6)

  small <- fixed 10 10
  large <- fixed 30 10
  setHExpand small True
  setHExpand large True
  homo <- Grid.new 0 0
  Grid.setColumnHomogeneous homo True
  Grid.attach homo small 0 0 1 1
  Grid.attach homo large 1 0 1 1
  SizeRequest _ homoNat <- widgetMeasure homo Horizontal (-1)
  check "grid homo" (homoNat == 60)
  widgetPlace homo (Rect 0 0 100 10)
  hs <- getAllocation small
  hl <- getAllocation large
  check "grid homo place" (hs == Rect 0 0 50 10 && hl == Rect 50 0 50 10)

  top <- fixed 10 10
  bot <- fixed 10 10
  setVExpand bot True
  rows <- Grid.new 0 0
  Grid.attach rows top 0 0 1 1
  Grid.attach rows bot 0 1 1 1
  widgetPlace rows (Rect 0 0 10 40)
  at <- getAllocation top
  ab <- getAllocation bot
  check "grid rows" (at == Rect 0 0 10 10 && ab == Rect 0 10 10 30)

  still <- fixed 10 10
  grow <- fixed 10 10
  setHExpand grow True
  spare <- Grid.new 0 0
  Grid.attach spare grow 0 0 1 1
  Grid.attach spare still 1 0 1 1
  widgetPlace spare (Rect 0 0 40 10)
  ag <- getAllocation grow
  ast <- getAllocation still
  check "grid spare" (ag == Rect 0 0 30 10 && ast == Rect 30 0 10 10)

  wrapped <- hfw
  setHExpand wrapped True
  wrapGrid <- Grid.new 0 0
  Grid.attach wrapGrid wrapped 0 0 1 1
  SizeRequest _ open <- widgetMeasure wrapGrid Vertical (-1)
  SizeRequest _ tight <- widgetMeasure wrapGrid Vertical 25
  check "grid hfw" (open == 7 && tight == 25)
  widgetPlace wrapGrid (Rect 0 0 25 80)
  awrap <- getAllocation wrapped
  check "grid hfw place" (awrap == Rect 0 0 25 25)

  padChild <- fixed 10 10
  padded <- Grid.new 0 0
  setStyle padded $ defaultStyle { stylePadding = Edges 2 3 4 5 }
  Grid.attach padded padChild 0 0 1 1
  SizeRequest padMin _ <- widgetMeasure padded Horizontal (-1)
  check "grid chrome" (padMin == 18)
  widgetPlace padded (Rect 0 0 20 20)
  ap <- getAllocation padChild
  check "grid chrome place" (ap == Rect 5 2 10 10)

  aligned <- fixed 10 10
  setHAlign aligned AlignEnd
  setHExpand aligned True
  alignGrid <- Grid.new 0 0
  Grid.attach alignGrid aligned 0 0 1 1
  widgetPlace alignGrid (Rect 0 0 40 10)
  aa <- getAllocation aligned
  check "grid align" (aa == Rect 30 0 10 10)

fixed :: Int -> Int -> IO Widget
fixed w h =
  newWidget
    ( \_ ->
        noopOps
          { opMeasure = \_ orient _ ->
              pure $
                if orient == Horizontal
                  then SizeRequest w w
                  else SizeRequest h h
          }
    )
    defaultStyle

hfw :: IO Widget
hfw =
  newWidget
    ( \_ ->
        noopOps
          { opMeasure = \_ orient forSize ->
              pure $
                if orient == Horizontal
                  then SizeRequest 10 10
                  else
                    let v = if forSize < 0 then 7 else forSize
                    in SizeRequest v v
          }
    )
    defaultStyle

check :: String -> Bool -> IO ()
check name ok = unless ok $ do
  putStrLn ("FAIL " ++ name)
  exitFailure
