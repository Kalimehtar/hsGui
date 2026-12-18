{-# LANGUAGE NoOverloadedStrings #-}
-- Just enough of the D-Bus type system for the desktop file chooser.
module GUI.Backend.DBus
  ( DValue (..)
  , InMsg (..)
  , encodeCall
  , decodeMessage
  ) where

import Data.Bits
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Word

data DValue
  = DVUInt !Word32
  | DVString !B.ByteString
  | DVPath !B.ByteString
  | DVBytes !B.ByteString
  | DVArray !String ![DValue]
  | DVStruct ![DValue]
  | DVDict ![(B.ByteString, DValue)]
  | DVVariant !String !DValue
  deriving (Eq, Show)

data InMsg = InMsg
  { inType :: !Word8
  , inSerial :: !Word32
  , inReply :: !(Maybe Word32)
  , inPath :: !B.ByteString
  , inIface :: !B.ByteString
  , inMember :: !B.ByteString
  , inError :: !B.ByteString
  , inBody :: ![DValue]
  } deriving (Eq, Show)

encodeCall
  :: Word32
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> [DValue]
  -> B.ByteString
encodeCall serial path dest iface member body =
  let fields b0 =
        let b1 = case body of
              [] -> b0
              _ -> putField 8 "g" (DVString (BC.pack (concatMap sigOf body))) b0
            b2 = putField 3 "s" (DVString member) b1
            b3 = putField 2 "s" (DVString iface) b2
            b4 = putField 6 "s" (DVString dest) b3
        in putField 1 "o" (DVPath path) b4
      buf0 = B.replicate 12 0
      buf1 = putArray 8 fields (Buf buf0)
      bodyStart = pad (bufLen buf1) 8
      buf2 = padTo buf1 8
      buf3 = foldl putValue buf2 body
      bodyLen = bufLen buf3 - bodyStart
      raw = bufBytes buf3
      raw1 = poke32 raw 4 (fromIntegral bodyLen)
      raw2 = poke32 raw1 8 serial
      raw3 = poke8 raw2 0 0x6C
      raw4 = poke8 raw3 1 1
  in poke8 raw4 3 1

decodeMessage :: B.ByteString -> Either String InMsg
decodeMessage bs
  | B.length bs < 16 = Left "HsGUI: short D-Bus header"
  | B.index bs 0 /= 0x6C = Left "HsGUI: D-Bus message is not little-endian"
  | otherwise = do
      let typ = B.index bs 1
          serial = word32 bs 8
          fieldsLen = fromIntegral (word32 bs 12) :: Int
          dataAt = 16
          dataEnd = dataAt + fieldsLen
          headerEnd = pad dataEnd 8
          bodyLen = fromIntegral (word32 bs 4) :: Int
          total = headerEnd + bodyLen
      if fieldsLen < 0 || bodyLen < 0 || total > B.length bs
        then Left "HsGUI: D-Bus message is truncated"
        else do
          fields <- readFields bs dataAt dataEnd
          let sig = fieldSig fields
              bodyR = R bs headerEnd total
          (vals, r1) <- getValues sig bodyR
          if rAt r1 /= total
            then Left "HsGUI: D-Bus body was not consumed"
            else
              pure
                InMsg
                  { inType = typ
                  , inSerial = serial
                  , inReply = fieldReply fields
                  , inPath = fieldPath fields
                  , inIface = fieldIface fields
                  , inMember = fieldMember fields
                  , inError = fieldError fields
                  , inBody = vals
                  }

sigOf :: DValue -> String
sigOf DVUInt {} = "u"
sigOf DVString {} = "s"
sigOf DVPath {} = "o"
sigOf DVBytes {} = "ay"
sigOf (DVArray el _) = 'a' : el
sigOf (DVStruct xs) = '(' : concatMap sigOf xs ++ ")"
sigOf DVDict {} = "a{sv}"
sigOf (DVVariant sig _) = sig

data Buf = Buf !B.ByteString

bufBytes :: Buf -> B.ByteString
bufBytes (Buf b) = b

bufLen :: Buf -> Int
bufLen (Buf b) = B.length b

pad :: Int -> Int -> Int
pad n a =
  let m = n `mod` a
  in if m == 0 then n else n + (a - m)

padTo :: Buf -> Int -> Buf
padTo b a =
  let n = pad (bufLen b) a
  in Buf (bufBytes b <> B.replicate (n - bufLen b) 0)

append :: Buf -> B.ByteString -> Buf
append b x = Buf (bufBytes b <> x)

word32le :: Word32 -> B.ByteString
word32le w = B.pack
  [ fromIntegral w
  , fromIntegral (w `shiftR` 8)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 24)
  ]

poke8 :: B.ByteString -> Int -> Word8 -> B.ByteString
poke8 bs i w =
  let (a, rest) = B.splitAt i bs
  in a <> B.singleton w <> B.drop 1 rest

poke32 :: B.ByteString -> Int -> Word32 -> B.ByteString
poke32 bs i w =
  let (a, rest) = B.splitAt i bs
  in a <> word32le w <> B.drop 4 rest

putValue :: Buf -> DValue -> Buf
putValue b (DVUInt w) = append (padTo b 4) (word32le w)
putValue b (DVString s) = putRaw b s
putValue b (DVPath s) = putRaw b s
putValue b (DVBytes s) = putByteArray b s
putValue b (DVArray el xs) =
  putArray (alignOf el) (\c -> foldl putValue c xs) b
putValue b (DVStruct xs) = foldl putValue (padTo b 8) xs
putValue b (DVDict xs) =
  putArray 8 (\c -> foldl putEntry c xs) b
putValue b (DVVariant sig v) = putValue (putSig b sig) v

putRaw :: Buf -> B.ByteString -> Buf
putRaw b s =
  append (append (append (padTo b 4) (word32le (fromIntegral (B.length s)))) s) (B.singleton 0)

putByteArray :: Buf -> B.ByteString -> Buf
putByteArray b s = putArray 1 (\c -> append c s) b

putEntry :: Buf -> (B.ByteString, DValue) -> Buf
putEntry b (k, v) =
  let b1 = putRaw (padTo b 8) k
      b2 = putSig b1 (sigOf v)
  in putValue b2 v

putSig :: Buf -> String -> Buf
putSig b sig =
  let raw = BC.pack sig
  in append (append (append b (B.singleton (fromIntegral (B.length raw)))) raw) (B.singleton 0)

putField :: Word8 -> String -> DValue -> Buf -> Buf
putField code sig v b =
  let b1 = append (padTo b 8) (B.singleton code)
      b2 = putSig b1 sig
  in case (sig, v) of
       ("g", DVString s) -> putSig b2 (BC.unpack s)
       _ -> putValue b2 v

putArray :: Int -> (Buf -> Buf) -> Buf -> Buf
putArray align fill b0 =
  let b1 = padTo b0 4
      at = bufLen b1
      b2 = append b1 (word32le 0)
      b3 = padTo b2 align
      start = bufLen b3
      b4 = fill b3
      len = bufLen b4 - start
  in Buf (poke32 (bufBytes b4) at (fromIntegral len))

alignOf :: String -> Int
alignOf ('a' : _) = 4
alignOf ('(' : _) = 8
alignOf ('{' : _) = 8
alignOf ('y' : _) = 1
alignOf ('g' : _) = 1
alignOf ('v' : _) = 1
alignOf _ = 4

data Field
  = FPath !B.ByteString
  | FIface !B.ByteString
  | FMember !B.ByteString
  | FError !B.ByteString
  | FReply !Word32
  | FSig !String
  | FSkip

fieldPath :: [Field] -> B.ByteString
fieldPath fs = headDef B.empty [p | FPath p <- fs]

fieldIface :: [Field] -> B.ByteString
fieldIface fs = headDef B.empty [p | FIface p <- fs]

fieldMember :: [Field] -> B.ByteString
fieldMember fs = headDef B.empty [p | FMember p <- fs]

fieldError :: [Field] -> B.ByteString
fieldError fs = headDef B.empty [p | FError p <- fs]

fieldReply :: [Field] -> Maybe Word32
fieldReply fs = case [n | FReply n <- fs] of
  n : _ -> Just n
  [] -> Nothing

fieldSig :: [Field] -> String
fieldSig fs = headDef "" [s | FSig s <- fs]

headDef :: a -> [a] -> a
headDef d [] = d
headDef _ (x : _) = x

data R = R !B.ByteString !Int !Int

rAt :: R -> Int
rAt (R _ i _) = i

rEnd :: R -> Int
rEnd (R _ _ e) = e

alignR :: R -> Int -> Either String R
alignR (R bs i e) a
  | i > e = Left "HsGUI: D-Bus alignment ran past the end"
  | otherwise =
      let i' = pad i a
      in if i' > e then Left "HsGUI: D-Bus alignment ran past the end" else pure (R bs i' e)

byteR :: R -> Either String (Word8, R)
byteR (R bs i e)
  | i >= e = Left "HsGUI: truncated D-Bus value"
  | otherwise = pure (B.index bs i, R bs (i + 1) e)

wordR :: R -> Either String (Word32, R)
wordR r = do
  R bs i e <- alignR r 4
  if i + 4 > e
    then Left "HsGUI: truncated D-Bus word"
    else pure (word32 bs i, R bs (i + 4) e)

word32 :: B.ByteString -> Int -> Word32
word32 bs i =
  fromIntegral (B.index bs i)
    .|. (fromIntegral (B.index bs (i + 1)) `shiftL` 8)
    .|. (fromIntegral (B.index bs (i + 2)) `shiftL` 16)
    .|. (fromIntegral (B.index bs (i + 3)) `shiftL` 24)

takeR :: R -> Int -> Either String (B.ByteString, R)
takeR (R bs i e) n
  | n < 0 || i + n > e = Left "HsGUI: truncated D-Bus bytes"
  | otherwise = pure (B.take n (B.drop i bs), R bs (i + n) e)

readFields :: B.ByteString -> Int -> Int -> Either String [Field]
readFields bs start end = go (R bs start end)
  where
    go r
      | rAt r >= rEnd r = pure []
      | otherwise = do
          r1 <- alignR r 8
          if rAt r1 >= rEnd r
            then pure []
            else do
              (code, r2) <- byteR r1
              (sig, r3) <- getSig r2
              (v, rest, r4) <- getValue sig r3
              if rest /= ""
                then Left "HsGUI: D-Bus header variant was not consumed"
                else pure ()
              f <- fieldOf code v
              fs <- go r4
              pure (f : fs)

fieldOf :: Word8 -> DValue -> Either String Field
fieldOf 1 (DVPath p) = pure (FPath p)
fieldOf 2 (DVString s) = pure (FIface s)
fieldOf 3 (DVString s) = pure (FMember s)
fieldOf 4 (DVString s) = pure (FError s)
fieldOf 5 (DVUInt n) = pure (FReply n)
fieldOf 8 (DVString s) = pure (FSig (BC.unpack s))
fieldOf _ _ = pure FSkip

getSig :: R -> Either String (String, R)
getSig r = do
  (n, r1) <- byteR r
  (raw, r2) <- takeR r1 (fromIntegral n)
  (_, r3) <- byteR r2
  pure (BC.unpack raw, r3)

getValues :: String -> R -> Either String ([DValue], R)
getValues "" r = pure ([], r)
getValues sig r = do
  (v, rest, r1) <- getValue sig r
  (vs, r2) <- getValues rest r1
  pure (v : vs, r2)

getValue :: String -> R -> Either String (DValue, String, R)
getValue sig r = do
  (one, rest) <- splitSig sig
  (v, r1) <- getOne one r
  pure (v, rest, r1)

getOne :: String -> R -> Either String (DValue, R)
getOne "u" r = do
  (n, r1) <- wordR r
  pure (DVUInt n, r1)
getOne "s" r = do
  (s, r1) <- rawString r
  pure (DVString s, r1)
getOne "o" r = do
  (s, r1) <- rawString r
  pure (DVPath s, r1)
getOne "g" r = do
  (s, r1) <- getSig r
  pure (DVString (BC.pack s), r1)
getOne "y" r = do
  (w, r1) <- byteR r
  pure (DVBytes (B.singleton w), r1)
getOne "v" r = do
  (sig, r1) <- getSig r
  (v, rest, r2) <- getValue sig r1
  if rest /= ""
    then Left "HsGUI: D-Bus variant was not consumed"
    else pure (DVVariant sig v, r2)
getOne "ay" r = do
  (xs, r1) <- getArray "y" r
  pure (DVBytes (B.concat [w | DVBytes w <- xs]), r1)
getOne ('{' : el) r
  | not (null el) && last el == '}' = do
      (xs, r1) <- getStruct (init el) r
      pure (DVStruct xs, r1)
getOne ('a' : '{' : el) r
  | not (null el) && last el == '}' = do
      let inner = init el
      (xs, r1) <- getArray ('{' : inner ++ "}") r
      pairs <- mapM entry xs
      pure (DVDict pairs, r1)
getOne ('a' : el) r = do
  (xs, r1) <- getArray el r
  pure (DVArray el xs, r1)
getOne ('(' : el) r
  | not (null el) && last el == ')' = do
      (xs, r1) <- getStruct (init el) r
      pure (DVStruct xs, r1)
getOne other _ = Left ("HsGUI: unsupported D-Bus type " ++ other)

entry :: DValue -> Either String (B.ByteString, DValue)
entry (DVStruct [DVString k, DVVariant _ v]) = pure (k, v)
entry _ = Left "HsGUI: D-Bus dict entry is not a string and a variant"

rawString :: R -> Either String (B.ByteString, R)
rawString r = do
  (n, r1) <- wordR r
  (s, r2) <- takeR r1 (fromIntegral n)
  (_, r3) <- byteR r2
  pure (s, r3)

getArray :: String -> R -> Either String ([DValue], R)
getArray el r = do
  (n, r1) <- wordR r
  r2 <- alignR r1 (alignOf el)
  let end = rAt r2 + fromIntegral n
  if end > rEnd r2
    then Left "HsGUI: D-Bus array runs past its message"
    else do
      xs <- elements el (R (bytes r2) (rAt r2) end)
      pure (xs, R (bytes r2) end (rEnd r2))
  where
    bytes (R bs _ _) = bs

elements :: String -> R -> Either String [DValue]
elements el r
  | rAt r == rEnd r = pure []
  | rAt r > rEnd r = Left "HsGUI: D-Bus array overran its length"
  | otherwise = do
      (v, rest, r1) <- getValue el r
      if rest /= ""
        then Left "HsGUI: D-Bus array element was not consumed"
        else pure ()
      vs <- elements el r1
      pure (v : vs)

getStruct :: String -> R -> Either String ([DValue], R)
getStruct sig r = do
  r1 <- alignR r 8
  go sig r1
  where
    go "" r0 = pure ([], r0)
    go s r0 = do
      (v, rest, r2) <- getValue s r0
      (vs, r3) <- go rest r2
      pure (v : vs, r3)

splitSig :: String -> Either String (String, String)
splitSig ('a' : xs) = do
  (el, rest) <- splitSig xs
  pure ('a' : el, rest)
splitSig ('(' : xs) = do
  (inner, rest) <- untilClose ')' xs
  pure ('(' : inner ++ ")", rest)
splitSig ('{' : xs) = do
  (inner, rest) <- untilClose '}' xs
  pure ('{' : inner ++ "}", rest)
splitSig (c : xs)
  | c `elem` "sougyv" = pure ([c], xs)
  | otherwise = Left ("HsGUI: unsupported D-Bus type " ++ [c])
splitSig [] = Left "HsGUI: empty D-Bus signature"

untilClose :: Char -> String -> Either String (String, String)
untilClose end xs = go "" xs
  where
    go _ [] = Left "HsGUI: unclosed D-Bus signature"
    go acc (c : cs)
      | c == end && balanced acc = pure (acc, cs)
      | otherwise = go (acc ++ [c]) cs
    balanced s =
      count '(' s == count ')' s && count '{' s == count '}' s
    count ch = length . filter (== ch)
