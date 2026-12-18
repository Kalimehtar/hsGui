-- Wayland wire messages in host byte order.
-- wl_registry.bind is not a fixed-interface new_id: the message carries the
-- interface name and version as ordinary arguments. Callers pass them explicitly.
module GUI.Backend.Wayland.Wire
  ( OutArg (..)
  , ArgType (..)
  , WireVal (..)
  , encodeMsg
  , encodeBind
  , splitMessage
  , decodeArgs
  , readWord32
  ) where

import Data.Bits
import qualified Data.ByteString as B
import Data.Int
import Data.Word
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)

data OutArg
  = OInt !Int32
  | OUInt !Word32
  | OFixed !Double
  | OString !B.ByteString
  | OArray !B.ByteString

data ArgType
  = TInt
  | TUInt
  | TFixed
  | TString
  | TObject
  | TArray
  | TFd
  deriving (Eq, Show)

data WireVal
  = VInt !Int32
  | VUInt !Word32
  | VFixed !Double
  | VString !B.ByteString
  | VObject !Word32
  | VArray !B.ByteString
  | VFd !Int
  deriving (Eq, Show)

encodeMsg :: Word32 -> Word16 -> [OutArg] -> B.ByteString
encodeMsg obj opcode args =
  let body = B.concat (map encodeArg args)
      size = 8 + B.length body
      second =
        (fromIntegral size `shiftL` 16) .|. fromIntegral opcode :: Word32
  in word32 obj <> word32 second <> body

-- Registry bind: name, interface, version, new id. The new id is untyped,
-- so the interface string is on the wire (unlike a normal new_id).
encodeBind :: Word32 -> Word32 -> B.ByteString -> Word32 -> Word32 -> B.ByteString
encodeBind registry name iface version newId =
  encodeMsg registry 0
    [OUInt name, OString iface, OUInt version, OUInt newId]

encodeArg :: OutArg -> B.ByteString
encodeArg (OInt n) = word32 (fromIntegral n)
encodeArg (OUInt n) = word32 n
encodeArg (OFixed x) = word32 (fromIntegral (round (x * 256) :: Int32))
encodeArg (OString s) = packPadded (s <> B.singleton 0)
encodeArg (OArray s) = packPadded s

-- Length is the payload size. Padding to 4 bytes is not included in the length.
packPadded :: B.ByteString -> B.ByteString
packPadded raw =
  let len = B.length raw
      pad = (4 - len `mod` 4) `mod` 4
  in word32 (fromIntegral len) <> raw <> B.replicate pad 0

-- One complete message, or Nothing if more bytes are required.
-- Returns object id, opcode, body, and the unconsumed tail.
splitMessage :: B.ByteString -> Either String (Maybe (Word32, Word16, B.ByteString, B.ByteString))
splitMessage bs
  | B.length bs < 8 = Right Nothing
  | size < 8 || oddWord size = Left "wayland: corrupt message size"
  | B.length bs < size = Right Nothing
  | otherwise =
      Right (Just (obj, opcode, B.take (size - 8) (B.drop 8 bs), B.drop size bs))
  where
    obj = readWord32 bs 0
    second = readWord32 bs 4
    opcode = fromIntegral (second .&. 0xFFFF)
    size = fromIntegral (second `shiftR` 16)
    oddWord n = n `mod` 4 /= 0

decodeArgs :: [ArgType] -> [Int] -> B.ByteString -> Either String ([WireVal], [Int], B.ByteString)
decodeArgs types fds0 body = go types fds0 body []
  where
    go [] fds rest acc = Right (reverse acc, fds, rest)
    go (TFd : ts) fds rest acc = case fds of
      [] -> Left "wayland: missing file descriptor"
      f : fs -> go ts fs rest (VFd f : acc)
    go (t : ts) fds rest acc = do
      (v, rest') <- decodeOne t rest
      go ts fds rest' (v : acc)

decodeOne :: ArgType -> B.ByteString -> Either String (WireVal, B.ByteString)
decodeOne TInt bs = do
  w <- needWord bs
  pure (VInt (fromIntegral w), B.drop 4 bs)
decodeOne TUInt bs = do
  w <- needWord bs
  pure (VUInt w, B.drop 4 bs)
decodeOne TFixed bs = do
  w <- needWord bs
  let n = fromIntegral w :: Int32
  pure (VFixed (fromIntegral n / 256), B.drop 4 bs)
decodeOne TObject bs = do
  w <- needWord bs
  pure (VObject w, B.drop 4 bs)
decodeOne TString bs = do
  (bytes, rest) <- takePadded bs
  pure (VString (B.takeWhile (/= 0) bytes), rest)
decodeOne TArray bs = do
  (bytes, rest) <- takePadded bs
  pure (VArray bytes, rest)
decodeOne TFd _ = Left "wayland: fd is not an inline argument"

takePadded :: B.ByteString -> Either String (B.ByteString, B.ByteString)
takePadded bs = do
  lenW <- needWord bs
  let len = fromIntegral lenW :: Int
      pad = (4 - len `mod` 4) `mod` 4
      total = 4 + len + pad
  if len < 0 || B.length bs < total
    then Left "wayland: truncated array"
    else pure (B.take len (B.drop 4 bs), B.drop total bs)

needWord :: B.ByteString -> Either String Word32
needWord bs
  | B.length bs < 4 = Left "wayland: truncated argument"
  | otherwise = Right (readWord32 bs 0)

word32 :: Word32 -> B.ByteString
word32 w =
  let b0 = fromIntegral (w .&. 0xFF)
      b1 = fromIntegral ((w `shiftR` 8) .&. 0xFF)
      b2 = fromIntegral ((w `shiftR` 16) .&. 0xFF)
      b3 = fromIntegral ((w `shiftR` 24) .&. 0xFF)
      bytes = case targetByteOrder of
        LittleEndian -> [b0, b1, b2, b3]
        BigEndian -> [b3, b2, b1, b0]
  in B.pack bytes

readWord32 :: B.ByteString -> Int -> Word32
readWord32 bs i =
  let b n = fromIntegral (B.index bs (i + n)) :: Word32
  in case targetByteOrder of
       LittleEndian -> b 0 .|. b 1 `shiftL` 8 .|. b 2 `shiftL` 16 .|. b 3 `shiftL` 24
       BigEndian -> b 3 .|. b 2 `shiftL` 8 .|. b 1 `shiftL` 16 .|. b 0 `shiftL` 24
