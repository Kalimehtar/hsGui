-- PNG (8-bit RGB or RGBA, non-interlaced) and scaling a BGRA buffer down by an integer.
-- Inflate is local: the toolkit does not link zlib.
module GUI.Image
  ( decodePng
  , encodePng
  , logicalImage
  ) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (when)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Array.Unboxed (UArray, elems)
import Data.Array.Unsafe (unsafeFreeze)
import qualified Data.ByteString as B
import Data.Bits
import Data.Word (Word8, Word32)
import System.IO.Unsafe (unsafePerformIO)

-- Width, height and tightly packed top-down BGRA.
decodePng :: B.ByteString -> Maybe (Int, Int, B.ByteString)
decodePng bs = unsafePerformIO $ do
  r <- try $ do
    m <- decodeIO bs
    case m of
      Nothing -> pure Nothing
      Just (w, h, px) -> do
        _ <- evaluate (B.length px)
        pure (Just (w, h, px))
  case r of
    Left (_ :: SomeException) -> pure Nothing
    Right v -> pure v

-- One sample from each scale-by-scale block. Scale 1 returns the same buffer.
logicalImage :: Int -> Int -> Int -> B.ByteString -> Maybe (Int, Int, B.ByteString)
logicalImage scale pw ph px
  | pw < 1 || ph < 1 || B.length px < bytes = Nothing
  | s <= 1 = Just (pw, ph, B.take bytes px)
  | lw < 1 || lh < 1 = Nothing
  | otherwise = Just (lw, lh, sampled)
  where
    s = max 1 scale
    bytes = pw * ph * 4
    lw = pw `div` s
    lh = ph `div` s
    sampled = B.pack
      [ B.index px (((y * s) * pw + x * s) * 4 + k)
      | y <- [0 .. lh - 1]
      , x <- [0 .. lw - 1]
      , k <- [0 .. 3]
      ]

decodeIO :: B.ByteString -> IO (Maybe (Int, Int, B.ByteString))
decodeIO bs
  | B.take 8 bs /= pngSig = pure Nothing
  | otherwise = case readChunks (B.drop 8 bs) of
      Nothing -> pure Nothing
      Just (w, h, depth, color, interlace, idat)
        | depth /= 8 || interlace /= 0 -> pure Nothing
        | color /= 2 && color /= 6 -> pure Nothing
        | w < 1 || h < 1 || w > 8192 || h > 8192 -> pure Nothing
        | otherwise ->
            let ch = if color == 2 then 3 else 4
                stride = 1 + w * ch
                rawLen = h * stride
            in if rawLen < stride || rawLen > 128 * 1024 * 1024
                 then pure Nothing
                 else case inflate rawLen idat of
                   Nothing -> pure Nothing
                   Just raw -> unfilter w h ch raw

pngSig :: B.ByteString
pngSig = B.pack [137, 80, 78, 71, 13, 10, 26, 10]

-- RGBA PNG with stored deflate blocks, which the local inflater accepts.
encodePng :: Int -> Int -> B.ByteString -> B.ByteString
encodePng w h px
  | w < 1 || h < 1 || B.length px < w * h * 4 = B.empty
  | otherwise =
      let rows = B.concat [row y | y <- [0 .. h - 1]]
          ihdr = be32 w <> be32 h <> B.pack [8, 6, 0, 0, 0]
      in pngSig
           <> chunk (B.pack [73, 72, 68, 82]) ihdr
           <> chunk (B.pack [73, 68, 65, 84]) (zlibStored rows)
           <> chunk (B.pack [73, 69, 78, 68]) B.empty
  where
    row y = B.cons 0 (B.concat [sample x y | x <- [0 .. w - 1]])
    sample x y =
      let i = (y * w + x) * 4
      in B.pack
           [ B.index px (i + 2)
           , B.index px (i + 1)
           , B.index px i
           , B.index px (i + 3)
           ]

chunk :: B.ByteString -> B.ByteString -> B.ByteString
chunk kind dat =
  be32 (B.length dat) <> kind <> dat <> be32 (crc32 (kind <> dat))

zlibStored :: B.ByteString -> B.ByteString
zlibStored raw = B.pack [0x78, 0x01] <> storedBlocks raw <> be32 (adlerBs raw)

storedBlocks :: B.ByteString -> B.ByteString
storedBlocks bs
  | B.null bs = storedBlock True B.empty
  | B.length bs <= 65535 = storedBlock True bs
  | otherwise =
      let (a, rest) = B.splitAt 65535 bs
      in storedBlock False a <> storedBlocks rest

storedBlock :: Bool -> B.ByteString -> B.ByteString
storedBlock final dat =
  let n = B.length dat
  in B.singleton (if final then 1 else 0)
       <> le16 n
       <> le16 (n `xor` 0xFFFF)
       <> dat

adlerBs :: B.ByteString -> Int
adlerBs = done . B.foldl' step (1, 0)
  where
    step (a, b) byte =
      let a' = (a + fromIntegral byte) `mod` 65521
          b' = (b + a') `mod` 65521
      in (a', b')
    done (a, b) = (b `shiftL` 16) .|. a

be32 :: Int -> B.ByteString
be32 n = B.pack
  [ fromIntegral (n `shiftR` 24)
  , fromIntegral (n `shiftR` 16)
  , fromIntegral (n `shiftR` 8)
  , fromIntegral n
  ]

le16 :: Int -> B.ByteString
le16 n = B.pack [fromIntegral n, fromIntegral (n `shiftR` 8)]

readChunks :: B.ByteString -> Maybe (Int, Int, Int, Int, Int, B.ByteString)
readChunks = go Nothing [] False
  where
    go ihdr idat ended rest
      | ended = do
          hdr <- ihdr
          pure (hdr (B.concat (reverse idat)))
      | B.length rest < 12 = Nothing
      | otherwise =
          let len = wordBE rest 0
              kind = B.take 4 (B.drop 4 rest)
              total = 12 + len
          in if len < 0 || total < 12 || B.length rest < total
               then Nothing
               else if crc32 (B.take (4 + len) (B.drop 4 rest)) /= wordBE rest (8 + len)
               then Nothing
               else
                 let dat = B.take len (B.drop 8 rest)
                     next = B.drop total rest
                 in case kind of
                      _ | kind == B.pack [73, 72, 68, 82] ->
                          case ihdr of
                            Just _ -> Nothing
                            Nothing
                              | len < 13 -> Nothing
                              | otherwise -> go (Just (header dat)) idat False next
                      _ | kind == B.pack [73, 68, 65, 84] ->
                          go ihdr (dat : idat) False next
                      _ | kind == B.pack [73, 69, 78, 68] ->
                          go ihdr idat True next
                      _ | critical kind -> Nothing
                      _ -> go ihdr idat False next
    header dat idat =
      ( wordBE dat 0
      , wordBE dat 4
      , fromIntegral (B.index dat 8)
      , fromIntegral (B.index dat 9)
      , fromIntegral (B.index dat 12)
      , idat
      )
    critical k = not (B.null k) && B.index k 0 < 97

wordBE :: B.ByteString -> Int -> Int
wordBE bs i =
  let b n = fromIntegral (B.index bs (i + n)) :: Int
  in (b 0 `shiftL` 24) .|. (b 1 `shiftL` 16) .|. (b 2 `shiftL` 8) .|. b 3

crc32 :: B.ByteString -> Int
crc32 bs = fromIntegral (complement (B.foldl' step 0xFFFFFFFF bs) :: Word32)
  where
    step crc b =
      let i = fromIntegral ((crc `xor` fromIntegral b) .&. 0xFF) :: Int
      in (crcTable !! i) `xor` (crc `shiftR` 8)

crcTable :: [Word32]
crcTable = map entry [0 .. 255 :: Int]
  where
    entry n = go 8 (fromIntegral n)
    go :: Int -> Word32 -> Word32
    go 0 c = c
    go k c
      | c .&. 1 /= 0 = go (k - 1) ((c `shiftR` 1) `xor` 0xEDB88320)
      | otherwise = go (k - 1) (c `shiftR` 1)

unfilter :: Int -> Int -> Int -> B.ByteString -> IO (Maybe (Int, Int, B.ByteString))
unfilter w h ch raw
  | B.length raw < h * stride = pure Nothing
  | otherwise = do
      recon <- newArray (0, h * w * ch - 1) (0 :: Word8) :: IO (IOUArray Int Word8)
      mapM_ (\y -> mapM_ (pixel recon y) [0 .. w * ch - 1]) [0 .. h - 1]
      bgra <- newArray (0, w * h * 4 - 1) (0 :: Word8) :: IO (IOUArray Int Word8)
      mapM_ (channel recon bgra) [0 .. w * h - 1]
      bytes <- freezeBytes bgra
      pure (Just (w, h, bytes))
  where
    stride = 1 + w * ch
    pixel recon y i = do
      let f = B.index raw (y * stride)
          x = fromIntegral (B.index raw (y * stride + 1 + i)) :: Int
      a <- earlier recon y (i - ch)
      b <- earlier recon (y - 1) i
      c <- earlier recon (y - 1) (i - ch)
      let v = case f of
            0 -> x
            1 -> x + a
            2 -> x + b
            3 -> x + ((a + b) `div` 2)
            4 -> x + paeth a b c
            _ -> -1
      when (v < 0) $ fail "HsGUI: bad png filter"
      writeArray recon (y * w * ch + i) (fromIntegral (v .&. 255))
    earlier recon yy ii
      | yy < 0 || ii < 0 = pure 0
      | otherwise = do
          w8 <- readArray recon (yy * w * ch + ii)
          pure (fromIntegral w8 :: Int)
    channel recon bgra i = do
      let s = i * ch
          o = i * 4
      r <- readArray recon s
      g <- readArray recon (s + 1)
      b <- readArray recon (s + 2)
      a <- if ch == 4 then readArray recon (s + 3) else pure 255
      writeArray bgra o b
      writeArray bgra (o + 1) g
      writeArray bgra (o + 2) r
      writeArray bgra (o + 3) a

freezeBytes :: IOUArray Int Word8 -> IO B.ByteString
freezeBytes a = do
  frozen <- unsafeFreeze a :: IO (UArray Int Word8)
  pure (B.pack (elems frozen))

paeth :: Int -> Int -> Int -> Int
paeth a b c =
  let p = a + b - c
      pa = abs (p - a)
      pb = abs (p - b)
      pc = abs (p - c)
  in if pa <= pb && pa <= pc then a else if pb <= pc then b else c

-- zlib wrapper around a deflate stream. `n` is the exact inflated size.
inflate :: Int -> B.ByteString -> Maybe B.ByteString
inflate n zs
  | n < 0 || B.length zs < 6 = Nothing
  | otherwise = unsafePerformIO $ do
      r <- try (inflateIO n zs)
      case r of
        Left (_ :: SomeException) -> pure Nothing
        Right bs -> pure (Just bs)

inflateIO :: Int -> B.ByteString -> IO B.ByteString
inflateIO n zs = do
  let cmf = fromIntegral (B.index zs 0) :: Int
      flg = fromIntegral (B.index zs 1) :: Int
  when ((cmf * 256 + flg) `mod` 31 /= 0) $ fail "HsGUI: bad zlib header"
  when (cmf .&. 0x0F /= 8 || flg .&. 0x20 /= 0) $ fail "HsGUI: unsupported zlib"
  when (n < 1) $ fail "HsGUI: empty inflate"
  out <- newArray (0, n - 1) (0 :: Word8) :: IO (IOUArray Int Word8)
  _ <- inflateBlocks (B.drop 2 zs) out n
  let adlerOff = B.length zs - 4
  when (adlerOff < 2) $ fail "HsGUI: short zlib"
  got <- pure (wordBE zs adlerOff)
  expect <- adler32 out n
  when (got /= expect) $ fail "HsGUI: bad zlib checksum"
  freezeBytes out

adler32 :: IOUArray Int Word8 -> Int -> IO Int
adler32 buf n = go 0 (1 :: Word32) 0
  where
    go :: Int -> Word32 -> Word32 -> IO Int
    go i a b
      | i >= n = pure (fromIntegral ((b `shiftL` 16) .|. a))
      | otherwise = do
          w <- readArray buf i
          let a' = (a + fromIntegral w) `mod` 65521
              b' = (b + a') `mod` 65521
          go (i + 1) a' b'

data BitBuf = BitBuf
  { bIn :: !B.ByteString
  , bAt :: !Int
  , bBuf :: !Word32
  , bN :: !Int
  }

inflateBlocks :: B.ByteString -> IOUArray Int Word8 -> Int -> IO Int
inflateBlocks input out n = go (BitBuf input 0 0 0) 0 False
  where
    go _ _ True = pure n
    go s pos False = do
      (final, s1) <- need (oneBit s)
      (typ, s2) <- need (takeBitBuf 2 s1)
      case typ of
        0 -> do
          (s3, pos') <- stored s2 out pos n
          go s3 pos' (final == 1)
        1 -> do
          (s3, pos') <- coded fixedLit fixedDist s2 out pos n
          go s3 pos' (final == 1)
        2 -> do
          (s3, lit, dist) <- dynamic s2
          (s4, pos') <- coded lit dist s3 out pos n
          go s4 pos' (final == 1)
        _ -> fail "HsGUI: bad deflate block"

stored :: BitBuf -> IOUArray Int Word8 -> Int -> Int -> IO (BitBuf, Int)
stored s out pos n = do
  (len, s1) <- need (takeU16 (align s))
  (nlen, s2) <- need (takeU16 s1)
  when (len /= (nlen `xor` 0xFFFF)) $ fail "HsGUI: bad stored length"
  when (pos + len > n) $ fail "HsGUI: inflate overflow"
  let raw = bIn s2
      at = bAt s2
  when (at + len > B.length raw) $ fail "HsGUI: truncated stored block"
  mapM_ (\i -> writeArray out (pos + i) (B.index raw (at + i))) [0 .. len - 1]
  pure (s2 { bAt = at + len }, pos + len)

coded :: Tree -> Tree -> BitBuf -> IOUArray Int Word8 -> Int -> Int -> IO (BitBuf, Int)
coded lit dist s0 out pos0 n = go s0 pos0
  where
    go s pos = do
      (sym, s1) <- need (decodeTree lit s)
      if sym < 256
        then do
          when (pos >= n) $ fail "HsGUI: inflate overflow"
          writeArray out pos (fromIntegral sym)
          go s1 (pos + 1)
        else if sym == 256
          then pure (s1, pos)
          else do
            let (base, extra) = lenExtra sym
            when (extra > 15) $ fail "HsGUI: bad length code"
            (more, s2) <- need (takeBitBuf extra s1)
            (dsym, s3) <- need (decodeTree dist s2)
            let (db, dx) = distExtra dsym
                llen = base + more
            when (dx > 15 || llen <= 0) $ fail "HsGUI: bad distance code"
            (dmore, s4) <- need (takeBitBuf dx s3)
            let distN = db + dmore
            when (distN <= 0 || distN > pos) $ fail "HsGUI: bad distance"
            copy out pos distN llen n
            go s4 (pos + llen)

copy :: IOUArray Int Word8 -> Int -> Int -> Int -> Int -> IO ()
copy out pos dist len n = go 0
  where
    go :: Int -> IO ()
    go i
      | i >= len = pure ()
      | pos + i >= n = fail "HsGUI: inflate overflow"
      | otherwise = do
          w <- readArray out (pos + i - dist)
          writeArray out (pos + i) w
          go (i + 1)

dynamic :: BitBuf -> IO (BitBuf, Tree, Tree)
dynamic s0 = do
  (hlit, s1) <- need (takeBitBuf 5 s0)
  (hdist, s2) <- need (takeBitBuf 5 s1)
  (hclen, s3) <- need (takeBitBuf 4 s2)
  (lens, s4) <- codeLens (hclen + 4) s3
  clTree <- need (buildTree lens)
  (allLens, s5) <- symLens (hlit + 257 + hdist + 1) clTree s4
  let (litL, distL) = splitAt (hlit + 257) allLens
  lit <- need (buildTree litL)
  dist <- need (buildTree distL)
  pure (s5, lit, dist)

codeLens :: Int -> BitBuf -> IO ([Int], BitBuf)
codeLens n s0 = go n 0 s0 (replicate 19 0)
  where
    order = [16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15]
    go 0 _ s acc = pure (acc, s)
    go k i s acc = do
      (l, s1) <- need (takeBitBuf 3 s)
      go (k - 1) (i + 1) s1 (replaceAt (order !! i) l acc)
    replaceAt i v xs = take i xs ++ [v] ++ drop (i + 1) xs

symLens :: Int -> Tree -> BitBuf -> IO ([Int], BitBuf)
symLens n tree s0 = go 0 s0 []
  where
    go i s acc
      | i >= n = pure (reverse acc, s)
      | otherwise = do
          (sym, s1) <- need (decodeTree tree s)
          case sym of
            _
              | sym < 16 -> go (i + 1) s1 (sym : acc)
            16 -> case acc of
              [] -> fail "HsGUI: repeat with no length"
              v : _ -> do
                (extra, s2) <- need (takeBitBuf 2 s1)
                let m = 3 + extra
                go (i + m) s2 (replicate m v ++ acc)
            17 -> do
              (extra, s2) <- need (takeBitBuf 3 s1)
              let m = 3 + extra
              go (i + m) s2 (replicate m 0 ++ acc)
            18 -> do
              (extra, s2) <- need (takeBitBuf 7 s1)
              let m = 11 + extra
              go (i + m) s2 (replicate m 0 ++ acc)
            _ -> fail "HsGUI: bad code length"

data Tree = Leaf !Int | Branch !Tree !Tree | Empty

fixedLit :: Tree
fixedLit = must (buildTree (replicate 144 8 ++ replicate 112 9 ++ replicate 24 7 ++ replicate 8 8))

fixedDist :: Tree
fixedDist = must (buildTree (replicate 32 5))

must :: Either String a -> a
must (Right a) = a
must (Left e) = error e

buildTree :: [Int] -> Either String Tree
buildTree lengths =
  let counted = count lengths
      assigned = assign counted lengths
  in foldl insert (Right Empty) assigned
  where
    insert (Left e) _ = Left e
    insert (Right t) (sym, len, code)
      | len == 0 = Right t
      | otherwise = grow t code len sym

count :: [Int] -> [Int]
count ls = map (\n -> length (filter (== n) ls)) [0 .. 15]

assign :: [Int] -> [Int] -> [(Int, Int, Int)]
assign bl ls = zip3 [0 ..] ls (codes next ls)
  where
    next = scan 1 0
    scan nbits code
      | nbits > 15 = []
      | otherwise =
          let c = (code + (bl !! (nbits - 1))) `shiftL` 1
          in c : scan (nbits + 1) c
    codes _ [] = []
    codes ns (0 : rest) = 0 : codes ns rest
    codes ns (len : rest) =
      let c = ns !! (len - 1)
          ns' = take (len - 1) ns ++ [c + 1] ++ drop len ns
      in c : codes ns' rest

grow :: Tree -> Int -> Int -> Int -> Either String Tree
grow t code len sym = go t len
  where
    go Empty 1
      | codeBit 1 == 0 = Right (Branch (Leaf sym) Empty)
      | otherwise = Right (Branch Empty (Leaf sym))
    go Empty n
      | codeBit n == 0 = do
          l <- go Empty (n - 1)
          pure (Branch l Empty)
      | otherwise = do
          r <- go Empty (n - 1)
          pure (Branch Empty r)
    go (Branch l r) 1
      | codeBit 1 == 0 = case l of
          Empty -> Right (Branch (Leaf sym) r)
          _ -> Left "HsGUI: huffman conflict"
      | otherwise = case r of
          Empty -> Right (Branch l (Leaf sym))
          _ -> Left "HsGUI: huffman conflict"
    go (Branch l r) n
      | codeBit n == 0 = do
          l' <- go l (n - 1)
          pure (Branch l' r)
      | otherwise = do
          r' <- go r (n - 1)
          pure (Branch l r')
    go (Leaf _) _ = Left "HsGUI: huffman conflict"
    codeBit n = (code `shiftR` (n - 1)) .&. 1

decodeTree :: Tree -> BitBuf -> Either String (Int, BitBuf)
decodeTree t s = go t s
  where
    go (Leaf sym) s' = Right (sym, s')
    go (Branch l r) s' = do
      (b, s2) <- oneBit s'
      if b == 0 then go l s2 else go r s2
    go Empty _ = Left "HsGUI: bad huffman"

lenExtra :: Int -> (Int, Int)
lenExtra sym =
  let i = sym - 257
      bases =
        [ 3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31
        , 35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258
        ]
      extras =
        [ 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2
        , 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0
        ]
  in if i < 0 || i >= length bases then (0, 99) else (bases !! i, extras !! i)

distExtra :: Int -> (Int, Int)
distExtra sym =
  let bases =
        [ 1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193
        , 257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145
        , 8193, 12289, 16385, 24577
        ]
      extras =
        [ 0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6
        , 7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13
        ]
  in if sym < 0 || sym >= length bases
       then (0, 99)
       else (bases !! sym, extras !! sym)

oneBit :: BitBuf -> Either String (Int, BitBuf)
oneBit s
  | bN s > 0 = Right (fromIntegral (bBuf s .&. 1), s { bBuf = bBuf s `shiftR` 1, bN = bN s - 1 })
  | bAt s >= B.length (bIn s) = Left "HsGUI: truncated deflate"
  | otherwise =
      let w = fromIntegral (B.index (bIn s) (bAt s))
      in oneBit (s { bAt = bAt s + 1, bBuf = w, bN = 8 })

takeBitBuf :: Int -> BitBuf -> Either String (Int, BitBuf)
takeBitBuf n s0 = go n 0 0 s0
  where
    go 0 acc _ s = Right (acc, s)
    go k acc sh s = do
      (b, s1) <- oneBit s
      go (k - 1) (acc .|. (b `shiftL` sh)) (sh + 1) s1

align :: BitBuf -> BitBuf
align s = s { bBuf = 0, bN = 0 }

takeU16 :: BitBuf -> Either String (Int, BitBuf)
takeU16 s = do
  (a, s1) <- takeByte s
  (b, s2) <- takeByte s1
  pure (a .|. (b `shiftL` 8), s2)

takeByte :: BitBuf -> Either String (Int, BitBuf)
takeByte s
  | bAt s >= B.length (bIn s) = Left "HsGUI: truncated deflate"
  | otherwise = Right (fromIntegral (B.index (bIn s) (bAt s)), s { bAt = bAt s + 1 })

need :: Either String a -> IO a
need (Right a) = pure a
need (Left e) = fail e
