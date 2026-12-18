{-# LANGUAGE NoOverloadedStrings #-}
-- X11 connection, requests and events. libc sockets only; libX11 is not used.
module GUI.Backend.X11.Proto
  ( XConn
  , XEvent (..)
  , Keysyms
  , connectX
  , xFd
  , xRoot
  , xScale
  , stdEventMask
  , internAtom
  , createSimpleWindow
  , mapWindow
  , xDestroyWindow
  , configureSize
  , raiseWindow
  , setInputFocus
  , changeProp8
  , changeProp32
  , getProperty
  , setSelectionOwner
  , convertSelection
  , sendSelectionNotify
  , sendClientMessage
  , readKeysyms
  , keysymOf
  , putImageBGRA
  , takeOne
  , ingest
  , pushEvents
  ) where

import Control.Exception (IOException, catch, onException)
import Control.Monad (replicateM, unless, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BI
import Data.Bits
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Word
import Foreign.C.Types (CInt)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GUI.Backend.Wayland.Socket
  ( closeFd
  , connectUnixAbstract
  , connectUnixPath
  , readExact
  , readSome
  , writeAll
  )
import System.Directory (getHomeDirectory)
import System.Environment (lookupEnv)

data XConn = XConn
  { xcFd :: !CInt
  , xcBuf :: !(IORef B.ByteString)
  , xcPending :: !(IORef [XEvent])
  , xcSeq :: !(IORef Word16)
  , xcBase :: !Word32
  , xcMask :: !Word32
  , xcNext :: !(IORef Word32)
  , xcMaxReq :: !(IORef Int)
  , xcBig :: !(IORef Bool)
  , xcRoot :: !Word32
  , xcVisual :: !Word32
  , xcColormap :: !Word32
  , xcWhite :: !Word32
  , xcDepth :: !Int
  , xcBpp :: !Int
  , xcPad :: !Int
  , xcLsb :: !Bool
  , xcRedS :: !Int
  , xcGreenS :: !Int
  , xcBlueS :: !Int
  , xcRedM :: !Word32
  , xcGreenM :: !Word32
  , xcBlueM :: !Word32
  , xcGc :: !Word32
  , xcScale :: !Int
  , xcMinKey :: !Int
  , xcMaxKey :: !Int
  , xcAtoms :: !(IORef (Map.Map String Word32))
  }

data XEvent
  = XKey !Bool !Int !Word32 !Int !Int !Int !Word32
  | XButton !Bool !Int !Word32 !Int !Int !Int !Int !Word32
  | XMotion !Int !Int !Int !Int !Word32
  | XLeave !Word32
  | XFocus !Bool !Word32
  | XExpose !Word32 !Int
  | XConfigure !Word32 !Int !Int
  | XDestroy !Word32
  | XClient !Word32 !Word32 !Word32 !Word32 !Word32 !Word32 !Word32
  | XSelRequest !Word32 !Word32 !Word32 !Word32 !Word32 !Word32
  | XSelNotify !Word32 !Word32 !Word32 !Word32 !Word32
  | XSelClear !Word32 !Word32
  | XProperty !Word32 !Word32 !Bool
  | XMapping
  | XOther !Int

data Keysyms = Keysyms
  { ksMin :: !Int
  , ksMax :: !Int
  , ksPer :: !Int
  , ksData :: !B.ByteString
  }

-- Key, button, motion, enter, leave, exposure, structure, focus, property.
stdEventMask :: Word32
stdEventMask = 0x0062807F

xFd :: XConn -> CInt
xFd = xcFd

xRoot :: XConn -> Word32
xRoot = xcRoot

xScale :: XConn -> Int
xScale = xcScale

connectX :: IO XConn
connectX = do
  raw <- lookupEnv "DISPLAY"
  let (host, dnum, screen) = parseDisplay (case raw of
        Just s | not (null s) -> s
        _ -> ":0")
  unless (localHost host) $
    fail "HsGUI: X display is not a local socket"
  let path = "/tmp/.X11-unix/X" ++ show dnum
  fd <- connectUnixPath path `catch` \(_ :: IOException) ->
    connectUnixAbstract path
  build fd dnum screen `onException` closeFd fd

localHost :: String -> Bool
localHost host =
  null host || host == "unix" || host == "localhost" || host == "127.0.0.1"

parseDisplay :: String -> (String, Int, Int)
parseDisplay s =
  let (host, rest0) = break (== ':') s
      rest = drop 1 rest0
      (dtext, rest1) = break (== '.') rest
      stext = drop 1 rest1
  in (host, readNat dtext, readNat stext)

readNat :: String -> Int
readNat t = case reads t of
  [(n, "")] | n >= 0 -> n
  _ -> 0

build :: CInt -> Int -> Int -> IO XConn
build fd dnum screen = do
  cookie <- loadCookie dnum
  let (name, dat) = case cookie of
        Just pair -> pair
        Nothing -> (B.empty, B.empty)
  writeAll fd (setupPrefix name dat)
  hdr <- readExact fd 8
  let kind = B.index hdr 0
      extra = fromIntegral (le16 hdr 6) * 4
  body <- if extra > 0 then readExact fd extra else pure B.empty
  case kind of
    1 -> pure ()
    0 -> fail ("HsGUI: X connection refused: " ++ reasonText body (B.index hdr 1))
    _ -> fail "HsGUI: X server rejected the connection"
  parsed <- parseSetup screen body
  buf <- newIORef B.empty
  pending <- newIORef []
  seqNo <- newIORef (1 :: Word16)
  next <- newIORef (0 :: Word32)
  maxReq <- newIORef (pMaxReq parsed)
  big <- newIORef False
  atoms <- newIORef predefined
  let conn = XConn
        { xcFd = fd
        , xcBuf = buf
        , xcPending = pending
        , xcSeq = seqNo
        , xcBase = pBase parsed
        , xcMask = pMask parsed
        , xcNext = next
        , xcMaxReq = maxReq
        , xcBig = big
        , xcRoot = pRoot parsed
        , xcVisual = pVisual parsed
        , xcColormap = pColormap parsed
        , xcWhite = pWhite parsed
        , xcDepth = pDepth parsed
        , xcBpp = pBpp parsed
        , xcPad = pPad parsed
        , xcLsb = pLsb parsed
        , xcRedS = pRedS parsed
        , xcGreenS = pGreenS parsed
        , xcBlueS = pBlueS parsed
        , xcRedM = pRedM parsed
        , xcGreenM = pGreenM parsed
        , xcBlueM = pBlueM parsed
        , xcGc = 0
        , xcScale = pScale parsed
        , xcMinKey = pMinKey parsed
        , xcMaxKey = pMaxKey parsed
        , xcAtoms = atoms
        }
  enableBig conn
  gid <- createGc conn
  pure conn { xcGc = gid }

predefined :: Map.Map String Word32
predefined = Map.fromList
  [ ("PRIMARY", 1)
  , ("ATOM", 4)
  , ("STRING", 31)
  , ("WINDOW", 33)
  , ("WM_NAME", 39)
  , ("WM_SIZE_HINTS", 41)
  , ("WM_CLASS", 67)
  , ("WM_TRANSIENT_FOR", 68)
  ]

reasonText :: B.ByteString -> Word8 -> String
reasonText body n = BC.unpack (B.take (fromIntegral n) body)

loadCookie :: Int -> IO (Maybe (B.ByteString, B.ByteString))
loadCookie dnum = do
  env <- lookupEnv "XAUTHORITY"
  path <- case env of
    Just p | not (null p) -> pure p
    _ -> do
      home <- getHomeDirectory
      pure (home ++ "/.Xauthority")
  mb <- (Just <$> B.readFile path) `catch` \(_ :: IOException) -> pure Nothing
  pure $ case mb of
    Nothing -> Nothing
    Just bs -> findCookie bs (BC.pack (show dnum))

findCookie :: B.ByteString -> B.ByteString -> Maybe (B.ByteString, B.ByteString)
findCookie bs want = go 0
  where
    go i
      | i + 4 > B.length bs = Nothing
      | otherwise =
          let alen = be16 (i + 2)
              j = i + 4 + alen
          in next j $ \nlen k ->
            next k $ \namelen m ->
              next m $ \dlen n ->
                let number = slice (j + 2) nlen
                    name = slice (k + 2) namelen
                    dat = slice (m + 2) dlen
                in if name == BC.pack "MIT-MAGIC-COOKIE-1" && number == want
                  then Just (name, dat)
                  else go n
    next off k
      | off + 2 > B.length bs = Nothing
      | otherwise =
          let n = be16 off
              after = off + 2 + n
          in if after > B.length bs then Nothing else k n after
    be16 off =
      (fromIntegral (B.index bs off) `shiftL` 8)
        .|. fromIntegral (B.index bs (off + 1))
    slice off n = B.take n (B.drop off bs)

setupPrefix :: B.ByteString -> B.ByteString -> B.ByteString
setupPrefix name dat =
  let nb = B.length name
      db = B.length dat
  in B.concat
    [ B.pack [0x6c, 0]
    , w16 11
    , w16 0
    , w16 (fromIntegral nb)
    , w16 (fromIntegral db)
    , w16 0
    , name <> B.replicate (pad4 nb) 0
    , dat <> B.replicate (pad4 db) 0
    ]

data Parsed = Parsed
  { pBase :: !Word32
  , pMask :: !Word32
  , pMaxReq :: !Int
  , pLsb :: !Bool
  , pMinKey :: !Int
  , pMaxKey :: !Int
  , pRoot :: !Word32
  , pVisual :: !Word32
  , pColormap :: !Word32
  , pWhite :: !Word32
  , pDepth :: !Int
  , pBpp :: !Int
  , pPad :: !Int
  , pRedS :: !Int
  , pGreenS :: !Int
  , pBlueS :: !Int
  , pRedM :: !Word32
  , pGreenM :: !Word32
  , pBlueM :: !Word32
  , pScale :: !Int
  }

parseSetup :: Int -> B.ByteString -> IO Parsed
parseSetup screen bs = case runP (setupP screen) bs 0 of
  Left e -> fail e
  Right (a, _) -> pure a

setupP :: Int -> P Parsed
setupP screen = do
  _release <- pU32
  base <- pU32
  mask <- pU32
  _motion <- pU32
  vlen <- pU16
  maxReq <- pU16
  nroots <- pU8
  nfmts <- pU8
  order <- pU8
  _bitOrder <- pU8
  _unit <- pU8
  _bitPad <- pU8
  minK <- pU8
  maxK <- pU8
  _pad <- pU32
  when (vlen > 4096) (pFail "HsGUI: X vendor string is too long")
  _vendor <- pBytes (fromIntegral vlen)
  pAlign
  when (nfmts > 32 || nroots == 0 || nroots > 32) $
    pFail "HsGUI: unexpected X setup"
  fmts <- replicateM (fromIntegral nfmts) pixmapFmt
  roots <- replicateM (fromIntegral nroots) oneScreen
  let idx = min (max 0 screen) (length roots - 1)
      root = roots !! idx
      depth = scDepth root
  case pickFormat depth fmts of
    Nothing -> pFail "HsGUI: no 16, 24 or 32-bit X visual"
    Just (bpp, spad) -> do
      let (rm, gm, bm) = findMasks (scVisual root) (scDepths root)
      pure Parsed
        { pBase = base
        , pMask = mask
        , pMaxReq = max 4096 (fromIntegral maxReq * 4)
        , pLsb = order == 0
        , pMinKey = fromIntegral minK
        , pMaxKey = fromIntegral maxK
        , pRoot = scRoot root
        , pVisual = scVisual root
        , pColormap = scCmap root
        , pWhite = scWhite root
        , pDepth = depth
        , pBpp = bpp
        , pPad = max 8 spad
        , pRedS = bitShift rm
        , pGreenS = bitShift gm
        , pBlueS = bitShift bm
        , pRedM = rm
        , pGreenM = gm
        , pBlueM = bm
        , pScale = dpiScale (scWpx root) (scWmm root) (scHpx root) (scHmm root)
        }

pickFormat :: Int -> [(Int, Int, Int)] -> Maybe (Int, Int)
pickFormat depth fmts =
  case match 32 of
    Just x -> Just x
    Nothing -> case match 24 of
      Just x -> Just x
      Nothing -> match 16
  where
    match bpp = case [(b, p) | (d, b, p) <- fmts, d == depth, b == bpp] of
      x : _ -> Just x
      [] -> Nothing

findMasks :: Word32 -> [(Int, [(Word32, Word32, Word32, Word32)])] -> (Word32, Word32, Word32)
findMasks vid depths =
  case [(r, g, b) | (_, vs) <- depths, (i, r, g, b) <- vs, i == vid] of
    triple : _ -> triple
    [] -> (0x00FF0000, 0x0000FF00, 0x000000FF)

bitShift :: Word32 -> Int
bitShift 0 = 0
bitShift m = countTrailingZeros m

dpiScale :: Int -> Int -> Int -> Int -> Int
dpiScale wpx wmm hpx hmm
  | wmm > 0 && wpx > 0 = scale wpx wmm
  | hmm > 0 && hpx > 0 = scale hpx hmm
  | otherwise = 1
  where
    scale px mm =
      max 1 (round (fromIntegral px * 25.4 / fromIntegral mm / 96 :: Double))

data ScreenR = ScreenR
  { scRoot :: !Word32
  , scCmap :: !Word32
  , scWhite :: !Word32
  , scVisual :: !Word32
  , scDepth :: !Int
  , scWpx :: !Int
  , scHpx :: !Int
  , scWmm :: !Int
  , scHmm :: !Int
  , scDepths :: ![(Int, [(Word32, Word32, Word32, Word32)])]
  }

oneScreen :: P ScreenR
oneScreen = do
  root <- pU32
  cmap <- pU32
  white <- pU32
  _black <- pU32
  _masks <- pU32
  wpx <- pU16
  hpx <- pU16
  wmm <- pU16
  hmm <- pU16
  _minM <- pU16
  _maxM <- pU16
  visual <- pU32
  _backing <- pU8
  _save <- pU8
  depth <- pU8
  ndepths <- pU8
  when (ndepths > 32) (pFail "HsGUI: unexpected X setup")
  depths <- replicateM (fromIntegral ndepths) oneDepth
  pure ScreenR
    { scRoot = root
    , scCmap = cmap
    , scWhite = white
    , scVisual = visual
    , scDepth = fromIntegral depth
    , scWpx = fromIntegral wpx
    , scHpx = fromIntegral hpx
    , scWmm = fromIntegral wmm
    , scHmm = fromIntegral hmm
    , scDepths = depths
    }

oneDepth :: P (Int, [(Word32, Word32, Word32, Word32)])
oneDepth = do
  d <- pU8
  _u <- pU8
  nvis <- pU16
  _pad <- pU32
  -- GLX on Xwayland lists well over 256 visuals. The setup body is at most
  -- 256 KiB, so a count that does not fit fails as a short read.
  when (nvis > 16384) (pFail "HsGUI: too many X visuals")
  vis <- replicateM (fromIntegral nvis) oneVisual
  pure (fromIntegral d, vis)

oneVisual :: P (Word32, Word32, Word32, Word32)
oneVisual = do
  vid <- pU32
  _class <- pU8
  _bits <- pU8
  _count <- pU16
  red <- pU32
  green <- pU32
  blue <- pU32
  _pad <- pU32
  pure (vid, red, green, blue)

pixmapFmt :: P (Int, Int, Int)
pixmapFmt = do
  depth <- pU8
  bpp <- pU8
  spad <- pU8
  pSkip 5
  pure (fromIntegral depth, fromIntegral bpp, fromIntegral spad)

enableBig :: XConn -> IO ()
enableBig c = do
  let name = BC.pack "BIG-REQUESTS"
  reply <- call c 98 0 (w16 (fromIntegral (B.length name)) <> w16 0 <> name)
  when (B.length reply >= 10 && B.index reply 8 /= 0) $ do
    let major = B.index reply 9
    rep <- call c major 0 B.empty
    let units = le32 rep 8
        bytes = fromIntegral units * 4
    old <- readIORef (xcMaxReq c)
    when (bytes > old) $ do
      writeIORef (xcBig c) True
      writeIORef (xcMaxReq c) bytes

createGc :: XConn -> IO Word32
createGc c = do
  gid <- allocId c
  norep c 55 0 (w32 gid <> w32 (xcRoot c) <> w32 0x00010000 <> w32 0)
  pure gid

allocId :: XConn -> IO Word32
allocId c = atomicModifyIORef' (xcNext c) $ \n ->
  (n + 1, xcBase c .|. (n .&. xcMask c))

internAtom :: XConn -> String -> IO Word32
internAtom c name = do
  known <- readIORef (xcAtoms c)
  case Map.lookup name known of
    Just a -> pure a
    Nothing -> do
      let nb = BC.pack name
      reply <- call c 16 0 (w16 (fromIntegral (B.length nb)) <> w16 0 <> nb)
      let a = le32 reply 8
      when (a == 0) $ fail ("HsGUI: X atom " ++ name)
      modifyIORef' (xcAtoms c) (Map.insert name a)
      pure a

createSimpleWindow
  :: XConn -> Word32 -> Int -> Int -> Int -> Int -> Word32 -> IO Word32
createSimpleWindow c parent x y w h mask = do
  wid <- allocId c
  norep c 1 (fromIntegral (xcDepth c)) $ B.concat
    [ w32 wid
    , w32 parent
    , i16 x
    , i16 y
    , size16 w
    , size16 h
    , w16 0
    , w16 1
    , w32 (xcVisual c)
    , w32 (0x0002 .|. 0x0800 .|. 0x2000)
    , w32 (xcWhite c)
    , w32 mask
    , w32 (xcColormap c)
    ]
  pure wid

mapWindow :: XConn -> Word32 -> IO ()
mapWindow c win = norep c 8 0 (w32 win)

xDestroyWindow :: XConn -> Word32 -> IO ()
xDestroyWindow c win = norep c 4 0 (w32 win)

configureSize :: XConn -> Word32 -> Int -> Int -> IO ()
configureSize c win w h =
  norep c 12 0 $ B.concat
    [ w32 win
    , w16 0x000C
    , w16 0
    , w32 (fromIntegral (max 1 (min 65535 w)))
    , w32 (fromIntegral (max 1 (min 65535 h)))
    ]

raiseWindow :: XConn -> Word32 -> IO ()
raiseWindow c win =
  norep c 12 0 (w32 win <> w16 0x0040 <> w16 0 <> w32 0)

setInputFocus :: XConn -> Word32 -> Word32 -> IO ()
setInputFocus c win time = norep c 42 1 (w32 win <> w32 time)

changeProp8 :: XConn -> Word32 -> Word32 -> Word32 -> B.ByteString -> IO ()
changeProp8 c win prop typ bytes =
  norep c 18 0 $ B.concat
    [ w32 win
    , w32 prop
    , w32 typ
    , B.pack [8, 0, 0, 0]
    , w32 (fromIntegral (B.length bytes))
    , bytes
    ]

changeProp32 :: XConn -> Word32 -> Word32 -> Word32 -> [Word32] -> IO ()
changeProp32 c win prop typ vals =
  norep c 18 0 $ B.concat
    [ w32 win
    , w32 prop
    , w32 typ
    , B.pack [32, 0, 0, 0]
    , w32 (fromIntegral (length vals))
    , B.concat (map w32 vals)
    ]

getProperty :: XConn -> Word32 -> Word32 -> Bool -> IO (Word32, Int, B.ByteString)
getProperty c win prop delete = do
  reply <- call c 20 (if delete then 1 else 0) $ B.concat
    [ w32 win
    , w32 prop
    , w32 0
    , w32 0
    , w32 262144
    ]
  let fmt = fromIntegral (B.index reply 1) :: Int
      typ = le32 reply 8
      n = le32 reply 16
      raw = B.drop 32 reply
      nbytes = case fmt of
        8 -> fromIntegral n
        16 -> fromIntegral n * 2
        32 -> fromIntegral n * 4
        _ -> 0
  pure (typ, fmt, B.take nbytes raw)

setSelectionOwner :: XConn -> Word32 -> Word32 -> Word32 -> IO ()
setSelectionOwner c owner sel time =
  norep c 22 0 (w32 owner <> w32 sel <> w32 time)

convertSelection :: XConn -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> IO ()
convertSelection c requestor sel target prop time =
  norep c 24 0 $ B.concat
    [ w32 requestor
    , w32 sel
    , w32 target
    , w32 prop
    , w32 time
    ]

sendSelectionNotify
  :: XConn -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> IO ()
sendSelectionNotify c dest time requestor sel target prop =
  norep c 25 0 $ B.concat
    [ w32 dest
    , w32 0
    , B.pack [31, 0, 0, 0]
    , w32 time
    , w32 requestor
    , w32 sel
    , w32 target
    , w32 prop
    , B.replicate 8 0
    ]

sendClientMessage :: XConn -> Word32 -> Word32 -> Word32 -> [Word32] -> IO ()
sendClientMessage c dest win typ ds =
  let five = take 5 (ds ++ repeat 0)
  in norep c 25 0 $ B.concat
    [ w32 dest
    , w32 0x00180000
    , B.pack [33, 32, 0, 0]
    , w32 win
    , w32 typ
    , B.concat (map w32 five)
    ]

readKeysyms :: XConn -> IO Keysyms
readKeysyms c = do
  let lo = xcMinKey c
      hi = max lo (xcMaxKey c)
      count = hi - lo + 1
  reply <- call c 101 0 (B.pack [fromIntegral lo, fromIntegral count, 0, 0])
  let per = fromIntegral (B.index reply 1) :: Int
      nbytes = fromIntegral (le32 reply 4) * 4
  pure Keysyms
    { ksMin = lo
    , ksMax = hi
    , ksPer = max 1 per
    , ksData = B.take nbytes (B.drop 32 reply)
    }

keysymOf :: Keysyms -> Int -> Int -> Word32
keysymOf ks code idx
  | code < ksMin ks || code > ksMax ks || idx < 0 || idx >= ksPer ks = 0
  | otherwise =
      let off = ((code - ksMin ks) * ksPer ks + idx) * 4
      in if off < 0 || off + 4 > B.length (ksData ks)
        then 0
        else le32 (ksData ks) off

putImageBGRA :: XConn -> Word32 -> Ptr Word8 -> Int -> Int -> IO ()
putImageBGRA c win src pw ph
  | pw < 1 || ph < 1 || pw > 8192 || ph > 8192 = pure ()
  | otherwise = do
      maxB <- readIORef (xcMaxReq c)
      let px = max 1 (xcBpp c `div` 8)
          row = align (pw * px) (max 1 (xcPad c `div` 8))
          room = max 1 (maxB - 32)
          rows = if row > room then 1 else max 1 (min ph (room `div` row))
      when (row + 32 <= maxB) (go 0 rows row px)
  where
    go y rows row px
      | y >= ph = pure ()
      | otherwise = do
          let n = min rows (ph - y)
          img <- raster c src pw y n row px
          norep c 72 2 $ B.concat
            [ w32 win
            , w32 (xcGc c)
            , size16 pw
            , size16 n
            , i16 0
            , i16 y
            , B.pack [0, fromIntegral (xcDepth c), 0, 0]
            , img
            ]
          go (y + n) rows row px

-- The framebuffer is BGRA. A little-endian 32-bit visual with the same
-- channel order is copied. Any other visual is converted in one pass.
raster :: XConn -> Ptr Word8 -> Int -> Int -> Int -> Int -> Int -> IO B.ByteString
raster c src pw y0 n row px
  | matchesBGRA c && row == pw * 4 =
      pure $ BI.unsafeCreate (row * n) $ \dst ->
        copyBytes dst (src `plusPtr` (y0 * pw * 4)) (row * n)
  | matchesBGRA c =
      pure $ BI.unsafeCreate (row * n) $ \dst -> do
        fillBytes dst 0 (row * n)
        blitRows src dst pw y0 n row
  | otherwise =
      pure $ BI.unsafeCreate (row * n) $ \dst -> do
        fillBytes dst 0 (row * n)
        convert c src pw y0 n row px dst

matchesBGRA :: XConn -> Bool
matchesBGRA c =
  xcLsb c
    && xcBpp c == 32
    && xcBlueS c == 0
    && xcGreenS c == 8
    && xcRedS c == 16
    && xcBlueM c == 0x000000FF
    && xcGreenM c == 0x0000FF00
    && xcRedM c == 0x00FF0000

blitRows :: Ptr Word8 -> Ptr Word8 -> Int -> Int -> Int -> Int -> IO ()
blitRows src dst pw y0 n row = go 0
  where
    go dy
      | dy >= n = pure ()
      | otherwise = do
          copyBytes
            (dst `plusPtr` (dy * row))
            (src `plusPtr` ((y0 + dy) * pw * 4))
            (pw * 4)
          go (dy + 1)

convert :: XConn -> Ptr Word8 -> Int -> Int -> Int -> Int -> Int -> Ptr Word8 -> IO ()
convert c src pw y0 n row px dst = go 0 0
  where
    go dy x
      | dy >= n = pure ()
      | x >= pw = go (dy + 1) 0
      | otherwise = do
          let s = ((y0 + dy) * pw + x) * 4
          b <- peekByteOff src s
          g <- peekByteOff src (s + 1)
          r <- peekByteOff src (s + 2)
          pokePix dst (dy * row + x * px) (packPix c r g b) px (xcLsb c)
          go dy (x + 1)

packPix :: XConn -> Word8 -> Word8 -> Word8 -> Word32
packPix c r g b =
  ((fromIntegral r `shiftL` xcRedS c) .&. xcRedM c)
    .|. ((fromIntegral g `shiftL` xcGreenS c) .&. xcGreenM c)
    .|. ((fromIntegral b `shiftL` xcBlueS c) .&. xcBlueM c)

pokePix :: Ptr Word8 -> Int -> Word32 -> Int -> Bool -> IO ()
pokePix dst off pix nbytes lsb = do
  let b0 = octet pix 0
      b1 = octet pix 1
      b2 = octet pix 2
      b3 = octet pix 3
      store i by = pokeByteOff dst (off + i) (by :: Word8)
  if lsb
    then do
      when (nbytes >= 1) (store 0 b0)
      when (nbytes >= 2) (store 1 b1)
      when (nbytes >= 3) (store 2 b2)
      when (nbytes >= 4) (store 3 b3)
    else case nbytes of
      1 -> store 0 b0
      2 -> store 0 b1 >> store 1 b0
      3 -> store 0 b2 >> store 1 b1 >> store 2 b0
      _ -> store 0 b3 >> store 1 b2 >> store 2 b1 >> store 3 b0

octet :: Word32 -> Int -> Word8
octet pix n = fromIntegral (pix `shiftR` (8 * n))

align :: Int -> Int -> Int
align n a
  | a <= 1 = n
  | otherwise =
      let r = n `mod` a
      in if r == 0 then n else n + a - r

takeOne :: XConn -> IO (Maybe XEvent)
takeOne c = do
  xs <- readIORef (xcPending c)
  case xs of
    [] -> pure Nothing
    e : rest -> do
      writeIORef (xcPending c) rest
      pure (Just e)

pushEvents :: XConn -> [XEvent] -> IO ()
pushEvents c evs = modifyIORef' (xcPending c) (evs ++)

ingest :: XConn -> IO Bool
ingest c = do
  chunk <- readSome (xcFd c)
  if B.null chunk
    then pure False
    else do
      modifyIORef' (xcBuf c) (`B.append` chunk)
      peel c
      pure True

peel :: XConn -> IO ()
peel c = do
  buf <- readIORef (xcBuf c)
  (rest, evs) <- splitPackets buf []
  writeIORef (xcBuf c) rest
  unlessEmpty evs
  where
    unlessEmpty [] = pure ()
    unlessEmpty evs =
      modifyIORef' (xcPending c) (\q -> q ++ reverse evs)

splitPackets :: B.ByteString -> [XEvent] -> IO (B.ByteString, [XEvent])
splitPackets bs acc
  | B.length bs < 32 = pure (bs, acc)
  | otherwise = do
      let kind = B.index bs 0
          raw = if kind == 1 then le32 bs 4 else 0
      when (raw > 4 * 1024 * 1024) $ fail "HsGUI: X reply is too large"
      let extra = fromIntegral raw * 4
          need = 32 + extra
      if B.length bs < need
        then pure (bs, acc)
        else do
          let acc' = if kind == 0 || kind == 1
                then acc
                else decodeEvent (B.take 32 bs) : acc
          splitPackets (B.drop need bs) acc'

takePacket :: XConn -> IO B.ByteString
takePacket c = do
  buf <- readIORef (xcBuf c)
  if B.length buf < 32
    then more buf
    else do
      let raw = if B.index buf 0 == 1 then le32 buf 4 else 0
      when (raw > 4 * 1024 * 1024) $ fail "HsGUI: X reply is too large"
      let extra = fromIntegral raw * 4
          need = 32 + extra
      if B.length buf < need
        then more buf
        else do
          let (pkt, rest) = B.splitAt need buf
          writeIORef (xcBuf c) rest
          pure pkt
  where
    more buf = do
      chunk <- readSome (xcFd c)
      when (B.null chunk) $ fail "HsGUI: X server hung up"
      writeIORef (xcBuf c) (buf `B.append` chunk)
      takePacket c

await :: XConn -> Word16 -> IO B.ByteString
await c seqNo = do
  pkt <- takePacket c
  let kind = B.index pkt 0
      got = le16 pkt 2
  if got /= seqNo
    then do
      when (kind /= 0 && kind /= 1) $
        modifyIORef' (xcPending c) (\q -> q ++ [decodeEvent (B.take 32 pkt)])
      await c seqNo
    else if kind == 0
      then fail (xError pkt)
      else if kind == 1
        then pure pkt
        else do
          modifyIORef' (xcPending c) (\q -> q ++ [decodeEvent (B.take 32 pkt)])
          await c seqNo

xError :: B.ByteString -> String
xError pkt =
  "HsGUI: X error " ++ show (B.index pkt 1)
    ++ " major " ++ show (B.index pkt 10)
    ++ " value " ++ show (le32 pkt 4)

decodeEvent :: B.ByteString -> XEvent
decodeEvent pkt =
  let code = fromIntegral (B.index pkt 0 .&. 0x7F) :: Int
  in case code of
    2 -> XKey True (fromIntegral (B.index pkt 1)) (le32 pkt 4)
      (se16 pkt 24) (se16 pkt 26) (fromIntegral (le16 pkt 28)) (le32 pkt 12)
    3 -> XKey False (fromIntegral (B.index pkt 1)) (le32 pkt 4)
      (se16 pkt 24) (se16 pkt 26) (fromIntegral (le16 pkt 28)) (le32 pkt 12)
    4 -> button True
    5 -> button False
    6 -> XMotion (se16 pkt 24) (se16 pkt 26) (se16 pkt 20) (se16 pkt 22) (le32 pkt 12)
    8 -> XLeave (le32 pkt 12)
    9 -> XFocus True (le32 pkt 4)
    10 -> XFocus False (le32 pkt 4)
    12 -> XExpose (le32 pkt 4) (fromIntegral (le16 pkt 16))
    17 -> XDestroy (le32 pkt 8)
    22 -> XConfigure (le32 pkt 8) (fromIntegral (le16 pkt 20)) (fromIntegral (le16 pkt 22))
    28 -> XProperty (le32 pkt 4) (le32 pkt 8) (B.index pkt 16 /= 0)
    29 -> XSelClear (le32 pkt 4) (le32 pkt 12)
    30 -> XSelRequest (le32 pkt 4) (le32 pkt 8) (le32 pkt 12)
      (le32 pkt 16) (le32 pkt 20) (le32 pkt 24)
    31 -> XSelNotify (le32 pkt 4) (le32 pkt 8) (le32 pkt 12) (le32 pkt 16) (le32 pkt 20)
    33 -> XClient (le32 pkt 4) (le32 pkt 8) (le32 pkt 12) (le32 pkt 16)
      (le32 pkt 20) (le32 pkt 24) (le32 pkt 28)
    34 -> XMapping
    _ -> XOther code
  where
    button press = XButton press (fromIntegral (B.index pkt 1)) (le32 pkt 4)
      (se16 pkt 24) (se16 pkt 26) (se16 pkt 20) (se16 pkt 22) (le32 pkt 12)

send :: XConn -> Word8 -> Word8 -> B.ByteString -> IO Word16
send c opcode extra body = do
  seqNo <- atomicModifyIORef' (xcSeq c) (\s -> (s + 1, s))
  let padded = body <> B.replicate (pad4 (B.length body)) 0
      units = (4 + B.length padded) `div` 4
  pkt <- if units < 65535
    then pure (header opcode extra units <> padded)
    else do
      big <- readIORef (xcBig c)
      maxB <- readIORef (xcMaxReq c)
      let extUnits = (8 + B.length padded) `div` 4
      unlessBig big
      when (extUnits * 4 > maxB) $ fail "HsGUI: X request is too large"
      pure (header opcode extra 0 <> w32 (fromIntegral extUnits) <> padded)
  writeAll (xcFd c) pkt
  pure seqNo
  where
    unlessBig True = pure ()
    unlessBig False = fail "HsGUI: X request is too large"

norep :: XConn -> Word8 -> Word8 -> B.ByteString -> IO ()
norep c opcode extra body = void (send c opcode extra body)

call :: XConn -> Word8 -> Word8 -> B.ByteString -> IO B.ByteString
call c opcode extra body = do
  seqNo <- send c opcode extra body
  await c seqNo

header :: Word8 -> Word8 -> Int -> B.ByteString
header opcode extra units =
  B.pack
    [ opcode
    , extra
    , fromIntegral (units .&. 0xFF)
    , fromIntegral ((units `shiftR` 8) .&. 0xFF)
    ]

w16 :: Word16 -> B.ByteString
w16 x = B.pack [fromIntegral x, fromIntegral (x `shiftR` 8)]

w32 :: Word32 -> B.ByteString
w32 x = B.pack
  [ fromIntegral x
  , fromIntegral (x `shiftR` 8)
  , fromIntegral (x `shiftR` 16)
  , fromIntegral (x `shiftR` 24)
  ]

i16 :: Int -> B.ByteString
i16 n =
  let v = max (-32768) (min 32767 n)
      u = if v < 0 then v + 65536 else v
  in w16 (fromIntegral u)

size16 :: Int -> B.ByteString
size16 n = w16 (fromIntegral (max 1 (min 65535 n)))

pad4 :: Int -> Int
pad4 n = (4 - n `mod` 4) `mod` 4

le16 :: B.ByteString -> Int -> Word16
le16 bs i =
  fromIntegral (B.index bs i)
    .|. (fromIntegral (B.index bs (i + 1)) `shiftL` 8)

le32 :: B.ByteString -> Int -> Word32
le32 bs i =
  fromIntegral (B.index bs i)
    .|. (fromIntegral (B.index bs (i + 1)) `shiftL` 8)
    .|. (fromIntegral (B.index bs (i + 2)) `shiftL` 16)
    .|. (fromIntegral (B.index bs (i + 3)) `shiftL` 24)

se16 :: B.ByteString -> Int -> Int
se16 bs i =
  let u = le16 bs i
  in if u >= 0x8000 then fromIntegral u - 65536 else fromIntegral u

newtype P a = P { runP :: B.ByteString -> Int -> Either String (a, Int) }

instance Functor P where
  fmap f (P g) = P $ \bs i ->
    case g bs i of
      Left e -> Left e
      Right (a, j) -> Right (f a, j)

instance Applicative P where
  pure a = P $ \_ i -> Right (a, i)
  P ff <*> P fa = P $ \bs i ->
    case ff bs i of
      Left e -> Left e
      Right (f, j) -> case fa bs j of
        Left e -> Left e
        Right (a, k) -> Right (f a, k)

instance Monad P where
  P fa >>= k = P $ \bs i ->
    case fa bs i of
      Left e -> Left e
      Right (a, j) -> runP (k a) bs j

pFail :: String -> P a
pFail e = P $ \_ _ -> Left e

pU8 :: P Word8
pU8 = P $ \bs i ->
  if i >= B.length bs
    then Left "HsGUI: short X setup"
    else Right (B.index bs i, i + 1)

pU16 :: P Word16
pU16 = do
  a <- pU8
  b <- pU8
  pure (fromIntegral a .|. (fromIntegral b `shiftL` 8))

pU32 :: P Word32
pU32 = do
  a <- pU8
  b <- pU8
  c <- pU8
  d <- pU8
  pure $
    fromIntegral a
      .|. (fromIntegral b `shiftL` 8)
      .|. (fromIntegral c `shiftL` 16)
      .|. (fromIntegral d `shiftL` 24)

pSkip :: Int -> P ()
pSkip n = P $ \bs i ->
  let j = i + max 0 n
  in if n < 0 || j > B.length bs
    then Left "HsGUI: short X setup"
    else Right ((), j)

pBytes :: Int -> P B.ByteString
pBytes n = P $ \bs i ->
  let j = i + max 0 n
  in if n < 0 || j > B.length bs
    then Left "HsGUI: short X setup"
    else Right (B.take n (B.drop i bs), j)

pAlign :: P ()
pAlign = P $ \bs i ->
  let j = i + pad4 i
  in if j > B.length bs
    then Left "HsGUI: short X setup"
    else Right ((), j)
