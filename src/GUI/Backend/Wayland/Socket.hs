{-# LANGUAGE NoOverloadedStrings #-}
-- Unix socket, SCM_RIGHTS and memfd. libc only; libwayland is not used.
module GUI.Backend.Wayland.Socket
  ( connectDisplay
  , closeFd
  , sendBytes
  , recvBytes
  , sharedMemory
  , unmapMemory
  , readExact
  , readSome
  , readAll
  , waitReadable
  , openPipe
  , pollRead
  , setNonBlocking
  , readByte
  , writeByte
  , writeAll
  , connectUnixPath
  , connectUnixAbstract
  ) where

import Control.Exception (onException)
import Control.Monad (when)
import qualified Data.ByteString as B
import Data.Bits
import Data.Int (Int64)
import Data.Word
import Foreign.C.Error
  ( eAGAIN
  , eWOULDBLOCK
  , getErrno
  , throwErrno
  , throwErrnoIfMinus1
  , throwErrnoIfMinus1Retry
  , throwErrnoIfMinus1_
  )
import Foreign.C.String (CString, withCString)
import Foreign.C.Types
import Foreign.Marshal.Alloc (allocaBytes, allocaBytesAligned)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, peekElemOff, pokeByteOff)
import System.Environment (lookupEnv)

foreign import ccall unsafe "socket"
  c_socket :: CInt -> CInt -> CInt -> IO CInt

foreign import ccall safe "connect"
  c_connect :: CInt -> Ptr () -> CInt -> IO CInt

foreign import ccall safe "sendmsg"
  c_sendmsg :: CInt -> Ptr () -> CInt -> IO CInt

foreign import ccall safe "recvmsg"
  c_recvmsg :: CInt -> Ptr () -> CInt -> IO CInt

foreign import ccall safe "poll"
  c_poll :: Ptr () -> CUInt -> CInt -> IO CInt

foreign import ccall unsafe "memfd_create"
  c_memfd_create :: CString -> CUInt -> IO CInt

foreign import ccall unsafe "mmap"
  c_mmap :: Ptr () -> CSize -> CInt -> CInt -> CInt -> Int64 -> IO (Ptr ())

foreign import ccall unsafe "munmap"
  c_munmap :: Ptr () -> CSize -> IO CInt

foreign import ccall unsafe "ftruncate"
  c_ftruncate :: CInt -> Int64 -> IO CInt

foreign import ccall unsafe "close"
  c_close :: CInt -> IO CInt

foreign import ccall safe "read"
  c_read :: CInt -> Ptr () -> CSize -> IO CInt

foreign import ccall unsafe "pipe"
  c_pipe :: Ptr CInt -> IO CInt

foreign import ccall unsafe "write"
  c_write :: CInt -> Ptr () -> CSize -> IO CInt

foreign import ccall unsafe "fcntl"
  c_fcntl :: CInt -> CInt -> CInt -> IO CInt

-- AF_UNIX, SOCK_STREAM|SOCK_CLOEXEC. MSG_NOSIGNAL and MSG_CMSG_CLOEXEC.
connectDisplay :: IO CInt
connectDisplay = do
  path <- socketPath
  when (length path > 100) $
    fail "HsGUI: Wayland socket path is too long"
  fd <- throwErrnoIfMinus1 "socket" $
    c_socket 1 ((1 .|. 0x80000) :: CInt) 0
  connectPath fd path `onException` closeFd fd
  pure fd

socketPath :: IO String
socketPath = do
  nameEnv <- lookupEnv "WAYLAND_DISPLAY"
  let name = case nameEnv of
        Just n | not (null n) -> n
        _ -> "wayland-0"
  if any (== '/') name
    then pure name
    else do
      runtime <- lookupEnv "XDG_RUNTIME_DIR"
      case runtime of
        Just dir | not (null dir) -> pure (dir ++ "/" ++ name)
        _ -> fail "HsGUI: XDG_RUNTIME_DIR is not set; Wayland is unavailable"

connectPath :: CInt -> String -> IO ()
connectPath fd path = allocaBytesAligned 110 8 $ \sa -> do
  fillBytes sa 110 0
  pokeByteOff sa 0 (1 :: Word16)
  pokeBytes (sa `plusPtr` 2) path
  throwErrnoIfMinus1_ "connect" $
    c_connect fd sa (fromIntegral (2 + length path + 1))

connectUnixPath :: String -> IO CInt
connectUnixPath path = do
  when (length path > 100) $ fail "HsGUI: socket path is too long"
  fd <- openUnix
  connectPath fd path `onException` closeFd fd
  pure fd

-- Abstract name: the address starts with a NUL and is not terminated.
connectUnixAbstract :: String -> IO CInt
connectUnixAbstract name = do
  when (length name > 100) $ fail "HsGUI: socket name is too long"
  fd <- openUnix
  connectAbstract fd name `onException` closeFd fd
  pure fd

openUnix :: IO CInt
openUnix = throwErrnoIfMinus1 "socket" $
  c_socket 1 ((1 .|. 0x80000) :: CInt) 0

connectAbstract :: CInt -> String -> IO ()
connectAbstract fd name = allocaBytesAligned 110 8 $ \sa -> do
  fillBytes sa 110 0
  pokeByteOff sa 0 (1 :: Word16)
  pokeByteOff sa 2 (0 :: Word8)
  pokeBytes (sa `plusPtr` 3) name
  throwErrnoIfMinus1_ "connect" $
    c_connect fd sa (fromIntegral (3 + length name))

sendBytes :: CInt -> B.ByteString -> [CInt] -> IO ()
sendBytes fd bs fds =
  B.useAsCStringLen bs $ \(p, len) -> do
    n <- sendMsg fd (castPtr p) len fds
    when (n /= len) $ fail "HsGUI: short Wayland write"

recvBytes :: CInt -> IO (B.ByteString, [CInt])
recvBytes fd =
  allocaBytesAligned 8192 8 $ \buf ->
    allocaBytesAligned 256 8 $ \ctl ->
      allocaBytesAligned 64 8 $ \hdr ->
        allocaBytesAligned 16 8 $ \iov -> do
          fillBytes hdr 64 0
          pokeByteOff iov 0 (buf :: Ptr Word8)
          pokeByteOff iov 8 (8192 :: CSize)
          pokeByteOff hdr 16 iov
          pokeByteOff hdr 24 (1 :: CSize)
          pokeByteOff hdr 32 (ctl :: Ptr Word8)
          pokeByteOff hdr 40 (256 :: CSize)
          n <- throwErrnoIfMinus1Retry "recvmsg" $ c_recvmsg fd hdr 0x40000000
          if n == 0
            then pure (B.empty, [])
            else do
              chunk <- B.pack <$> peekArray (fromIntegral n) buf
              got <- peekByteOff hdr 40 :: IO CSize
              fds <- readFds ctl (fromIntegral got)
              pure (chunk, fds)

waitReadable :: CInt -> IO ()
waitReadable fd = do
  _ <- waitTimeout fd (-1)
  pure ()

-- True when the fd can be read. A negative wait blocks.
waitTimeout :: CInt -> Int -> IO Bool
waitTimeout fd ms = allocaBytesAligned 8 8 $ \p -> do
  pokeByteOff p 0 fd
  pokeByteOff p 4 (1 :: Word16)
  pokeByteOff p 6 (0 :: Word16)
  n <- throwErrnoIfMinus1Retry "poll" $ c_poll p 1 (fromIntegral ms)
  if n <= 0
    then pure False
    else do
      rev <- peekByteOff p 6 :: IO Word16
      pure (rev .&. 1 /= 0 || rev .&. 16 /= 0)

openPipe :: IO (CInt, CInt)
openPipe = allocaArray 2 $ \p -> do
  throwErrnoIfMinus1_ "pipe" (c_pipe p)
  a <- peekElemOff p 0
  b <- peekElemOff p 1
  pure (a, b)

-- POLLIN or POLLHUP on each fd. A negative wait blocks. Timeout 0 does not.
pollRead :: CInt -> CInt -> Int -> IO (Bool, Bool)
pollRead a b ms = allocaBytesAligned 16 8 $ \p -> do
  pokeByteOff p 0 a
  pokeByteOff p 4 (1 :: Word16)
  pokeByteOff p 6 (0 :: Word16)
  pokeByteOff p 8 b
  pokeByteOff p 12 (1 :: Word16)
  pokeByteOff p 14 (0 :: Word16)
  n <- throwErrnoIfMinus1Retry "poll" $ c_poll p 2 (fromIntegral ms)
  if n <= 0
    then pure (False, False)
    else do
      ra <- peekByteOff p 6 :: IO Word16
      rb <- peekByteOff p 14 :: IO Word16
      pure (ready ra, ready rb)
  where
    ready rev = rev .&. 1 /= 0 || rev .&. 16 /= 0

-- O_NONBLOCK. A full pipe then returns EAGAIN instead of sleeping.
setNonBlocking :: CInt -> IO ()
setNonBlocking fd = do
  flags <- throwErrnoIfMinus1 "fcntl" $ c_fcntl fd 3 0
  throwErrnoIfMinus1_ "fcntl" $ c_fcntl fd 4 (flags .|. 2048)

readByte :: CInt -> IO ()
readByte fd = allocaBytes 1 $ \p -> do
  _ <- throwErrnoIfMinus1Retry "read" $ c_read fd p 1
  pure ()

-- One byte. If one is already buffered, the write is skipped.
writeByte :: CInt -> IO ()
writeByte fd = allocaBytes 1 $ \p -> do
  pokeByteOff p 0 (1 :: Word8)
  n <- c_write fd p 1
  when (n < 0) $ do
    err <- getErrno
    when (err /= eAGAIN && err /= eWOULDBLOCK) (throwErrno "write")

writeAll :: CInt -> B.ByteString -> IO ()
writeAll fd bs = B.useAsCStringLen bs $ \(p, n) -> go (castPtr p) n
  where
    go _ 0 = pure ()
    go p n = do
      w <- throwErrnoIfMinus1Retry "write" $
        c_write fd p (fromIntegral n)
      let got = fromIntegral w :: Int
      if got <= 0
        then throwErrno "write"
        else when (got < n) (go (p `plusPtr` got) (n - got))

-- Read until EOF, a full buffer, or two seconds without data.
readAll :: CInt -> IO B.ByteString
readAll fd = go [] (0 :: Int)
  where
    limit = 32 * 1024 * 1024
    go acc n
      | n >= limit = pure (B.concat (reverse acc))
      | otherwise = do
          ready <- waitTimeout fd 2000
          if not ready
            then pure (B.concat (reverse acc))
            else allocaBytes 65536 $ \p -> do
              k <- throwErrnoIfMinus1Retry "read" $
                c_read fd (castPtr p) 65536
              if k == 0
                then pure (B.concat (reverse acc))
                else do
                  bs <- B.packCStringLen (castPtr p, fromIntegral k)
                  go (bs : acc) (n + fromIntegral k)

sharedMemory :: Int -> IO (CInt, Ptr Word8)
sharedMemory bytes = withCString "hsgui" $ \name -> do
  fd <- throwErrnoIfMinus1 "memfd_create" $ c_memfd_create name 1
  setup fd `onException` closeFd fd
  where
    setup fd = do
      let n = max 1 bytes
      throwErrnoIfMinus1_ "ftruncate" $ c_ftruncate fd (fromIntegral n)
      ptr <- c_mmap nullPtr (fromIntegral n) 3 1 fd 0
      when (ptr == intPtrToPtr (-1)) $ fail "HsGUI: mmap failed"
      pure (fd, castPtr ptr)

unmapMemory :: Ptr Word8 -> Int -> IO ()
unmapMemory ptr bytes =
  throwErrnoIfMinus1_ "munmap" $ c_munmap (castPtr ptr) (fromIntegral bytes)

-- One chunk from a stream. Empty means EOF. File descriptors are not collected;
-- use recvBytes when the peer may pass them.
readSome :: CInt -> IO B.ByteString
readSome fd = allocaBytesAligned 8192 8 $ \p -> do
  n <- throwErrnoIfMinus1Retry "read" $
    c_read fd (castPtr p) 8192
  if n == 0
    then pure B.empty
    else B.pack <$> peekArray (fromIntegral n) p

readExact :: CInt -> Int -> IO B.ByteString
readExact fd n = allocaBytesAligned (max 1 n) 8 $ \p -> do
  let go off
        | off >= n = B.pack <$> peekArray n p
        | otherwise = do
            got <- throwErrnoIfMinus1Retry "read" $
              c_read fd (castPtr p `plusPtr` off) (fromIntegral (n - off))
            if got <= 0
              then fail "HsGUI: short keymap read"
              else go (off + fromIntegral got)
  if n <= 0 then pure B.empty else go 0

closeFd :: CInt -> IO ()
closeFd fd = throwErrnoIfMinus1_ "close" $ c_close fd

-- Linux x86_64 msghdr: name 8, namelen 4, pad 4, iov 8, iovlen 8,
-- control 8, controllen 8, flags 4. cmsghdr is 16 bytes before the fd.
sendMsg :: CInt -> Ptr Word8 -> Int -> [CInt] -> IO Int
sendMsg fd buf len fds =
  allocaBytesAligned 64 8 $ \hdr ->
    allocaBytesAligned 16 8 $ \iov ->
      allocaBytesAligned 256 8 $ \ctl -> do
        fillBytes hdr 64 0
        pokeByteOff iov 0 buf
        pokeByteOff iov 8 (fromIntegral len :: CSize)
        pokeByteOff hdr 16 iov
        pokeByteOff hdr 24 (1 :: CSize)
        case fds of
          [] -> pure ()
          _ -> do
            let clen = 16 + 4 * length fds
            pokeByteOff ctl 0 (fromIntegral clen :: CSize)
            pokeByteOff ctl 8 (1 :: CInt)
            pokeByteOff ctl 12 (1 :: CInt)
            mapM_
              (\(i, f) -> pokeByteOff ctl (16 + i * 4) f)
              (zip [0 ..] fds)
            pokeByteOff hdr 32 (ctl :: Ptr Word8)
            pokeByteOff hdr 40 (fromIntegral ((clen + 7) .&. complement 7) :: CSize)
        n <- throwErrnoIfMinus1Retry "sendmsg" $ c_sendmsg fd hdr 0x4000
        pure (fromIntegral n)

readFds :: Ptr Word8 -> Int -> IO [CInt]
readFds ctl total = go 0
  where
    go off
      | off < 0 || off + 16 > total = pure []
      | otherwise = do
          clen <- peekByteOff ctl off :: IO CSize
          if clen < 16
            then pure []
            else do
              level <- peekByteOff ctl (off + 8) :: IO CInt
              typ <- peekByteOff ctl (off + 12) :: IO CInt
              let next = (off + fromIntegral clen + 7) .&. complement 7
                  count = (fromIntegral clen - 16) `div` 4
              found <-
                if level == 1 && typ == 1 && count > 0
                  then mapM
                    (\i -> peekByteOff ctl (off + 16 + i * 4) :: IO CInt)
                    [0 .. count - 1]
                  else pure []
              if next <= off
                then pure found
                else do
                  rest <- go next
                  pure (found ++ rest)

pokeBytes :: Ptr a -> String -> IO ()
pokeBytes p s =
  mapM_
    (\(i, c) -> pokeByteOff p i (fromIntegral (fromEnum c) :: Word8))
    (zip [0 ..] s)
