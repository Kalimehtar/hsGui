{-# LANGUAGE NoOverloadedStrings #-}
-- xdg-desktop-portal FileChooser over the session bus. libc only; libdbus is not used.
module GUI.Backend.Wayland.Portal (chooseFile) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (chr, ord)
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word
import Foreign.C.Types (CInt, CUInt (..))
import GUI.Backend.DBus
import GUI.Backend.Wayland.Socket hiding (readExact)
import System.Environment (lookupEnv)

foreign import ccall unsafe "getuid"
  c_getuid :: IO CUInt

chooseFile
  :: Bool
  -> T.Text
  -> [(T.Text, T.Text)]
  -> FilePath
  -> FilePath
  -> IO (Maybe FilePath)
chooseFile saving title filters dir name =
  bracket connectBus closeFd $ \fd -> do
    rest <- auth fd
    buf <- newIORef rest
    early <- newIORef Nothing
    serial <- newIORef (1 :: Word32)
    unique <- hello fd buf early serial
    let token = BC.pack "hsgui"
        path = BC.pack "/org/freedesktop/portal/desktop/request/"
          <> sanitize unique
          <> BC.pack "/"
          <> token
    addMatch fd buf early serial path
    let member = if saving then BC.pack "SaveFile" else BC.pack "OpenFile"
    call fd buf early serial member title filters dir name token
    waitResponse fd buf early

connectBus :: IO CInt
connectBus = do
  env <- lookupEnv "DBUS_SESSION_BUS_ADDRESS"
  runtime <- lookupEnv "XDG_RUNTIME_DIR"
  let fallback = case runtime of
        Just dir | not (null dir) -> ["unix:path=" ++ dir ++ "/bus"]
        _ -> []
      addrs = maybe fallback (split ';') env ++ fallback
  tryAddrs addrs

tryAddrs :: [String] -> IO CInt
tryAddrs [] = fail "HsGUI: session bus is not available"
tryAddrs (a : as) =
  case unixAddr a of
    Nothing -> tryAddrs as
    Just (False, path) -> attempt (connectUnixPath path) as
    Just (True, name) -> attempt (connectUnixAbstract name) as

attempt :: IO CInt -> [String] -> IO CInt
attempt act [] = act
attempt act rest = do
  r <- try act
  case r of
    Right fd -> pure fd
    Left (_ :: IOException) -> tryAddrs rest

unixAddr :: String -> Maybe (Bool, String)
unixAddr s
  | take 5 s == "unix:" = foldr pick Nothing (split ',' (drop 5 s))
  | otherwise = Nothing
  where
    pick item acc =
      case break (== '=') item of
        ("path", '=' : v) -> Just (False, unescape v)
        ("abstract", '=' : v) -> Just (True, unescape v)
        _ -> acc

auth :: CInt -> IO B.ByteString
auth fd = do
  uid <- c_getuid
  let line = "AUTH EXTERNAL " ++ hex (show uid) ++ "\r\n"
      bytes = B.pack (0 : map (fromIntegral . ord) line)
  sendBytes fd bytes []
  (ok, rest) <- readLine fd B.empty
  let text = BC.unpack (B.takeWhile (/= 13) ok)
  unless (take 2 text == "OK") $ fail ("HsGUI: D-Bus auth failed: " ++ text)
  sendBytes fd (BC.pack "BEGIN\r\n") []
  pure rest

hello
  :: CInt -> IORef B.ByteString -> IORef (Maybe InMsg) -> IORef Word32 -> IO B.ByteString
hello fd buf early serial = do
  n <- sendCall fd serial (BC.pack "/org/freedesktop/DBus")
    (BC.pack "org.freedesktop.DBus") (BC.pack "org.freedesktop.DBus")
    (BC.pack "Hello") []
  msg <- waitReply fd buf early n
  case inBody msg of
    [DVString name] -> pure name
    _ -> fail "HsGUI: D-Bus Hello returned no name"

addMatch
  :: CInt -> IORef B.ByteString -> IORef (Maybe InMsg) -> IORef Word32 -> B.ByteString -> IO ()
addMatch fd buf early serial path = do
  let rule = BC.pack "type='signal',interface='org.freedesktop.portal.Request',member='Response',path='"
        <> path
        <> BC.pack "'"
  n <- sendCall fd serial (BC.pack "/org/freedesktop/DBus")
    (BC.pack "org.freedesktop.DBus") (BC.pack "org.freedesktop.DBus")
    (BC.pack "AddMatch") [DVString rule]
  _ <- waitReply fd buf early n
  pure ()

call
  :: CInt -> IORef B.ByteString -> IORef (Maybe InMsg) -> IORef Word32 -> B.ByteString
  -> T.Text -> [(T.Text, T.Text)] -> FilePath -> FilePath -> B.ByteString -> IO ()
call fd buf early serial member title filters dir name token = do
  let opts =
        DVDict
          ( [(BC.pack "handle_token", DVString token)]
              ++ [ (BC.pack "current_folder", DVBytes (TE.encodeUtf8 (T.pack dir)))
                 | not (null dir)
                 ]
              ++ [ (BC.pack "current_name", DVString (TE.encodeUtf8 (T.pack name)))
                 | not (null name)
                 ]
              ++ [(BC.pack "filters", filterValue filters)]
          )
  n <- sendCall fd serial (BC.pack "/org/freedesktop/portal/desktop")
    (BC.pack "org.freedesktop.portal.Desktop")
    (BC.pack "org.freedesktop.portal.FileChooser") member
    [DVString B.empty, DVString (TE.encodeUtf8 title), opts]
  msg <- waitReply fd buf early n
  case inBody msg of
    [DVPath _] -> pure ()
    _ -> fail "HsGUI: file dialog returned no request"

waitResponse :: CInt -> IORef B.ByteString -> IORef (Maybe InMsg) -> IO (Maybe FilePath)
waitResponse fd buf early = do
  saved <- readIORef early
  msg <- case saved of
    Just m -> pure m
    Nothing -> next
  case inBody msg of
    DVUInt code : DVDict ds : _ ->
      case code of
        0 -> firstPath ds
        1 -> pure Nothing
        _ -> fail "HsGUI: file dialog failed"
    _ -> fail "HsGUI: file dialog response is not a code and a dictionary"
  where
    next = do
      msg <- readMessage fd buf
      if isResponse msg then pure msg else next

firstPath :: [(B.ByteString, DValue)] -> IO (Maybe FilePath)
firstPath ds =
  case lookup (BC.pack "uris") ds of
    Just (DVArray _ (DVString uri : _)) -> Just <$> filePath uri
    Just (DVVariant _ (DVArray _ (DVString uri : _))) -> Just <$> filePath uri
    _ -> pure Nothing

filterValue :: [(T.Text, T.Text)] -> DValue
filterValue fs =
  DVArray "(sa(us))"
    [ DVStruct
        [ DVString (TE.encodeUtf8 name)
        , DVArray "(us)"
            [ DVStruct [DVUInt 0, DVString g]
            | g <- globs pat
            ]
        ]
    | (name, pat) <- fs
    ]

globs :: T.Text -> [B.ByteString]
globs pat =
  let parts =
        [ TE.encodeUtf8 (T.strip t)
        | t <- T.split (== ';') pat
        , not (T.null (T.strip t))
        ]
  in if null parts then [BC.pack "*"] else parts

filePath :: B.ByteString -> IO FilePath
filePath uri
  | BC.pack "file://" `B.isPrefixOf` uri =
      let rest = B.drop 7 uri
          path =
            if BC.pack "/" `B.isPrefixOf` rest
              then rest
              else B.dropWhile (/= 47) rest
      in case TE.decodeUtf8' (unescapeB path) of
           Left _ -> fail "HsGUI: file dialog URI is not UTF-8"
           Right t -> pure (T.unpack t)
  | otherwise = fail "HsGUI: file dialog returned a non-file URI"

sendCall
  :: CInt -> IORef Word32 -> B.ByteString -> B.ByteString -> B.ByteString
  -> B.ByteString -> [DValue] -> IO Word32
sendCall fd serial path dest iface member body = do
  n <- readIORef serial
  writeIORef serial (n + 1)
  sendBytes fd (encodeCall n path dest iface member body) []
  pure n

waitReply :: CInt -> IORef B.ByteString -> IORef (Maybe InMsg) -> Word32 -> IO InMsg
waitReply fd buf early n = do
  msg <- readMessage fd buf
  if inReply msg == Just n
    then
      if inType msg == 3
        then fail ("HsGUI: " ++ BC.unpack (inError msg))
        else pure msg
    else do
      when (isResponse msg) $ writeIORef early (Just msg)
      waitReply fd buf early n

isResponse :: InMsg -> Bool
isResponse msg =
  inType msg == 4
    && inIface msg == BC.pack "org.freedesktop.portal.Request"
    && inMember msg == BC.pack "Response"

readMessage :: CInt -> IORef B.ByteString -> IO InMsg
readMessage fd buf = do
  hdr <- readExact fd buf 16
  let bodyLen = wordLE hdr 4
      fieldsLen = wordLE hdr 12
      padded = pad (16 + fieldsLen) 8
  rest <- readExact fd buf (padded - 16 + bodyLen)
  case decodeMessage (hdr <> rest) of
    Left err -> fail err
    Right msg -> pure msg

readExact :: CInt -> IORef B.ByteString -> Int -> IO B.ByteString
readExact fd buf n = do
  have <- readIORef buf
  if B.length have >= n
    then do
      let (a, b) = B.splitAt n have
      writeIORef buf b
      pure a
    else do
      chunk <- readSome fd
      when (B.null chunk) $ fail "HsGUI: D-Bus connection closed"
      writeIORef buf (have <> chunk)
      readExact fd buf n

readLine :: CInt -> B.ByteString -> IO (B.ByteString, B.ByteString)
readLine fd acc =
  case B.elemIndex 10 acc of
    Just i -> pure (B.take i acc, B.drop (i + 1) acc)
    Nothing -> do
      chunk <- readSome fd
      when (B.null chunk) $ fail "HsGUI: D-Bus connection closed"
      readLine fd (acc <> chunk)

sanitize :: B.ByteString -> B.ByteString
sanitize name =
  let raw = if B.take 1 name == BC.pack ":" then B.drop 1 name else name
  in B.map (\c -> if c == 46 then 95 else c) raw

hex :: String -> String
hex = concatMap nyb
  where
    nyb c =
      let n = ord c
      in [digit (n `div` 16), digit (n `mod` 16)]
    digit d
      | d < 10 = chr (48 + d)
      | otherwise = chr (65 + d - 10)

hexVal :: Char -> Maybe Int
hexVal c
  | c >= '0' && c <= '9' = Just (ord c - 48)
  | c >= 'a' && c <= 'f' = Just (ord c - 87)
  | c >= 'A' && c <= 'F' = Just (ord c - 55)
  | otherwise = Nothing

split :: Char -> String -> [String]
split _ "" = []
split c s =
  let (a, b) = break (== c) s
  in a : case b of
       [] -> []
       _ : rest -> split c rest

unescape :: String -> String
unescape "" = ""
unescape ('%' : a : b : rest) =
  case (hexVal a, hexVal b) of
    (Just x, Just y) -> chr (x * 16 + y) : unescape rest
    _ -> '%' : unescape (a : b : rest)
unescape (c : rest) = c : unescape rest

unescapeB :: B.ByteString -> B.ByteString
unescapeB bs = B.pack (map (fromIntegral . ord) (unescape (BC.unpack bs)))

wordLE :: B.ByteString -> Int -> Int
wordLE bs i =
  fromIntegral (B.index bs i)
    + fromIntegral (B.index bs (i + 1)) * 256
    + fromIntegral (B.index bs (i + 2)) * 65536
    + fromIntegral (B.index bs (i + 3)) * 16777216

pad :: Int -> Int -> Int
pad n a =
  let m = n `mod` a
  in if m == 0 then n else n + (a - m)
