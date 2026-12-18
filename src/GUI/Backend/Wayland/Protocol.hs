{-# LANGUAGE NoOverloadedStrings #-}
module GUI.Backend.Wayland.Protocol
  ( Conn
  , EventDef (..)
  , connectConn
  , closeConn
  , allocId
  , register
  , forget
  , sendReq
  , sendReqFds
  , sendBind
  , sendPool
  , sync
  , pumpOnce
  , setWakePipe
  ) where

import Control.Monad (when)
import qualified Data.ByteString as B
import Data.IORef
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import Data.Word
import Foreign.C.Types (CInt)
import GUI.Backend.Wayland.Socket
import GUI.Backend.Wayland.Wire

data EventDef = EventDef [ArgType] ([WireVal] -> IO ())

data Conn = Conn
  { connFd :: !CInt
  , connNext :: !(IORef Word32)
  , connObjs :: !(IORef (IntMap [EventDef]))
  , connIn :: !(IORef B.ByteString)
  , connFds :: !(IORef [CInt])
  , connWakeRd :: !(IORef (Maybe CInt))
  , connWakeAct :: !(IORef (IO ()))
  }

connectConn :: IO Conn
connectConn = do
  fd <- connectDisplay
  next <- newIORef 2
  objs <- newIORef IM.empty
  buf <- newIORef B.empty
  fds <- newIORef []
  wakeRd <- newIORef Nothing
  wakeAct <- newIORef (pure ())
  pure Conn
    { connFd = fd
    , connNext = next
    , connObjs = objs
    , connIn = buf
    , connFds = fds
    , connWakeRd = wakeRd
    , connWakeAct = wakeAct
    }

setWakePipe :: Conn -> CInt -> IO () -> IO ()
setWakePipe conn fd act = do
  writeIORef (connWakeRd conn) (Just fd)
  writeIORef (connWakeAct conn) act

closeConn :: Conn -> IO ()
closeConn conn = closeFd (connFd conn)

allocId :: Conn -> IO Word32
allocId conn = do
  n <- readIORef (connNext conn)
  writeIORef (connNext conn) (n + 1)
  pure n

register :: Conn -> Word32 -> [EventDef] -> IO ()
register conn obj evs =
  modifyIORef' (connObjs conn) (IM.insert (fromIntegral obj) evs)

forget :: Conn -> Word32 -> IO ()
forget conn obj =
  modifyIORef' (connObjs conn) (IM.delete (fromIntegral obj))

sendReq :: Conn -> Word32 -> Word16 -> [OutArg] -> IO ()
sendReq conn obj opcode args =
  sendBytes (connFd conn) (encodeMsg obj opcode args) []

-- create_pool carries its fd out of band. The byte message is new_id and size.
sendReqFds :: Conn -> Word32 -> Word16 -> [OutArg] -> [CInt] -> IO ()
sendReqFds conn obj opcode args fds =
  sendBytes (connFd conn) (encodeMsg obj opcode args) fds

sendBind :: Conn -> Word32 -> Word32 -> B.ByteString -> Word32 -> Word32 -> IO ()
sendBind conn registry name iface version newId =
  sendBytes (connFd conn) (encodeBind registry name iface version newId) []

-- Export the fd-bearing send for shm pools.
sendPool :: Conn -> Word32 -> Word32 -> CInt -> Int -> IO ()
sendPool conn shm newId fd size =
  sendReqFds conn shm 0 [OUInt newId, OInt (fromIntegral size)] [fd]

sync :: Conn -> IO ()
sync conn = do
  done <- newIORef False
  cid <- allocId conn
  register conn cid [EventDef [TUInt] (\_ -> writeIORef done True)]
  sendReq conn 1 0 [OUInt cid]
  let wait = do
        ok <- readIORef done
        if ok then pure () else pumpOnce conn >> wait
  wait

pumpOnce :: Conn -> IO ()
pumpOnce conn = do
  got <- drain conn
  rd <- readIORef (connWakeRd conn)
  case rd of
    Nothing -> when (not got) (waitReadable (connFd conn) >> pullSocket conn)
    Just wfd -> do
      act <- readIORef (connWakeAct conn)
      if got
        then do
          (_, wake) <- pollRead (connFd conn) wfd 0
          when wake (takeWake wfd act)
        else do
          (sock, wake) <- pollRead (connFd conn) wfd (-1)
          when wake (takeWake wfd act)
          when sock (pullSocket conn)

-- A byte in the wake pipe is not a display error. Hung up is an empty recv.
takeWake :: CInt -> IO () -> IO ()
takeWake fd act = do
  readByte fd
  act

pullSocket :: Conn -> IO ()
pullSocket conn = do
  (chunk, fds) <- recvBytes (connFd conn)
  when (B.null chunk) $ fail "HsGUI: Wayland display hung up"
  modifyIORef' (connIn conn) (<> chunk)
  modifyIORef' (connFds conn) (++ fds)
  _ <- drain conn
  pure ()

drain :: Conn -> IO Bool
drain conn = go False
  where
    go anyMsg = do
      buf <- readIORef (connIn conn)
      case splitMessage buf of
        Left err -> fail ("HsGUI: " ++ err)
        Right Nothing -> pure anyMsg
        Right (Just (obj, opcode, body, rest)) -> do
          writeIORef (connIn conn) rest
          dispatch conn obj opcode body
          go True

dispatch :: Conn -> Word32 -> Word16 -> B.ByteString -> IO ()
dispatch conn obj opcode body = do
  objs <- readIORef (connObjs conn)
  case IM.lookup (fromIntegral obj) objs of
    Just evs
      | fromIntegral opcode < length evs -> do
          let EventDef types handler = evs !! fromIntegral opcode
          fds <- readIORef (connFds conn)
          case decodeArgs types (map fromIntegral fds) body of
            Left err -> fail ("HsGUI: " ++ err)
            Right (vals, fds', _) -> do
              writeIORef (connFds conn) (map fromIntegral fds')
              handler vals
    _ -> pure ()
