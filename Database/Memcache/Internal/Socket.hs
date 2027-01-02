{-# LANGUAGE CApiFFI           #-}
{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_HADDOCK not-home #-}

{-|
Module      : Database.Memcache.Internal.Socket
Description : Meta Text protocol socket handling
Copyright   : (c) David Terei, 2016
License     : BSD
Maintainer  : code@davidterei.com
Stability   : internal
Portability : GHC

This module is internal: it isn't covered by the PVP, and may change in any
release.

Low-level connections, replies, and request encoders for Memcached's Meta Text
protocol. Authentication uses the text auth-file command.
-}
module Database.Memcache.Internal.Socket (
        -- * Types
        ArithMode(..), Connection, Response(..), StoreMode(..), Transport(..),
        WireKey(..), crlf,

        -- * Operations
        newConnection, newConnectionWith, bufferedRecv, closeConnection, checkIdle,
        isReadable, waitReadable,
        sendRaw, sendRequests,
        recvLine, recvRawUntil, recvResponse,
        Partial, responseLength, recvMore, takeResponse,

        -- * Response readers
        responseStatus, responseCas, responseFlags, responseNumber,

        -- * Constructors
        encodeKey, getRequest, getManyRequest, gatRequest, touchRequest,
        storeRequest, setManyRequest, arithmeticRequest, deleteRequest,
        deleteManyRequest, flushRequest, versionRequest, modifyRequest,
        statsRequest, quitRequest, authRequest, noOpRequest
    ) where

import           Database.Memcache.Errors
import           Database.Memcache.Types
import           Database.Memcache.Util    (maxValueLength, readDecimal)

import           Control.Concurrent        (threadWaitReadSTM)
import           Data.ByteString           (ByteString)
import qualified Data.ByteString           as B
import qualified Data.ByteString.Base64    as Base64
import           Data.ByteString.Builder   (Builder, byteString, intDec, word32Dec, word64Dec)
import           Data.ByteString.Builder.Extra (byteStringCopy, smallChunkSize, toLazyByteStringWith,
                                                untrimmedStrategy)
import qualified Data.ByteString.Char8     as C
import qualified Data.ByteString.Internal  as BI
import qualified Data.ByteString.Lazy      as BL
import           Data.Char                 (toLower)
import           Data.IORef
import           Data.List                 (find, isInfixOf)
import           Data.Maybe                (fromMaybe, listToMaybe)
import           Data.Word                 (Word64, Word8)
import           Foreign.ForeignPtr        (withForeignPtr)
import           Foreign.Ptr               (Ptr, castPtr)
import           GHC.Conc                  (STM, atomically, orElse)
import           GHC.ForeignPtr            (mallocPlainForeignPtrBytes)
import qualified Network.Socket            as N
import qualified Network.Socket.ByteString as N
import           UnliftIO.Exception        (bracket, throwIO)
#if !defined(mingw32_HOST_OS)
import           Data.Bits                 ((.|.))
import           Foreign.C.Error           (eAGAIN, eINTR, eWOULDBLOCK, errnoToIOError, getErrno,
                                            throwErrnoIfMinus1Retry)
import           Foreign.C.Types           (CChar, CInt (..), CShort (..), CSize (..), CULong (..))
import           Foreign.Marshal.Alloc     (allocaBytes)
import           Foreign.Storable          (pokeByteOff)
import           System.Posix.Types        (CSsize (..))
#endif

-- | A connected Memcached socket, the transport that carries bytes over it,
-- and the receive buffer.
data Connection = Connection N.Socket Transport (IORef ByteString)

-- | How a connection sends, receives and closes: on its socket directly, or
-- through a layer over the socket.
data Transport = Transport
  -- | Send the requests, in order.
  { transportSend :: [ByteString] -> IO ()
  -- | Receive at most the given number of bytes, if the transport can limit
  -- them, or none once the peer has closed the connection.
  , transportRecv :: Int -> IO ByteString
  -- | Whether there are bytes to receive that the transport has already taken
  -- from the socket.
  , transportPending :: IO Bool
  -- | Receive once towards what 'transportRecv' gives only whole, such as a TLS
  -- record. Gives how many bytes came, and whether all of it has come, or no
  -- more will.
  , transportGather :: IO (Int, Bool)
  -- | Close the connection and its socket. It mustn't block or throw: the
  -- pool closes connections with exceptions masked.
  , transportClose :: IO ()
  }

-- | A decoded Meta Text response.
data Response = Response
  -- | The response code, such as @VA@ or @HD@.
  { responseCode :: ByteString
  -- | Tokens following the response code. As in memcached, only spaces
  -- separate tokens, so a token can contain other whitespace bytes, such as
  -- a tab or 0xa0.
  , responseTokens :: [ByteString]
  -- | The response value, when the response contains one.
  , responseValue :: ByteString
  } deriving (Eq, Show)

-- | Create a connection wrapper around a socket.
--
-- This doesn't check the server's version. Connections that
-- "Database.Memcache.Internal.Server" makes are checked, and refuse a server
-- older than memcached 1.6.10; a connection made here directly is not, so
-- check the server's version before sending it 'storeRequest',
-- 'setManyRequest' or 'modifyRequest'.
newConnection :: N.Socket -> IO Connection
newConnection s = do
  recv <- bufferedRecv (N.recvBuf s)
  newConnectionWith s Transport
    { transportSend = N.sendAll s . B.concat
    , transportRecv = recv
    , transportPending = return False
    , transportGather = return (0, True)
    , transportClose = N.close s
    }

-- | A transport's receive, from a function that receives at most the given
-- number of bytes into a buffer and returns how many it received, 0 once the
-- peer has closed the connection. A receive of at most 16 KiB goes into a
-- buffer kept for every call, and is copied out; a larger one, into a buffer
-- of its own.
bufferedRecv :: (Ptr Word8 -> Int -> IO Int) -> IO (Int -> IO ByteString)
bufferedRecv recvInto = do
  scratch <- mallocPlainForeignPtrBytes minRecvSize
  return $ \n -> if n > minRecvSize
    then BI.createAndTrim n (`recvInto` n)
    else withForeignPtr scratch $ \p -> do
      got <- recvInto p n
      B.packCStringLen (castPtr p, got)

-- | Like 'newConnection', but sending and receiving through the given
-- transport, which runs over the socket and closes it. 'checkIdle' still
-- looks at the socket itself, so it can't see bytes the transport has read
-- but not yet returned.
newConnectionWith :: N.Socket -> Transport -> IO Connection
newConnectionWith s transport = Connection s transport <$> newIORef B.empty

-- | Close the connection and its socket.
closeConnection :: Connection -> IO ()
closeConnection (Connection _ transport _) = transportClose transport

-- | Check, without waiting, that the connection is as a finished exchange
-- leaves it: everything the server sent has been read, and the server hasn't
-- closed the connection. Throws as reading from it would, if the server has
-- closed it ('UnexpectedEOF') or reset it (an
-- t'Control.Exception.IOException'), and throws 'UnexpectedResponse' if bytes
-- are waiting to be read, which would be taken as the reply to the next
-- request. Over TLS, memcached sends a @close_notify@ alert before it closes
-- the connection, so then this throws 'UnexpectedResponse' rather than
-- 'UnexpectedEOF'.
--
-- Use it on a connection taken from a pool before sending a request that
-- mustn't be sent twice. memcached closes idle connections when it restarts
-- or after @-o idle_timeout@, and a request sent on one of those never
-- reaches it but fails as if it might have, with 'UnexpectedEOF'. It costs a
-- system call, and it can't see a connection that the network dropped
-- without telling either end, or one the server closes after the check.
-- On Windows it only checks the bytes already read from the socket.
checkIdle :: Connection -> IO ()
checkIdle (Connection s _ ref) = do
  buffered <- readIORef ref
  waiting <- if B.null buffered then peekSocket s else return (Just (B.length buffered))
  case waiting of
    Nothing -> return ()
    Just 0 -> throwIO eofError
    Just _ -> throwIO $ ProtocolError UnexpectedResponse
      { protocolError = "Expected no data on an idle connection" }

-- | Look, without waiting or taking anything, at what the socket has received:
-- 'Nothing' if nothing, @Just 0@ if the peer has closed the connection, and
-- otherwise how many bytes are waiting (here at most 1). Throws the error of a
-- connection that was reset.
peekSocket :: N.Socket -> IO (Maybe Int)
#if defined(mingw32_HOST_OS)
-- Windows has no MSG_DONTWAIT, so there is no look that can't wait.
peekSocket _ = return Nothing
#else
peekSocket s = N.withFdSocket s $ \fd -> allocaBytes 1 $ \buffer -> peekInto fd buffer
  where
    peekInto fd buffer = do
      n <- c_recv fd buffer 1 (msgPeek .|. msgDontWait)
      if n >= 0 then return (Just (fromIntegral n)) else getErrno >>= failed fd buffer
    failed fd buffer errno
      | errno == eINTR = peekInto fd buffer
      | errno == eAGAIN || errno == eWOULDBLOCK = return Nothing
      | otherwise = throwIO (errnoToIOError "recv" errno Nothing Nothing)

foreign import ccall unsafe "recv"
  c_recv :: CInt -> Ptr CChar -> CSize -> CInt -> IO CSsize

foreign import capi unsafe "sys/socket.h value MSG_PEEK" msgPeek :: CInt

foreign import capi unsafe "sys/socket.h value MSG_DONTWAIT" msgDontWait :: CInt
#endif

-- | Whether 'recvMore' has something to receive, if only that the connection
-- is broken. Unlike a peek, this leaves the error of a broken connection for
-- 'recvMore' to throw. Not for Windows, where it is always 'False'.
isReadable :: Connection -> IO Bool
#if defined(mingw32_HOST_OS)
isReadable _ = return False
#else
isReadable (Connection s transport _) = do
  pending <- transportPending transport
  if pending then return True else N.withFdSocket s $ \fd -> allocaBytes 8 $ \pollfd -> do
    -- A struct pollfd: the descriptor, then the events to look for.
    pokeByteOff pollfd 0 fd
    pokeByteOff pollfd 4 pollIn
    (> 0) <$> throwErrnoIfMinus1Retry "poll" (c_poll pollfd 1 0)

foreign import capi unsafe "poll.h poll"
  c_poll :: Ptr () -> CULong -> CInt -> IO CInt

foreign import capi unsafe "poll.h value POLLIN" pollIn :: CShort
#endif

-- | Wait until one of the connections' sockets has something to receive, or
-- the transaction succeeds.
waitReadable :: [Connection] -> STM () -> IO ()
waitReadable connections other = bracket (mapM register connections) (mapM_ snd) $
    atomically . foldr (orElse . fst) other
  where
    register (Connection s _ _) = N.withFdSocket s (threadWaitReadSTM . fromIntegral)

-- | Send a request on the connection.
sendRaw :: Connection -> ByteString -> IO ()
sendRaw connection request = sendRequests connection [request]

-- | Send requests on the connection, in order. A transport may use the
-- boundaries between them: over TLS, each record holds whole requests or part
-- of just one.
sendRequests :: Connection -> [ByteString] -> IO ()
sendRequests (Connection _ transport _) = transportSend transport

-- | Receive and decode one Meta Text response.
--
-- A @VA@ reply's value is read if it is at most 1 GiB long, the longest value
-- the operations in "Database.Memcache.Client" send; no memcached server can
-- store a value that long. A reply that claims a longer value throws
-- 'BadLength' before any of the value is read, as does one whose length is
-- missing or malformed.
recvResponse :: Connection -> IO Response
recvResponse s = go Nothing
  where
    -- Not with 'recvMore': a thread of tls's own may still be receiving after
    -- the handshake, and would take the first record.
    go partial = takeResponse s partial >>= either (\partial' -> readChunk (missing partial') s >> go partial') return

-- | A response with a value, of which only part has come: its length, tokens,
-- the value so far, last piece first, and how many of its bytes are still to
-- come.
data Partial = Partial !Int [ByteString] [ByteString] !Int

-- | The length of the whole response.
responseLength :: Partial -> Int
responseLength (Partial len _ _ _) = len

-- | How many bytes of the value are still to come, if known.
missing :: Maybe Partial -> Int
missing = maybe 0 (\(Partial _ _ _ size) -> size)

-- | Receive more of a response, once, and give how many bytes came. If the
-- connection 'isReadable', this doesn't wait, except over TLS after a record
-- without data, for the next one.
recvMore :: Connection -> Maybe Partial -> IO Int
recvMore s@(Connection _ transport _) partial = do
  (gathered, whole) <- transportGather transport
  given <- if whole then readChunk (missing partial) s else return 0
  -- A record's bytes count as they come, and not again once it is whole.
  return (if gathered > 0 then gathered else given)

-- | Decode a response as 'recvResponse' does, from the bytes received already
-- and the part that came before them. If they don't hold all of it, gives the
-- part that has come, to go on from after 'recvMore'.
takeResponse :: Connection -> Maybe Partial -> IO (Either (Maybe Partial) Response)
takeResponse s partial = case partial of
  Nothing -> takeLine s >>= maybe (return (Left Nothing)) start
  Just (Partial len tokens pieces size) -> do
    buffer <- readBuffer s
    let (piece, rest) = B.splitAt size buffer
        left = size - B.length piece
    writeBuffer s rest
    trailer <- if left > 0 then return Nothing else takeLine s
    case trailer of
      Nothing -> return $ Left $ Just $ Partial len tokens (piece : pieces) left
      Just "\r" -> return $ Right $ Response "VA" tokens (B.concat (reverse (piece : pieces)))
      Just _ -> throwIO $ ProtocolError BadLength { protocolError = "value is not followed by an empty line" }
  where
    start line = case splitTokens line of
      [] -> throwIO $ ProtocolError UnknownPkt { protocolError = "" }
      "VA" : tokens -> do
        size <- parseLength (fromMaybe "" (listToMaybe tokens))
        -- The line has lost its line feed, and CRLF comes after the value.
        takeResponse s (Just (Partial (B.length line + 1 + size + 2) tokens [] size))
      code : tokens -> return $ Right $ Response code tokens B.empty

    -- The value is read as it arrives, at most 64 KiB at a time, so the memory
    -- it takes grows with the bytes that arrive, not with the length claimed.
    parseLength x = case readDecimal x of
      Just n | n <= maxValueLength -> return n
      _ -> throwIO $ ProtocolError BadLength { protocolError = "invalid value length" }

    -- Split the line as memcached does: on spaces alone, after removing the
    -- CR that 'recvLine' leaves on it. 'C.words' would also split on tabs
    -- and on byte 0xa0, which a key the server echoes can contain: it is
    -- part of many UTF-8 characters, such as U+00E0 (C3 A0).
    splitTokens line =
      filter (not . B.null) (C.split ' ' (fromMaybe line (B.stripSuffix "\r" line)))

-- | Convert a response code and tokens to the corresponding status, or throw
-- for an error reply. @SERVER_ERROR@ and @CLIENT_ERROR@ throw an 'OpError'
-- when their text names a status, such as 'ErrValueTooLarge', and otherwise
-- 'ServerError' and 'BadCommand', with the text as the message. @ERROR@,
-- which memcached sends for a command it doesn't know, throws 'UnknownOp',
-- with the whole line as the message, such as @\"ERROR\"@. The exception is
-- @ERROR Too many open connections@, which memcached sends to a new
-- connection, and then closes it, when it is at its connection limit
-- (@-c@): it throws 'ServerError', with the text after @ERROR@ as the
-- message, so that "Database.Memcache.Internal.Cluster" counts it against
-- the server, as it does a refused connection. Any other code this doesn't
-- know throws 'UnknownStatus'.
responseStatus :: Response -> IO Status
responseStatus (Response code tokens _) = case code of
  "VA"           -> return NoError
  "HD"           -> return NoError
  "EN"           -> return ErrKeyNotFound
  "NF"           -> return ErrKeyNotFound
  "EX"           -> return ErrKeyExists
  "NS"           -> return ErrItemNotStored
  "ST"           -> return NoError
  "STORED"       -> return NoError
  "VERSION"      -> return NoError
  "STAT"         -> return NoError
  "OK"           -> return NoError
  "END"          -> return NoError
  "MN"           -> return NoError
  "SERVER_ERROR" -> serverFailure
  "CLIENT_ERROR" -> clientFailure
  "ERROR"
    | message == connectionLimit -> throwIO $ ProtocolError ServerError { protocolError = message }
    | otherwise -> throwIO $ ProtocolError UnknownOp { protocolError = line }
  _              -> throwIO $ ProtocolError UnknownStatus { protocolError = C.unpack code }
  where
    message = C.unpack $ C.unwords tokens
    line = C.unpack $ C.unwords (code : tokens)

    -- What memcached sends after ERROR at its connection limit. It is
    -- matched exactly, as other servers may send text after ERROR for a
    -- command they don't know.
    connectionLimit = "Too many open connections"

    -- Meta Text reports these as free-form error text where the binary
    -- protocol had dedicated status codes; match them back so callers keep
    -- seeing 'OpError' rather than an opaque protocol failure. memcached
    -- capitalises some of its out-of-memory errors, such as "Out of memory
    -- during read", so that match ignores case.
    serverFailure
      | "object too large" `isInfixOf` message = throwStatus ErrValueTooLarge
      | "out of memory"    `isInfixOf` map toLower message = throwStatus ErrOutOfMemory
      | otherwise = throwIO $ ProtocolError ServerError { protocolError = message }

    clientFailure
      | "non-numeric" `isInfixOf` message = throwStatus ErrValueNonNumeric
      | otherwise = throwIO $ ProtocolError BadCommand { protocolError = message }

-- | Extract the CAS version from a response, or zero when absent or invalid.
responseCas :: Response -> Version
responseCas = tokenNumber "c" . responseTokens

-- | Extract the flags from a response, or zero when absent or invalid.
responseFlags :: Response -> Flags
responseFlags = tokenNumber "f" . responseTokens

-- | Parse the numeric value in a response, or zero when it is absent or invalid.
responseNumber :: Response -> Word64
responseNumber = fromMaybe 0 . readDecimal . responseValue

tokenNumber :: (Integral a, Bounded a) => ByteString -> [ByteString] -> a
tokenNumber prefix xs = fromMaybe 0 $ do
  token <- find (B.isPrefixOf prefix) xs
  readDecimal (B.drop (B.length prefix) token)

-- | Longest response line accepted before assuming the stream is desynchronised.
maxLineLength :: Int
maxLineLength = 8 * 1024

-- | Receive one CRLF-terminated line, without the line-feed byte.
recvLine :: Connection -> IO ByteString
recvLine s = takeLine s >>= maybe (readChunk 0 s >> recvLine s) return

-- | Take a line as 'recvLine' does, if all of it has been received already.
takeLine :: Connection -> IO (Maybe ByteString)
takeLine s = do
  buffer <- readBuffer s
  case B.elemIndex 10 buffer of
    Just i -> writeBuffer s (B.drop (i + 1) buffer) >> return (Just (B.take i buffer))
    Nothing
      | B.length buffer > maxLineLength ->
        throwIO $ ProtocolError BadLength { protocolError = "response line too long" }
      | otherwise -> return Nothing

-- | Receive through the first occurrence of a delimiter, including it. Throws
-- 'BadLength' once it has read more than 1 MiB without the delimiter.
recvRawUntil :: ByteString -> Connection -> IO ByteString
recvRawUntil end s = go B.empty
  where
    go acc = do
      buffer <- readBuffer s
      let combined = acc <> buffer
      case B.breakSubstring end combined of
        (before, rest) | not (B.null rest) -> do
          writeBuffer s (B.drop (B.length end) rest)
          return (before <> end)
        _ | B.length combined > maxRawLength ->
            throwIO $ ProtocolError BadLength { protocolError = "response too long" }
          | otherwise -> writeBuffer s B.empty >> readChunk 0 s >> go combined

-- | 'recvRawUntil' gives up once it has read more than this without its
-- delimiter. ElastiCache discovery reads its cluster configuration with it,
-- which lists each node as a host name (at most 253 bytes), an IP address and
-- a port: at most about 300 bytes a node, so this holds over 3,000 nodes.
-- ElastiCache allows 60 nodes in a Memcached cluster unless that quota is
-- raised. A node can take as little as a few bytes, though, so discovery also
-- refuses a configuration that lists more than 1,000 nodes (@maxNodes@ in
-- "Database.Memcache.ElastiCacheClient"): that limit, not this one, bounds
-- the servers it makes.
maxRawLength :: Int
maxRawLength = 1024 * 1024

readChunk :: Int -> Connection -> IO Int
readChunk n (Connection _ transport ref) = do
  chunk <- transportRecv transport (max minRecvSize (min maxRecvSize n))
  if B.null chunk then throwIO eofError else modifyIORef' ref (<> chunk)
  return (B.length chunk)

-- | Smallest single receive.
minRecvSize :: Int
minRecvSize = 16 * 1024

-- | Largest single receive. A receive of more than 'minRecvSize' allocates a
-- buffer of the full requested size, so asking for the whole remainder of a
-- large value turns reading it into quadratic allocation.
maxRecvSize :: Int
maxRecvSize = 64 * 1024

readBuffer :: Connection -> IO ByteString
readBuffer (Connection _ _ ref) = readIORef ref

writeBuffer :: Connection -> ByteString -> IO ()
writeBuffer (Connection _ _ ref) = writeIORef ref

eofError :: MemcacheError
eofError = ProtocolError UnexpectedEOF { protocolError = "" }

-- | A key encoded for the Meta Text wire protocol.
data WireKey = WireKey
  -- | The bytes sent as the key.
  { wireKey :: !ByteString
  -- | Whether the key uses the protocol's base64 binary-key mode.
  , wireB64 :: !Bool
  } deriving (Eq, Show)

-- | Encode a key, using base64 when it contains protocol-invalid bytes.
encodeKey :: Key -> Either ClientError WireKey
encodeKey key
  | B.null key = Left (InvalidKey "empty key")
  | B.length key > 250 = Left (InvalidKey "key exceeds 250 bytes")
  | B.length wire > 250 = Left (InvalidKey "encoded key exceeds 250 bytes")
  | otherwise = Right (WireKey wire b64)
  where
    b64 = B.any (\c -> c <= 0x20 || c == 0x7f) key
    wire = if b64 then Base64.encode key else key

keyArgs :: WireKey -> ByteString
keyArgs (WireKey wire b64) = wire <> if b64 then " b" else B.empty

keyFlag :: WireKey -> ByteString
keyFlag (WireKey _ b64) = if b64 then " b" else B.empty

-- | Write a request that carries a value or a number into one buffer. The
-- value is copied once (each strict 'ByteString' append copies both sides, so
-- a value at the end of a chain of appends is copied once per piece before
-- it), and numbers are written in place rather than through 'show'. The size
-- is the length of the request's key and value. Values go in with
-- 'byteStringCopy', as 'byteString' would add a large one as a chunk of its
-- own for 'BL.toStrict' to copy again. Inlined so the pieces are written
-- directly instead of first being allocated as closures.
--
-- Requests with neither keep plain appends, which are cheaper for a few short
-- strings than running a 'Builder'.
render :: Int -> Builder -> ByteString
{-# INLINE render #-}
render size = BL.toStrict . toLazyByteStringWith strategy BL.empty
  where strategy = untrimmedStrategy (size + requestHeadroom) smallChunkSize

-- | Room for everything in a request besides its key and value: the command,
-- its meta flags and up to four numbers of at most 20 digits. Room left over
-- stays with the request rather than being trimmed off by another copy. A
-- request that needed more would still be encoded correctly, but copied once
-- more.
requestHeadroom :: Int
requestHeadroom = 128

-- | A piece of a request. Fixed pieces are 'ByteString' literals passed
-- through this rather than 'Builder' literals, which are encoded a character
-- at a time and measured noticeably slower.
bytes :: ByteString -> Builder
bytes = byteString

-- | CRLF used to terminate Meta Text requests.
crlf :: ByteString
crlf = "\r\n"

-- | Meta Text storage operation.
data StoreMode
  -- | Store whether or not the key exists.
  = Set
  -- | Store only when the key does not exist.
  | Add
  -- | Store only when the key exists.
  | Replace
  -- | Add bytes to the end of an existing value.
  | Append
  -- | Add bytes to the beginning of an existing value.
  | Prepend
  deriving (Eq, Show)

-- | Meta Text arithmetic operation.
data ArithMode
  -- | Increment a numeric value.
  = Incr
  -- | Decrement a numeric value.
  | Decr
  deriving (Eq, Show)

storeMode :: StoreMode -> ByteString
storeMode Set = "S"
storeMode Add = "E"
storeMode Replace = "R"
storeMode Append = "A"
storeMode Prepend = "P"

arithMode :: ArithMode -> ByteString
arithMode Incr = "I"
arithMode Decr = "D"

cmdMetaGet, cmdMetaSet, cmdMetaDelete, cmdMetaArith, cmdMetaNoOp :: ByteString
cmdMetaGet = "mg"
cmdMetaSet = "ms"
cmdMetaDelete = "md"
cmdMetaArith = "ma"
cmdMetaNoOp = "mn"

cmdFlush, cmdVersion, cmdQuit, cmdStats, cmdSet :: ByteString
cmdFlush = "flush_all"
cmdVersion = "version"
cmdQuit = "quit"
cmdStats = "stats"
cmdSet = "set"

cas :: Maybe Version -> Builder
cas = maybe mempty (\n -> bytes " C" <> word64Dec n)

-- | Encode a get request for one key.
getRequest :: WireKey -> ByteString
getRequest key = cmdMetaGet <> " " <> keyArgs key <> " v f c" <> crlf

-- | Encode a get request for a pipelined batch. It is 'getRequest' plus the
-- @q@ flag, so a miss gets no reply, and the given opaque as the @O@ flag,
-- which memcached copies into the reply so that it can be matched to its
-- request.
getManyRequest :: WireKey -> Int -> ByteString
getManyRequest key opaque = render (B.length (wireKey key)) $
  bytes cmdMetaGet <> bytes " " <> bytes (keyArgs key) <> bytes " v f c q O" <> intDec opaque
  <> bytes crlf

-- | Encode a get-and-touch request.
gatRequest :: WireKey -> Expiration -> ByteString
gatRequest key expiry = render (B.length (wireKey key)) $
  bytes cmdMetaGet <> bytes " " <> bytes (keyArgs key) <> bytes " v f c T" <> word32Dec expiry
  <> bytes crlf

-- | Encode a touch request.
touchRequest :: WireKey -> Expiration -> ByteString
touchRequest key expiry = render (B.length (wireKey key)) $
  bytes cmdMetaGet <> bytes " " <> bytes (keyArgs key) <> bytes " T" <> word32Dec expiry
  <> bytes " c" <> bytes crlf

-- | Encode a storage request.
--
-- Send this only to memcached 1.6.10 or later. Older servers reject it without
-- reading the value, and then run the value's bytes as commands. Connections
-- that "Database.Memcache.Internal.Server" makes check the server's version,
-- but a connection made with 'newConnection' directly does not.
--
-- Nor send it with a value longer than 1 GiB, more than any memcached server
-- can store: from 2147483646 bytes, every memcached release up to 1.6.45 runs
-- the value's bytes as commands. The operations in "Database.Memcache.Client"
-- check the length before sending anything, but this encodes a value of any
-- length.
storeRequest :: StoreMode -> WireKey -> Value -> Flags -> Expiration -> Maybe Version -> ByteString
storeRequest mode key value flags expiry version = render (B.length (wireKey key) + B.length value) $
  bytes cmdMetaSet <> bytes " " <> bytes (wireKey key) <> bytes " " <> intDec (B.length value)
  <> bytes " F" <> word32Dec flags <> bytes " T" <> word32Dec expiry <> cas version
  <> bytes " M" <> bytes (storeMode mode) <> bytes (keyFlag key) <> bytes " c"
  <> bytes crlf <> byteStringCopy value <> bytes crlf

-- | Encode a set request for a pipelined batch. It is 'storeRequest' in 'Set'
-- mode without a CAS, plus the given opaque as the @O@ flag, which memcached
-- copies into the reply so that it can be matched to its request.
--
-- Send this only to memcached 1.6.10 or later. Older servers reject it without
-- reading the value, and then run the value's bytes as commands. Connections
-- that "Database.Memcache.Internal.Server" makes check the server's version,
-- but a connection made with 'newConnection' directly does not.
--
-- Nor send it with a value longer than 1 GiB, more than any memcached server
-- can store: from 2147483646 bytes, every memcached release up to 1.6.45 runs
-- the value's bytes as commands. The operations in "Database.Memcache.Client"
-- check the length before sending anything, but this encodes a value of any
-- length.
setManyRequest :: WireKey -> Value -> Flags -> Expiration -> Int -> ByteString
setManyRequest key value flags expiry opaque = render (B.length (wireKey key) + B.length value) $
  bytes cmdMetaSet <> bytes " " <> bytes (wireKey key) <> bytes " " <> intDec (B.length value)
  <> bytes " F" <> word32Dec flags <> bytes " T" <> word32Dec expiry
  <> bytes " M" <> bytes (storeMode Set) <> bytes (keyFlag key) <> bytes " c O" <> intDec opaque
  <> bytes crlf <> byteStringCopy value <> bytes crlf

-- | Encode an increment or decrement request. Given an initial value and an
-- expiration, the request asks the server to create a missing key with them.
arithmeticRequest :: ArithMode -> WireKey -> Delta -> Maybe (Initial, Expiration) -> Maybe Version -> ByteString
arithmeticRequest mode key delta create version = render (B.length (wireKey key)) $
  bytes cmdMetaArith <> bytes " " <> bytes (keyArgs key) <> bytes " D" <> word64Dec delta
  <> cas version <> bytes " M" <> bytes (arithMode mode) <> bytes " v c"
  <> (case create of
        Nothing -> mempty
        Just (initial, expiry) -> bytes " N" <> word32Dec expiry <> bytes " J" <> word64Dec initial)
  <> bytes crlf

-- | Encode an append or prepend request.
--
-- Send this only to memcached 1.6.10 or later. Older servers reject it without
-- reading the value, and then run the value's bytes as commands. Connections
-- that "Database.Memcache.Internal.Server" makes check the server's version,
-- but a connection made with 'newConnection' directly does not.
--
-- Nor send it with a value longer than 1 GiB, more than any memcached server
-- can store: from 2147483646 bytes, every memcached release up to 1.6.45 runs
-- the value's bytes as commands. The operations in "Database.Memcache.Client"
-- check the length before sending anything, but this encodes a value of any
-- length.
modifyRequest :: StoreMode -> WireKey -> Value -> Maybe Version -> ByteString
modifyRequest mode key value version = render (B.length (wireKey key) + B.length value) $
  bytes cmdMetaSet <> bytes " " <> bytes (wireKey key) <> bytes " " <> intDec (B.length value)
  <> bytes " M" <> bytes (storeMode mode) <> bytes (keyFlag key) <> cas version <> bytes " c"
  <> bytes crlf <> byteStringCopy value <> bytes crlf

-- | Encode a delete request.
deleteRequest :: WireKey -> Maybe Version -> ByteString
deleteRequest key Nothing = cmdMetaDelete <> " " <> keyArgs key <> crlf
deleteRequest key version = render (B.length (wireKey key)) $
  bytes cmdMetaDelete <> bytes " " <> bytes (keyArgs key) <> cas version <> bytes crlf

-- | Encode a delete request for a pipelined batch. It is 'deleteRequest'
-- without a CAS, plus the given opaque as the @O@ flag, which memcached copies
-- into the reply so that it can be matched to its request.
deleteManyRequest :: WireKey -> Int -> ByteString
deleteManyRequest key opaque = render (B.length (wireKey key)) $
  bytes cmdMetaDelete <> bytes " " <> bytes (keyArgs key) <> bytes " O" <> intDec opaque <> bytes crlf

-- | Encode a flush request, optionally delayed until the given expiration.
flushRequest :: Maybe Expiration -> ByteString
flushRequest Nothing = cmdFlush <> crlf
flushRequest (Just expiry) = render 0 $ bytes cmdFlush <> bytes " " <> word32Dec expiry <> bytes crlf

-- | Encode a version request.
versionRequest, quitRequest :: ByteString
versionRequest = cmdVersion <> crlf
quitRequest = cmdQuit <> crlf

-- | Encode a stats request, optionally scoped to a key.
statsRequest :: Maybe Key -> ByteString
statsRequest Nothing = cmdStats <> crlf
statsRequest (Just key) = cmdStats <> " " <> key <> crlf

-- | Encode the text auth-file request, authenticating using the value as its
-- space-separated credentials.
authRequest :: Value -> ByteString
authRequest value = render (B.length value) $
  bytes cmdSet <> bytes " auth 0 0 " <> intDec (B.length value)
  <> bytes crlf <> byteStringCopy value <> bytes crlf

-- | Encode a Meta Text no-op request.
noOpRequest :: ByteString
noOpRequest = cmdMetaNoOp <> crlf
