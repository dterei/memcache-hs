{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_HADDOCK not-home #-}

{-|
Module      : Database.Memcache.Internal.Server
Description : Server Handling
Copyright   : (c) David Terei, 2016
License     : BSD
Maintainer  : code@davidterei.com
Stability   : internal
Portability : GHC

This module is internal: it isn't covered by the PVP, and may change in any
release.

Handles the connections between a Memcached client and a single server.

Each new connection is authenticated, when its 'ServerSpec' has credentials,
and then asks the server for its version before it is used. Unless the server
reports memcached 1.6.10 or later, the connection is closed, having sent
nothing but the authentication exchange, when there are credentials, and
@version@, and v'ProtocolError' 'UnknownOp' is thrown (or, for an error reply,
what that reply throws for any request).

Memcached expected errors (part of the protocol) are returned in the Response;
unexpected errors, such as network failures, are thrown as exceptions. The
server's 'failed' timestamp is used by cluster retry handling.
-}
module Database.Memcache.Internal.Server (
      -- * Server
        Server(sid, failed, waiting), serverHost, serverPort, newServerDefault,
        newServerWith, withSocket, close, closeAll,

      -- * Holding connections
        Held(..), tryTakeSocket,

      -- * ServerOptions
        ServerOptions(..), defaultServerOptions
    ) where

import           Database.Memcache.Errors
import           Database.Memcache.Internal.Auth
import           Database.Memcache.Internal.Lookup (Lookup, addressesOf, newLookup)
import           Database.Memcache.Internal.Socket
import           Database.Memcache.Types.Server

import           Control.Monad            (void, when)
import qualified Data.ByteString.Char8    as C
import           Data.Char                (isDigit)
import           Data.Default
import           Data.Hashable
import           Data.IORef
import qualified Data.Pool as P
import           Data.Pool (Pool)
import           Data.Time.Clock          (NominalDiffTime)
import           Database.Memcache.Types  (ServerSpec (..))
import           GHC.Conc                 (atomically, newTVarIO, readTVar, writeTVar)
import           UnliftIO.Exception

import           Network.Socket           (HostName, ServiceName, getAddrInfo)
import qualified Network.Socket           as S

-- | The host the server was configured with, as given in its 'ServerSpec'.
serverHost :: Server -> HostName
serverHost = addr

-- | The port or service name the server was configured with, as given in its
-- 'ServerSpec'.
serverPort :: Server -> ServiceName
serverPort = port

-- | Configurable options when creating a @Server@.
--
-- At the moment, this only applies to the @Pool@ information. This can be expanded in the future.
--
-- The package's bounds allow resource-pool 0.2, and 0.4 or later, but not
-- 0.3. With 0.3, a pool has a stripe for each capability, whatever
-- 'soNumStripes' is, and each stripe holds a share of the connections. A
-- thread takes connections only from its own capability's stripe, so a
-- request could wait for one while other stripes had room, and an operation
-- that holds a connection and asks for another could wait, until it ran out
-- of time, for the one it holds itself.
--
data ServerOptions
  = ServerOptions
  -- | Maximum number of pooled connections per stripe. With resource-pool 0.4
  -- or later, it is split between the stripes instead, and must be at least
  -- 'soNumStripes', or creating the server (and so a client) throws an
  -- @ErrorCall@. Each stripe then holds up to 'soNumResources' divided by
  -- 'soNumStripes', rounded up with 0.4, and rounded down or up with 0.5 so
  -- that the total is 'soNumResources'.
  { soNumResources :: Int
  -- | Number of pool stripes. With resource-pool 0.4 and 0.5.0.0, stripes
  -- beyond the number of capabilities are never used.
  , soNumStripes :: Int
  -- | Connection keep-alive duration.
  , soKeepAlive :: NominalDiffTime
  }

-- | The default server options:
--
-- * 'soNumResources': 4
-- * 'soNumStripes': 1
-- * 'soKeepAlive': 300 seconds
--
-- That is, at most four connections to each server, each closed once it has
-- been idle for 300 seconds.
defaultServerOptions :: ServerOptions
defaultServerOptions = ServerOptions
      { soNumResources = 4
      , soNumStripes = 1
      , soKeepAlive = 300
      }

-- | 'def' is 'defaultServerOptions'.
instance Default ServerOptions where
  def = defaultServerOptions

-- | Create a server using the default socket-pool implementation.
newServerDefault :: ServerOptions -> ServerSpec -> IO Server
newServerDefault = newServerWith newConnection

-- | Like 'newServerDefault', but each new connection is made from its
-- connected socket by the given function, such as
-- 'Database.Memcache.Internal.TLS.connectTLS' for the server's host, rather
-- than by 'newConnection'. It runs within the attempt's time, before the
-- connection authenticates and checks the server's version, and the socket
-- is closed if it throws.
newServerWith :: (S.Socket -> IO Connection) -> ServerOptions -> ServerSpec -> IO Server
newServerWith fromSock serverOptions ServerSpec{..} = do
    fat <- newIORef 0
    gen <- newIORef 0
    pSock <- getNewPool serverOptions
    hl <- newLookup
    waiters <- newTVarIO 0
    return Server
        { sid      = serverHash
        , pool     = pSock
        , addr     = ssHost
        , port     = ssPort
        , auth     = ssAuth
        , failed   = fat
        , generation = gen
        , slotTaken = Nothing
        , waiting = waiters
        , hostLookup = hl
        , fromSocket = fromSock
        }
  where
    serverHash = hash (ssHost, ssPort)


-- | Run a function with access to a pooled server connection. Afterwards the
-- connection goes back to the pool, unless the function threw or 'closeAll'
-- has run since the connection was opened, in which case it is closed. The
-- function is never given a connection opened before the latest 'closeAll'.
withSocket :: Server -> (Connection -> IO a) -> IO a
{-# INLINE withSocket #-}
withSocket svr act = mask $ \restore -> do
    free <- P.tryTakeResource (pool svr)
    (slot, local) <- maybe wait return free
    -- Record that the request has stopped waiting (see 'slotTaken').
    mapM_ (`writeIORef` True) (slotTaken svr)
    held <- hold svr slot local <$> connectionIn slot
      `onException` P.destroyResource (pool svr) local slot
    r <- restore (act (connection held)) `onException` discard held
    giveBack held
    return r
  where
    wait = bracket_ (waiters (+ 1)) (waiters (subtract 1)) (P.takeResource (pool svr))
    waiters f = atomically $ readTVar (waiting svr) >>= \n -> writeTVar (waiting svr) $! f n

    -- The slot's connection, opening one if the slot has none or closing and
    -- replacing one opened before the latest 'closeAll'. 'closeAll' may run
    -- while a connection is being opened, so check the new one too.
    connectionIn slot = do
      held <- readIORef slot
      current <- currentGeneration svr
      case held of
        Just res@(born, _) | born == current -> return res
        _ -> do
          releaseSlot slot
          writeIORef slot Nothing
          res <- connectTagged (generation svr) (hostLookup svr) (fromSocket svr)
            (ServerSpec (addr svr) (port svr) (auth svr))
          writeIORef slot (Just res)
          connectionIn slot

-- | A connection taken from a server's pool. Whoever takes it must give it
-- back or discard it, once, whatever exceptions come first.
data Held = Held
  { connection :: Connection
  , giveBack   :: IO ()
  , discard    :: IO ()
  }

hold :: Server -> Slot -> P.LocalPool Slot -> (Int, Connection) -> Held
hold svr slot local (born, conn) = Held { connection = conn, giveBack = back, discard = destroy }
  where
    destroy = P.destroyResource (pool svr) local slot

    back = do
      stale <- (/= born) <$> currentGeneration svr
      if stale
        then destroy
        else do
          P.putResource local slot
          -- 'closeAll' may have run between the check and the put, and closed
          -- the idle connections before this one was back. If so, close them
          -- again, without letting an exception cut that short.
          raced <- (/= born) <$> currentGeneration svr
          when raced $ uninterruptibleMask_ $ P.destroyAllResources (pool svr)

-- | Take a connection that is open and free, if there is one, without waiting.
-- Mask asynchronous exceptions first.
tryTakeSocket :: Server -> IO (Maybe Held)
tryTakeSocket svr = P.tryTakeResource (pool svr) >>= maybe (return Nothing) open
  where
    open (slot, local) = do
      held <- readIORef slot
      current <- currentGeneration svr
      case held of
        Just res@(born, _) | born == current -> return $ Just (hold svr slot local res)
        _ -> Nothing <$ P.destroyResource (pool svr) local slot

-- | Close the connections that are idle in the pool. Connections in use stay
-- open and go back to the pool when their request finishes; 'closeAll' closes
-- those too. A later request re-establishes connections as needed. An
-- asynchronous exception can't cut 'close' short: it is delivered once every
-- idle connection is closed.
close :: Server -> IO ()
{-# INLINE close #-}
close srv = uninterruptibleMask_ $ P.destroyAllResources $ pool srv

-- | Close every connection to the server: idle connections now, and each
-- connection in use as soon as the request using it finishes, instead of
-- returning it to the pool. It doesn't wait for those requests or interrupt
-- them, and it never connects or throws. Requests that start later never use
-- a connection opened before 'closeAll'; they open new ones. Like 'close', it
-- can't be cut short by an asynchronous exception.
closeAll :: Server -> IO ()
closeAll srv = uninterruptibleMask_ $ do
    atomicModifyIORef' (generation srv) (\g -> (g + 1, ()))
    P.destroyAllResources (pool srv)

-- | Read the generation. A plain read is enough: 'withSocket' and 'closeAll'
-- both update the pool atomically, which orders the bump against a returned
-- connection. An atomic one would store a thunk in the 'IORef', and a thread
-- paused while evaluating it would hold up the server's other requests.
currentGeneration :: Server -> IO Int
currentGeneration svr = readIORef (generation svr)

-- Slots start empty: 'withSocket' opens a connection in a slot once it holds
-- the slot, so that connecting isn't part of waiting for one.
#if MIN_VERSION_resource_pool(0,4,0)
getNewPool :: ServerOptions -> IO (Pool Slot)
getNewPool serverOptions =
  P.newPool
    $ P.setNumStripes (Just $ soNumStripes serverOptions)
    $ P.defaultPoolConfig (newIORef Nothing) releaseSlot
        (realToFrac (soKeepAlive serverOptions)) (soNumResources serverOptions)
#else
getNewPool :: ServerOptions -> IO (Pool Slot)
getNewPool serverOptions =
  P.createPool (newIORef Nothing) releaseSlot (soNumStripes serverOptions) (soKeepAlive serverOptions) (soNumResources serverOptions)
#endif

-- | Close the slot's connection, if it has one.
releaseSlot :: Slot -> IO ()
releaseSlot slot = readIORef slot >>= mapM_ (releaseSocket . snd)

-- | Open a connection, paired with the generation current when it was opened.
connectTagged :: IORef Int -> Lookup -> (S.Socket -> IO Connection) -> ServerSpec -> IO (Int, Connection)
connectTagged gen hl fromSock ss = do
    born <- atomicModifyIORef' gen (\g -> (g, g))
    conn <- connectSocket hl fromSock ss
    return (born, conn)

connectSocket :: Lookup -> (S.Socket -> IO Connection) -> ServerSpec -> IO Connection
connectSocket hl fromSock ServerSpec{..} = do
    addr:addrs <- addressesOf hl getAddrInfo ssHost ssPort
    bracketOnError
        (connectFirst addr addrs)
        S.close
        (\s -> do
            -- A Unix socket rejects NoDelay, and has no TCP connection to
            -- keep alive.
            when (S.addrFamily addr /= S.AF_UNIX) $ do
                S.setSocketOption s S.KeepAlive 1
                S.setSocketOption s S.NoDelay 1
            buffered <- fromSock s
            authenticate buffered ssAuth
            checkVersion buffered
            return buffered
        )

-- | The oldest memcached this client works with. From 1.6.10, the meta set
-- command that every store sends takes the data length as the token after
-- the key. Older servers reject the command without reading the data that
-- follows it, and then run the stored value's bytes as commands.
minimumVersion :: (Integer, Integer, Integer)
minimumVersion = (1, 6, 10)

-- | Ask the server for its version, and throw unless it is at least
-- @minimumVersion@. Every new connection does this, after authenticating when
-- there are credentials, before it is used for anything else, whichever of
-- the host's addresses it connected to, or through a Unix socket;
-- @connectSocket@ closes the connection when this throws.
--
-- An error reply, such as @CLIENT_ERROR unauthenticated@ from a server in
-- auth-file mode when no credentials are set, throws what it throws as the
-- reply to any request. So the @ERROR Too many open connections@ that
-- memcached sends to a new connection, and then closes it, when it is at its
-- connection limit throws 'ServerError', a server failure: the operation is
-- retried, and the server is marked as failed if every attempt gets it. With
-- credentials, 'authenticate' reads that line first, and throws the same.
-- Any other reply that isn't @VERSION@ and a version of at least
-- @minimumVersion@ throws v'ProtocolError' 'UnknownOp', quoting the reply and
-- naming the minimum. Retries treat that as a client fault, like a rejected
-- command: the server's version won't change on a retry, so the operation
-- fails at once and the server isn't marked as failed.
checkVersion :: Connection -> IO ()
checkVersion connection = do
    sendRaw connection versionRequest
    response <- recvResponse connection
    when (responseCode response `elem` ["ERROR", "CLIENT_ERROR", "SERVER_ERROR"]) $
        void (responseStatus response)
    case responseVersion response of
        Just v | v >= minimumVersion -> return ()
        _ -> throwIO $ ProtocolError UnknownOp
            { protocolError = "memcached " <> showVersion minimumVersion
                <> " or later is required, but the server answered version with "
                <> show (C.unwords (responseCode response : responseTokens response))
            }
  where
    showVersion (major, minor, patch) =
        show major <> "." <> show minor <> "." <> show patch

-- | The version in a @VERSION@ reply, as its first three numbers: major,
-- minor and patch, separated by dots. Anything after the third number, such
-- as a @-rc1@ suffix or a word after the version, is ignored.
responseVersion :: Response -> Maybe (Integer, Integer, Integer)
responseVersion (Response "VERSION" (token:_) _) = do
    (major, afterMajor) <- number token
    (minor, afterMinor) <- number =<< C.stripPrefix "." afterMajor
    (patch, _)          <- number =<< C.stripPrefix "." afterMinor
    return (major, minor, patch)
  where
    number bytes = case C.span isDigit bytes of
        (digits, remainder) | not (C.null digits) -> Just (read (C.unpack digits), remainder)
        _ -> Nothing
responseVersion _ = Nothing

-- | Connect a socket to the first of the resolved addresses that accepts,
-- trying them in order, so a host whose first address refuses the connection
-- (such as ::1 when the server listens on 127.0.0.1 only) can still be reached
-- through the others. If none accepts, rethrows the first address's error:
-- the resolver sorts addresses this host cannot use, such as IPv6 where it is
-- disabled, last, so the later errors are often just about those.
--
-- Only an 'IOException' from creating or connecting a socket moves on to the
-- next address, so the attempt's timeout ends the loop. Errors once
-- connected, such as rejected credentials, are raised after this returns:
-- they come from the server, and trying another address would hide them.
connectFirst :: S.AddrInfo -> [S.AddrInfo] -> IO S.Socket
connectFirst addr addrs = do
    result <- tryIO $ connectTo addr
    case result of
        Right s  -> return s
        Left err -> foldr orElse (throwIO err) addrs
  where
    orElse next rest = tryIO (connectTo next) >>= either (const rest) return
    connectTo a = bracketOnError
        (S.socket (S.addrFamily a) (S.addrSocketType a) (S.addrProtocol a))
        S.close
        (\s -> S.connect s (S.addrAddress a) >> return s)

releaseSocket :: Connection -> IO ()
releaseSocket = closeConnection
