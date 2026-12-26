{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_HADDOCK not-home #-}

{-|
Module      : Database.Memcache.Internal.Cluster
Description : Cluster Handling
Copyright   : (c) David Terei, 2016
License     : BSD
Maintainer  : code@davidterei.com
Stability   : internal
Portability : GHC

This module is internal: it isn't covered by the PVP, and may change in any
release.

Handles a group of connections to different Memcached servers.

= Routing

Keys are spread over the servers by ketama consistent hashing, computed
exactly as libmemcached does for @MEMCACHED_BEHAVIOR_KETAMA_WEIGHTED@ (see
"Database.Memcache.Internal.Ketama"). Each server gets 160 points on a 32-bit
ring (156 for some numbers of servers), taken from MD5 digests of its name,
and a key goes to the server owning the first point at or after the MD5 hash
of the key. Adding or removing a server only moves the keys on that server's
points, unless it changes the number of points each server gets (from 24
servers to 25, say), which moves a few percent of the other keys too.

Every server has weight 1, and is named from the host and port strings of its
'ServerSpec' exactly as written: the host alone for port @\"11211\"@,
otherwise @host:port@. Hosts are not resolved, so @localhost@ and @127.0.0.1@
are different names. A Unix socket is named by its path in the same way, as
the bytes the client connects to, one per 'Char' (see 'ssHost'), whereas a
host is named in UTF-8. The client doesn't use a socket's port to connect,
but port @\"11211\"@ names it by the path alone, as libmemcached's
@memcached_server_add@ does, and @\"0\"@ names it @path:0@, as libmemcached's
@memcached_server_add_unix_socket@ and pylibmc do. The key is hashed as given,
not in its base64 form on the wire. Other clients using libmemcached's
weighted ketama distribution therefore choose the same server for every key,
as long as they are given the same host strings and ports in the same order
and equal weights: libmemcached with @MEMCACHED_BEHAVIOR_KETAMA_WEIGHTED@,
php-memcached with @OPT_LIBKETAMA_COMPATIBLE@, pylibmc with the
@ketama_weighted@ behavior, and twemproxy with @hash: md5@ and
@distribution: ketama@ and its servers listed without node names.

The order of the servers only matters in the rare case that two of them have
a point with the same value. The server listed first then owns the point, as
in libmemcached 1.1 and later. Earlier versions of libmemcached, and
twemproxy, leave such a tie to their C library's sort, so they may choose
differently for the keys just below that point.

'ketamaServerForKey' routes keys this way, and is the default
'optsGetServerForKey'.

= Failures

When every attempt at an operation against a server fails, we mark the
server as failed and remove it temporarily from the set of servers available,
unless the last attempt only ran out of time waiting for a free connection to
it (see 'optsServerRetries'). An operation whose request mustn't be sent
twice, such as an increment, makes no more attempts once one has failed after
its request may have reached the server, so that failure marks the server
failed (see 'keyedOpExpectingOnce'). A key whose server is marked failed goes
to the next live server found walking forward round the ring, so keys on live
servers stay where they are, and 'NoServersReady' is thrown only when every
server is marked failed. This is where libmemcached's auto-eject sends the key too,
except when the number of live servers changes how many points each server
gets (from 26 servers to 25, say): libmemcached rebuilds the ring from the
live servers, while we keep every server's points.

A server marked failed still gets the requests of 'serverOpExpecting', which
runs a request against the server it is given. @flush@ uses it to send
@flush_all@ to every server, so that a server marked failed doesn't serve
values from before the flush once it is used again.

= Upgrading from 0.4

Versions before 0.5 compared a @hashable@ hash of the key with hashes of the
servers. They sent keys to no more than two servers at a time, and the
mapping could change with the @hashable@ version. 0.5.x kept that router,
deprecated, as @legacyServerForKey@.

With /n/ servers, upgrading moves all but about one key in /n/ to a
different server, once: about half the keys with 2 servers, 70% with 3 and
88% with 8. Expect a burst of cache misses. A single server is unaffected.

While old and new versions run side by side, as in a rolling deploy, they
read and write a moved key on different servers. A change or delete made by
one is not seen by the other, which can read a stale copy until the copy
expires, even after the deploy.

One way to switch is all at once, at a quiet time. Copies stored under the
old mapping stay on their servers, where failover can still find them, so
you may want to flush the cache afterwards.

The other way avoids the stale reads of a rolling deploy by switching in
stages with 0.5.x, as
<https://hackage.haskell.org/package/memcache-0.5.1.0/docs/Database-Memcache-Cluster.html its documentation of this module>
describes, and then upgrading from 0.5.x.

'optsServerRetries' changed too. It now counts the retries after an
operation's first attempt, where 0.4 counted the attempts, so a value of 1
or more that you set yourself makes one more attempt than in 0.4, after one
more 'optsRetryDelay'. Set it one lower to keep the old number of
attempts. The default went from 2 to 1, which still means two attempts.
-}
module Database.Memcache.Internal.Cluster (
        -- * Cluster
        -- | A collection of Memcached servers with retry and routing state.
        Cluster, ServerSpec(..), Options(..), defaultOptions, newCluster,
        getServers, setServers,

        -- * Routing
        -- | Routers for 'optsGetServerForKey', and 'isAlive' for writing one.
        ketamaServerForKey, isAlive,

        -- * Operations
        Retries, keyedOp, keyedOpExpecting, keyedOpExpectingOnce, keyedBatchOp,
        anyOp, anyOpExpecting, allOp, allOpExpecting, allOp', serverOpExpecting
    ) where

import           Database.Memcache.Errors
import qualified Database.Memcache.Internal.Ketama as Ketama
import           Database.Memcache.Internal.Server
import           Database.Memcache.Timeout (newTimeouts, nextLook, timeoutRestartable)
import           Database.Memcache.Types
import           Database.Memcache.Types.Cluster (Cluster (..))
import           Database.Memcache.Types.Server (Server (generation, slotTaken))
import           Database.Memcache.Util   (readDecimal, toMicroseconds)

import           Control.Concurrent       (threadDelay, yield)
import           Control.Concurrent.MVar  (MVar, readMVar)
import           Control.Monad            (foldM, forM, forM_, unless, void, when, (<=<))
import           Data.ByteString          (ByteString)
import qualified Data.ByteString          as B
import qualified Data.ByteString.Char8    as C
import           Data.Default
import           Data.IORef
import           Data.List                (find, sortOn, transpose)
import           Data.Maybe               (isJust)
import qualified Data.Text                as T
import qualified Data.Text.Encoding       as T
import           Data.Time.Clock          (NominalDiffTime)
import           Data.Time.Clock.POSIX    (getPOSIXTime)
import qualified Data.Vector              as V
import           GHC.Conc                 (readTVar, readTVarIO)
import           System.Info              (os)
import           UnliftIO.Exception       (Exception, SomeException, fromException, handle, mask, onException, throwIO,
                                           toException, try)
import           Database.Memcache.Internal.Socket (Partial, Response(..), WireKey, checkIdle, encodeKey, isReadable,
                                                    noOpRequest, recvMore, recvResponse, responseLength, responseStatus,
                                                    sendRaw, sendRequests, takeResponse, waitReadable)

-- | Number of times to retry an operation against a server after its first
-- attempt fails, before giving up (see 'optsServerRetries').
type Retries = Int

-- | Options specifies how a Memcached cluster should be configured.
data Options = Options {
        -- | Number of times to retry an operation against a server after it
        -- fails, so each operation is tried at most @1 + optsServerRetries@
        -- times. Zero or a negative value means it is tried once. If every
        -- attempt fails, we mark the server as down and failover to a
        -- different server for the next operation. An attempt that only ran
        -- out of time waiting for a free connection to the server uses up a
        -- retry like any failed attempt, but the last attempt decides: if it
        -- was such an attempt, the server isn't marked down, whatever the
        -- earlier attempts did (see 'optsTimeout').
        --
        -- A @SERVER_ERROR@ reply whose text names no status, such as
        -- memcached's proxy sends when a backend fails, is a failed attempt,
        -- as a timeout or a network error is: it closes the server's idle
        -- connections, and counts towards marking the server down. So is the
        -- @ERROR Too many open connections@ that memcached sends to a new
        -- connection, and then closes it, when it is at its connection limit
        -- (@-c@); the client reads it while authenticating or checking the
        -- server's version. Other error replies are answers, thrown at once
        -- without counting against the server: any other @ERROR@,
        -- @CLIENT_ERROR@, and a @SERVER_ERROR@ whose text names a status,
        -- such as running out of memory.
        --
        -- A request that mustn't be sent twice is retried only after a
        -- failure before any of it was sent: while waiting for a free
        -- connection, connecting, authenticating or checking the server's
        -- version, or on finding that the server has closed or reset the
        -- connection, or that bytes from the server are already waiting on
        -- it. Those are @increment@, @decrement@, @append@, @prepend@, @add@,
        -- @delete@ and @cas@, and @replace@ with a version.
        -- Once the request may have reached the server, a failure such as a
        -- timeout, a network error, the server closing the connection, a
        -- reply that can't be read or a @SERVER_ERROR@ that names no status
        -- is thrown as it is, and the server is marked down as if every
        -- attempt had failed, whatever retries are left. The server may have
        -- carried out the request, and a retry could apply it twice, or
        -- report failure because the first one succeeded (see
        -- 'keyedOpExpectingOnce'). So behind memcached's proxy, a request for
        -- a key on a failed backend marks the whole proxy down: at once if it
        -- mustn't be sent twice, and otherwise once every attempt gets that
        -- reply.
        --
        -- Every other operation is retried after any failure, so the server
        -- may carry out its request more than once: gets, @touch@, @set@,
        -- @replace@ without a version, the batches of @getMany@,
        -- @setMany@ and @deleteMany@, @flush@, @stats@ and @version@, and
        -- the operations of 'keyedOp', 'anyOp', 'allOp' and 'allOp''. Sent
        -- again, these leave the same data and get an answer as true as the
        -- first, but a store or delete repeated after another client has
        -- changed the key undoes that change. Set this to 0 for no retries.
        --
        -- Default is 1, so an operation is tried at most twice. Before
        -- version 0.5 this was the number of attempts, not retries, and
        -- defaulted to 2, which also meant two attempts.
        optsServerRetries        :: Retries,
        -- | After an operation has failed, how long to wait before retrying it
        -- while still within the 'optsServerRetries' count?
        --
        -- Default is 0.2 seconds.
        optsRetryDelay           :: NominalDiffTime,
        -- | How long to wait after a server has been marked down, before
        -- trying to use it again. @flush@ doesn't wait: it is sent to every
        -- server, marked down or not (see 'serverOpExpecting').
        --
        -- Default is 1.5 seconds.
        optsDeadTimeout          :: NominalDiffTime,
        -- | How long each attempt at an operation may take before it is
        -- considered failed. @stats@ and @flush@ make their attempts for each
        -- server in turn. The time counts from the start of the attempt: it
        -- covers waiting for a free connection in the server's pool, opening
        -- a new connection if one is needed (connecting, the TLS handshake
        -- with 'Database.Memcache.Client.tlsServers', authenticating when
        -- there are credentials, and asking the server for its version),
        -- sending the request and reading the reply. With @tls@ 2 or later,
        -- when the server asks for a client certificate, as memcached does
        -- with @ssl_verify_mode@, a TLS 1.3 handshake also waits about 30 ms,
        -- or three round trips if longer, in case the server refuses it.
        --
        -- @getMany@, @setMany@ and @deleteMany@ make their attempts for each
        -- batch of up to 256 requests to a server, and give each reply this
        -- time, as the single requests the batch stands for would have. The
        -- first reply's time counts from the start of the attempt, as above,
        -- so it also covers sending the whole batch; each later reply's
        -- counts from when the reply before it was read. So a server that
        -- sends each reply just in time can hold a batch of /n/ requests for
        -- about /n/ + 1 times this per attempt, as /n/ single requests would.
        -- The batch keeps its connection all the while. Other requests to the
        -- server then wait for a free one if its pool has no other (it holds
        -- up to four by default; see 'soNumResources'), and those that run
        -- out of time waiting throw v'Timeout' without marking the server
        -- down, as below. Servers that work on a call's batches at the same
        -- time share one timeout, which starts again with each batch sent,
        -- with each reply read, and whenever as many bytes have come as the
        -- longest reply has.
        --
        -- An attempt that runs out of time while it is still waiting for a
        -- free connection never reached the server. It is retried like any
        -- failed attempt, but if it was the last attempt, the operation
        -- throws v'Timeout' without marking the server down. Running out of
        -- time afterwards, while opening (including authenticating and
        -- checking the version) or using the connection, is a server failure
        -- like any other, however long the attempt waited first.
        --
        -- A large value must be sent or read whole within this time too, so
        -- over a network, values of more than a few tens of MiB can need
        -- more than the default: at 1 Gbit/s, 750 ms carries less than
        -- 90 MiB.
        --
        -- Default is 0.75 seconds.
        optsTimeout              :: NominalDiffTime,
        -- | Figure out which server to talk to for a given key.
        --
        -- Default is 'ketamaServerForKey'. A custom router can use 'isAlive'
        -- to skip servers marked failed.
        optsGetServerForKey      :: Cluster -> Key -> IO (Maybe Server),
        -- | Convert server specifications into servers.
        --
        -- Default uses 'newServerDefault'.
        optsServerSpecsToServers :: ServerOptions -> [ServerSpec] -> IO [Server],

        -- | Connection-pool options for each server.
        optsServerOptions :: ServerOptions
    }

-- | The default cluster options:
--
-- * 'optsServerRetries': 1 (one retry, so an operation is tried at most twice)
-- * 'optsRetryDelay': 0.2 seconds
-- * 'optsDeadTimeout': 1.5 seconds
-- * 'optsTimeout': 0.75 seconds
-- * 'optsGetServerForKey': 'ketamaServerForKey'
-- * 'optsServerSpecsToServers': 'newServerDefault' for each server
-- * 'optsServerOptions': 'defaultServerOptions'
--
-- Change individual fields with a record update, for example
-- @defaultOptions { optsTimeout = 0.25 }@.
defaultOptions :: Options
defaultOptions = Options {
            optsServerRetries  = 1,
            optsRetryDelay     = 0.2,
            optsDeadTimeout    = 1.5,
            optsTimeout        = 0.75,
            optsGetServerForKey = ketamaServerForKey,
            optsServerSpecsToServers = mapM . newServerDefault,
            optsServerOptions = defaultServerOptions
        }

-- | 'def' is 'defaultOptions'.
instance Default Options where
  def = defaultOptions

-- | Get the currently configured servers.
getServers :: Cluster -> IO (V.Vector Server)
getServers = either readMVar (pure . fst) . cServers

-- | Replace the cluster's server set, preserving its routing and retry options.
--
-- Servers are kept in the order given, which breaks ties on the ketama ring
-- (see "Database.Memcache.Internal.Cluster"). A cluster given an 'MVar' caches
-- the ring for the servers in it, rebuilding it only when their hosts or ports
-- change. Every cluster made by 'setServers' shares that cache with the one
-- it was made from, so alternating between two clusters with different hosts
-- in their 'MVar's rebuilds the ring on each switch.
--
-- A client made by ElastiCache discovery has a thread that replaces its
-- servers, which @quit@ stops. That thread doesn't replace the servers given
-- here, so @quit@ on a cluster made from such a client by 'setServers' leaves
-- the thread running.
setServers :: Cluster -> Either (MVar (V.Vector Server)) (V.Vector Server) -> Cluster
setServers c servers = c { cServers = fmap withRing servers, cStopRefresh = pure () }

-- | Establish a new connection to a group of Memcached servers.
newCluster :: [ServerSpec] -> Options -> IO Cluster
newCluster []    _ = throwIO $ ClientError NoServersReady
newCluster hosts Options{..} = do
    s <- optsServerSpecsToServers optsServerOptions hosts
    let fixed = withRing (V.fromList s)
    cache <- newIORef fixed
    timeouts <- newTimeouts (toMicroseconds optsTimeout)
    return $
        Cluster {
            cServers   = Right fixed,
            cRingCache = cache,
            cRetries   = optsServerRetries ,
            cFailDelay = toMicroseconds optsRetryDelay,
            cDeadDelay = optsDeadTimeout,
            cTimeouts  = timeouts,
            cGetServerForKey = optsGetServerForKey,
            cStopRefresh = pure ()
        }

-- | Check if server is alive.
serverAlive :: NominalDiffTime -> Server -> IO Bool
{-# INLINE serverAlive #-}
serverAlive deadDelay s = do
    t <- readIORef (failed s)
    if t == 0
        then return True
        else do
            t' <- getPOSIXTime
            if (t' - t) < deadDelay
                then return False
                else do
                    writeIORef (failed s) 0
                    return True

-- | Whether a server can be used: it isn't marked failed, or it was marked
-- failed at least 'optsDeadTimeout' ago, in which case this clears the
-- mark. A custom 'optsGetServerForKey' can use it to skip servers marked
-- failed, as 'ketamaServerForKey' does.
isAlive :: Cluster -> Server -> IO Bool
{-# INLINE isAlive #-}
isAlive c = serverAlive (cDeadDelay c)

-- | The servers not currently marked as failed.
aliveServers :: Cluster -> IO (V.Vector Server)
{-# INLINE aliveServers #-}
aliveServers c = getServers c >>= V.filterM (serverAlive $ cDeadDelay c)

-- | The default router: a key goes to its owner on the ketama ring, or if
-- that server is marked failed, to the next live server walking forward round
-- the ring (see "Database.Memcache.Internal.Cluster"). 'Nothing' if the
-- cluster has no servers or every server is marked failed.
ketamaServerForKey :: Cluster -> Key -> IO (Maybe Server)
{-# INLINE ketamaServerForKey #-}
ketamaServerForKey c k = do
    (servers, ring) <- either (cachedRing c <=< readMVar) pure (cServers c)
    let firstAlive [] = return Nothing
        firstAlive (i:is) = do
            let s = servers V.! i
            alive <- isAlive c s
            if alive then return (Just s) else firstAlive is
    -- A lone server owns every key, so its keys aren't hashed.
    firstAlive $ if V.length servers == 1 then [0] else Ketama.owners ring (Ketama.keyHash k)

-- | Servers read from the cluster's 'MVar', with their ketama ring. The ring
-- last built is cached with the servers it was built for, and reused while the
-- 'MVar' holds the same 'Server' values, as it does after an ElastiCache
-- refresh that finds the same nodes. Otherwise the ring is reused if the
-- hosts and ports are the same, and rebuilt only if they differ.
cachedRing :: Cluster -> V.Vector Server -> IO (V.Vector Server, Ketama.Ring)
cachedRing c servers = do
    cached@(builtFor, _) <- readIORef (cRingCache c)
    if sameServers builtFor servers
        then return cached
        -- Install the new ring before building it, so concurrent requests
        -- share one build.
        else atomicModifyIORef' (cRingCache c) $ \(builtFor', ring) ->
            -- A ring is built before it is reused, as unbuilt it holds on to
            -- the servers it was built for.
            let new | sameNames builtFor' servers = ring `seq` (servers, ring)
                    | otherwise = withRing servers
            in (new, new)

-- | Whether two vectors hold the same 'Server' values in the same order. Each
-- 'Server' has its own 'failed' 'IORef', so this compares a pointer per server,
-- and allocates nothing.
sameServers :: V.Vector Server -> V.Vector Server -> Bool
sameServers = pairwise (\x y -> failed x == failed y)

-- | Whether two vectors hold servers with the same hosts and ports in the same
-- order, and so the same ketama ring.
sameNames :: V.Vector Server -> V.Vector Server -> Bool
sameNames = pairwise (\x y -> serverHost x == serverHost y && serverPort x == serverPort y)

-- | Whether two vectors are the same length and every pair of servers at the
-- same position passes the test, checked with a loop so nothing is allocated.
pairwise :: (Server -> Server -> Bool) -> V.Vector Server -> V.Vector Server -> Bool
{-# INLINE pairwise #-}
pairwise same xs ys = V.length xs == V.length ys && go 0
  where
    go i = i == V.length xs || (same (V.unsafeIndex xs i) (V.unsafeIndex ys i) && go (i + 1))

-- | Servers with their ketama ring, all with weight 1, named from the host and
-- port they were configured with. The ring is built when it is first used.
withRing :: V.Vector Server -> (V.Vector Server, Ketama.Ring)
withRing servers = (servers, Ketama.ring (map named (V.toList servers)))
  where
    named s = (Ketama.serverName (hostBytes (serverHost s)) (utf8 (serverPort s)), 1)
    -- A Unix socket's path holds a byte per Char, the bytes the client
    -- connects to, and libmemcached names a socket by those bytes. Encoding
    -- them in UTF-8, as a host's characters are, would give a path outside
    -- ASCII another name.
    hostBytes path@('/' : _) = C.pack path
    hostBytes host = utf8 host
    utf8 = T.encodeUtf8 . T.pack

-- | Whether a request can be sent again after a failure that may have come
-- after the server received it.
data Resend
  -- | Sending it again leaves the same data and gets an answer as true as the
  -- first: a get, an unconditional set, a flush.
  = Resend
  -- | It is sent at most once: a retry could carry it out twice, or answer
  -- for the first one's effect, as an increment or an @add@ would.
  | SendOnce
  deriving Eq

-- | Run a Memcached operation against a particular server, handling any
-- failures that occur, retrying the specified number of times. The reply is
-- checked with the given function while the connection is held, so that a
-- reply it rejects closes the connection.
--
-- A request sent once is retried only after a failure before it was sent.
-- So that a connection the server closed while it sat idle in the pool
-- doesn't count as one, the connection is checked just before sending.
serverOp :: Cluster -> Server -> Resend -> (Response -> IO ()) -> ByteString -> IO Response
{-# INLINE serverOp #-}
serverOp c s resend check req = handle (\(OutOfStep err) -> throwIO err) $
  retryOp c s $ \sent s' _ -> withSocket s' $ \connection -> do
    when (resend == SendOnce) $ do
      checkIdle connection
      writeIORef sent True
    sendRaw connection req
    response <- recvResponse connection
    check response
    return response

rejectProtocolError :: Response -> IO ()
rejectProtocolError response
  | responseCode response `elem` ["ERROR", "CLIENT_ERROR", "SERVER_ERROR"] =
    void (responseStatus response)
  | otherwise = return ()

-- | Reject a reply whose code is none of the given ones, as
-- 'keyedOpExpecting' describes.
expectReply :: String -> [ByteString] -> Response -> IO ()
expectReply operation codes response = do
  rejectProtocolError response
  unless (responseCode response `elem` codes) $ handle (throwIO . OutOfStep) $ do
    -- An unknown code throws 'UnknownStatus' here.
    void (responseStatus response)
    throwIO $ ProtocolError UnexpectedResponse
      { protocolError = "Expected " <> operation <> ", got: " <> show (responseCode response) }

-- | An error for a reply that shows its connection is out of step with its
-- requests. @expectReply@ throws it inside 'withSocket', so that the
-- connection is closed, and @serverOp@ throws the error it carries once
-- @retryOp@ has let it through.
newtype OutOfStep = OutOfStep MemcacheError
  deriving Show

instance Exception OutOfStep

-- | Run a keyed request against the server selected for the key. Of the
-- replies it can read, only an error reply throws: @ERROR@ throws
-- 'UnknownOp', and @CLIENT_ERROR@ and @SERVER_ERROR@ throw 'BadCommand' and
-- 'ServerError', or an 'OpError' when their text names a status, such as
-- 'ErrValueTooLarge'. Each is an answer, thrown at once, except 'ServerError':
-- a @SERVER_ERROR@ whose text names no status is a server failure, as a
-- timeout is. So is memcached's @ERROR Too many open connections@, which
-- throws 'ServerError' too (see 'optsServerRetries'). Any other reply is
-- returned, and the connection goes back to the pool, so a reply the request
-- cannot get leaves it out of step; 'keyedOpExpecting' rejects such a reply.
--
-- After a failure the request is sent again, even if the server may have
-- carried it out (see 'optsServerRetries'), so use it only for requests that
-- can be repeated. 'keyedOpExpectingOnce' is for those that can't.
keyedOp :: Cluster -> Key -> (WireKey -> ByteString) -> IO Response
{-# INLINE keyedOp #-}
keyedOp c = keyedOpWith c Resend rejectProtocolError

-- | Like 'keyedOp', for a request whose reply can only have one of the given
-- codes, such as @[\"VA\", \"EN\"]@ for a get with the @v@ flag. A reply with
-- any other code shows that the connection is out of step with its requests:
-- the reply is likely an earlier request's, and this request's own reply is
-- still to come. Such a reply throws while the connection is held, so the
-- connection is closed rather than returned to the pool, where later requests
-- would read the replies left on it. A code that 'responseStatus' doesn't
-- know throws 'UnknownStatus'. Any other throws 'UnexpectedResponse', whose
-- message names the given operation and the code, as in
-- @Expected GET, got: \"HD\"@. The server has received the request, so it
-- is not sent again, and the error doesn't count towards marking the server
-- dead. Error replies (@ERROR@, @CLIENT_ERROR@ and @SERVER_ERROR@) throw as
-- they do for 'keyedOp', where a @SERVER_ERROR@ whose text names no status
-- is a server failure. After a server failure, the request is sent again, as
-- with 'keyedOp'.
keyedOpExpecting :: Cluster -> String -> [ByteString] -> Key -> (WireKey -> ByteString) -> IO Response
{-# INLINE keyedOpExpecting #-}
keyedOpExpecting c operation codes = keyedOpWith c Resend (expectReply operation codes)

-- | Like 'keyedOpExpecting', for a request that mustn't be sent twice, such
-- as an increment, an @add@, a delete, or a store with a CAS version. Once
-- the request may have reached the server, a failure, such as a timeout, a
-- network error, the server closing the connection, a reply that can't be
-- read or a @SERVER_ERROR@ whose text names no status, isn't retried: the
-- server may have carried out the request, and a second one could apply it
-- twice, or report failure because the first one succeeded. The failure is
-- thrown as it is, and still counts against the server: its idle connections
-- are closed, and it is marked dead, as when the last of an operation's
-- attempts fails. A failure before any of the request is sent, such as
-- waiting for a connection, connecting, authenticating or checking the
-- server's version, is retried as for 'keyedOpExpecting'.
--
-- Before sending, the connection is checked, without waiting, for the server
-- having closed or reset it, as memcached closes idle connections when it
-- restarts or after @-o idle_timeout@, and for bytes from the server already
-- waiting on it. Such a connection is closed, and as after any failure
-- before sending, the request is retried on another if retries are left.
-- With 'optsServerRetries' at 0, the failure is thrown instead, and the
-- server is marked dead (see 'Database.Memcache.Internal.Socket.checkIdle').
keyedOpExpectingOnce :: Cluster -> String -> [ByteString] -> Key -> (WireKey -> ByteString) -> IO Response
{-# INLINE keyedOpExpectingOnce #-}
keyedOpExpectingOnce c operation codes = keyedOpWith c SendOnce (expectReply operation codes)

-- | Run a keyed request, checking its reply with the given function.
keyedOpWith :: Cluster -> Resend -> (Response -> IO ()) -> Key -> (WireKey -> ByteString) -> IO Response
{-# INLINE keyedOpWith #-}
keyedOpWith c resend check k makeReq = do
    wire <- either (throwIO . ClientError) return (encodeKey k)
    s' <- cGetServerForKey c c k
    case s' of
        Just s  -> serverOp c s resend check (makeReq wire)
        Nothing -> throwIO $ ClientError NoServersReady

-- | Run keyed requests grouped by their selected server, pipelining each
-- server's requests in batches. Each request is built from its key's wire
-- form and an opaque. The request must send the opaque unchanged as its @O@
-- flag, in decimal, as the batch encoders in
-- "Database.Memcache.Internal.Socket" do. memcached copies it into the reply,
-- and that matches the reply to its request. A request may get no reply, as a
-- quiet miss does. The results are in the order of the requests. The servers
-- are sent their first batches together, up to 512 KiB at a time, then their
-- second ones, and so on.
--
-- Like 'keyedOp', a batch is sent again after a failure, even one after the
-- server may have carried out some of its requests, so use it only for
-- requests that can be repeated.
--
-- A batch holds up to 256 requests, and closes early once its requests reach
-- 1 MiB. Each reply has its own 'optsTimeout', as the single requests
-- the batch stands for would: the first reply's counts from the start of the
-- attempt, so it also covers waiting for a connection, opening one and
-- sending the batch, and each later reply's counts from when the reply before
-- it was read. So a server that sends each reply just in time can hold a
-- batch of /n/ requests for about /n/ + 1 timeouts per attempt, the reply
-- that ends the batch included, as /n/ single requests would. Batches sent
-- together share a timeout in their first attempt (see 'optsTimeout').
--
-- A miss reply (@EN@) with no opaque is skipped, as there is nothing to
-- return for it. memcached sends one when a read from extstore misses (for
-- quiet gets too, from 1.6.40) and, before 1.6.18, for any get miss that is
-- not quiet. As memcached answers in order, it counts as the reply to the
-- next request, after the one the previous reply answered. Error replies
-- (@ERROR@, @CLIENT_ERROR@ and @SERVER_ERROR@) throw as they do for
-- 'keyedOp', and here too a @SERVER_ERROR@ whose text names no status is a
-- server failure. A reply with an unknown code throws 'UnknownStatus', as its
-- length can't be known. Any other reply with no opaque, with the opaque of
-- no request in its batch, or out of order throws 'UnexpectedResponse', as
-- does a bare @EN@ after the reply to the batch's last request. Either way
-- the connection is closed rather than reused. Like any server failure, the
-- batch is then sent again on a new connection, and the failure counts
-- towards marking the server dead.
keyedBatchOp :: Cluster -> [(Key, WireKey -> Int -> ByteString)] -> IO [(Key, Response)]
keyedBatchOp c requests = do
    groups <- foldM add [] (zip [0..] requests)
    -- Each round has at most one batch for each server.
    let rounds = transpose
          [ [(server, batch) | batch <- split batchSize batchBytes (B.length . request) (reverse items)]
          | (server, items) <- groups ]
        parts = concatMap (split maxBound roundBytes (sum . map (B.length . request) . snd)) rounds
    map snd . sortOn fst . concat <$> mapM runRound parts
  where
    add groups (opaque, (key, makeRequest)) = do
      wire <- either (throwIO . ClientError) return (encodeKey key)
      server <- cGetServerForKey c c key
      case server of
        Nothing -> throwIO $ ClientError NoServersReady
        Just s -> return (insertGroup s (opaque, key, makeRequest wire opaque) groups)

    insertGroup s item [] = [(s, [item])]
    insertGroup s item ((s', items):rest)
      | sameServer s s' = (s', item:items) : rest
      | otherwise = (s', items) : insertGroup s item rest

    -- Same as s == s', but quicker: servers with the same 'generation' IORef
    -- are copies of one server, so they have the same host and port.
    sameServer s s'
      | generation s == generation s' = sid s == sid s'
      | otherwise = s == s'

    runRound [] = return []
    runRound todo@(first : others) = do
      -- On Windows we can't tell which connections have replies (see
      -- 'isReadable'), so there the servers work one after another.
      (sent, left) <- if null others || os == "mingw32" then return ([], todo) else together todo
      -- These have all failed by now, so one delay does for them all.
      let failures = zip [(one, err) | (one, Left err) <- sent] (cFailDelay c : repeat 0)
      retried <- forM failures $ \((one, err), delay) -> runBatch (Just (err, delay)) one
      if null sent
        -- Wait for the first server's connection, or open it.
        then (++) <$> runBatch Nothing first <*> runRound others
        else (concat (retried ++ [replies | (_, Right replies) <- sent]) ++) <$> runRound left

    runBatch failure (server, items) = retryOpAfter failure c server $ \_ server' restartTimeout ->
      withSocket server' $ \conn -> do
        sendBatch conn items
        recvUntilMN restartTimeout conn items []

    -- Make the first attempt at the batches of the servers that have a
    -- connection open and free: send them all before waiting for any replies,
    -- so that the servers work at the same time. Gives those batches, with
    -- their replies or what went wrong, and the others. As this neither waits
    -- for a connection nor opens one, a server that is busy or can't be
    -- reached doesn't tie up connections to the rest.
    together todo = mask $ \restore -> do
      -- The batches sent but not answered, after the one being sent or read.
      reading <- newIORef []
      done <- newIORef []
      -- How many bytes have come since the timeout last started.
      received <- newIORef 0
      let -- One timeout covers all the servers, and starts again with each
          -- batch sent, each reply, and as many bytes as the longest reply has.
          -- When it runs out, every server with nothing to read is late, and
          -- not only the first.
          run steps = do
            writeIORef received 0
            result <- try $ timeoutRestartable (cTimeouts c) $ \restart -> steps (restart >> writeIORef received 0)
            sent <- readIORef reading
            case (result, sent) of
              (Left err, s : others) -> failed err [s] others
              (Right Nothing, s : others) -> do
                ready <- mapM (isReadable . connection . held) others
                failed (toException (ClientError Timeout))
                  (s : [o | (o, False) <- zip others ready]) [o | (o, True) <- zip others ready]
              _ -> return ()

          -- Read what is still to come, but send no more batches, so that
          -- servers that fail together don't take a timeout each before the
          -- call can give up.
          failed err late others = do
            writeIORef reading others
            forM_ late $ \s -> modifyIORef' done ((batch s, Left err) :) >> discard (held s)
            run (readAll 1)

          sendAll restartTimeout = forM_ todo $ \one@(server, items) -> do
            readUrgent restartTimeout
            free <- tryTakeSocket server
            forM_ free $ \conn -> do
              sent <- readIORef reading
              let s = Sent one conn Nothing items []
              writeIORef reading (s : sent)
              restore (sendBatch (connection conn) items) <* restartTimeout
              writeIORef reading (sent ++ [s])

          -- Give back the connections that requests are waiting for, if their
          -- replies have come, before sending another batch.
          readUrgent restartTimeout = do
            (urgent, _) <- readIORef reading >>= byUrgency
            ready <- firstReadable urgent
            forM_ ready $ \s -> readFrom restartTimeout s >> readUrgent restartTimeout

          -- With replies from all the servers to read, the call may never have
          -- to wait. So now and then let other threads run, about as often as
          -- large calls do that wait for one server after another.
          readAll n restartTimeout = do
            sent <- readIORef reading
            unless (null sent) $ do
              when (n `rem` 64 == (0 :: Int)) yield
              restore (nextToRead sent) >>= readFrom restartTimeout
              readAll (n + 1) restartTimeout

          readFrom restartTimeout s = do
            others <- filter (not . sameServer (fst (batch s)) . fst . batch) <$> readIORef reading
            writeIORef reading (s : others)
            -- Receive only once: waiting for the rest of a reply would hold up
            -- the other servers.
            step <- restore $ do
              recvMore (connection (held s)) (partial s) >>= modifyIORef' received . (+)
              readWhole restartTimeout s
            case step of
              Left s' -> do
                writeIORef reading (s' : others)
                -- The servers may share a slow link, so none is late if as many
                -- bytes have come as the longest reply has: that one would have
                -- come in time alone. Over TLS, no length is known until a whole
                -- record has come, so until then take the most that one holds.
                total <- readIORef received
                let longest = maximum (map (maybe 16384 responseLength . partial) (s' : others))
                when (total >= longest) restartTimeout
              Right replies -> do
                writeIORef reading others
                modifyIORef' done ((batch s, Right replies) :)
                giveBack (held s)
      run (\restartTimeout -> sendAll restartTimeout >> readAll 1 restartTimeout)
        `onException` (readIORef reading >>= mapM_ (discard . held))
      results <- readIORef done
      let unsent (server, _) = not $ any (sameServer server . fst . fst) results
      return (reverse results, filter unsent todo)

    -- Wait until there is something to read. With nothing to read yet, wait
    -- only for the urgent ones and the first of the others: the rest will
    -- likely have come by then, and to wait for them all takes much more CPU.
    -- But look at them all every 10 ms or so, as what comes from any of them
    -- can start the timeout again.
    nextToRead [s] = return s
    nextToRead sent = do
      (urgent, others) <- byUrgency sent
      ready <- firstReadable (urgent ++ others)
      case ready of
        Just s -> return s
        Nothing -> do
          look <- nextLook (cTimeouts c)
          waitReadable (map (connection . held) (urgent ++ take 1 others)) $ do
            counts <- mapM (readTVar . waiters) others
            when (all (== 0) counts) look
          nextToRead sent

    -- The batches whose connection a request is waiting for, and the others.
    byUrgency sent = do
      counts <- mapM (readTVarIO . waiters) sent
      return ([s | (s, n) <- zip sent counts, n > 0], [s | (s, 0) <- zip sent counts])

    waiters = waiting . fst . batch

    firstReadable [] = return Nothing
    firstReadable (s : rest) = do
      readable <- isReadable (connection (held s))
      if readable then return (Just s) else firstReadable rest

    -- Read the replies that have come whole.
    readWhole restartTimeout s = do
      reply <- takeResponse (connection (held s)) (partial s)
      case reply of
        Left part -> return (Left s { partial = part })
        Right response -> do
          step <- restartTimeout >> match response (expected s) (got s)
          case step of
            Left (rest, acc) -> readWhole restartTimeout s { partial = Nothing, expected = rest, got = acc }
            Right replies -> return (Right replies)

    -- Write the whole batch in one go. Batches are bounded so the server's
    -- replies cannot fill the socket buffers while we are still writing, which
    -- would deadlock both ends until the op times out. The requests go as a
    -- list, so that over TLS each record holds whole requests or part of just
    -- one.
    sendBatch conn items = sendRequests conn (map request items ++ [noOpRequest])

    -- Each reply has a timeout of its own, started once the reply before it
    -- has been read.
    recvUntilMN restartTimeout conn pending acc = do
      response <- recvResponse conn <* restartTimeout
      match response pending acc >>= either (uncurry (recvUntilMN restartTimeout conn)) return

    -- memcached answers in order, so each reply must carry the opaque of a
    -- request after the one the previous reply answered; the requests in
    -- between got no reply. A bare EN is a miss whose opaque memcached
    -- dropped: we can't tell which request it answers, but it is one line
    -- with nothing to return, so skip it. Later replies answer later
    -- requests, so count it as the next request's reply. With no request
    -- left it is one reply too many, and a server sending bare ENs without
    -- end would otherwise keep the batch reading. Anything else means the
    -- replies are out of step with the requests, as may a reply with an
    -- unknown code, whose length we can't know. So throw while the connection
    -- is held, and it is closed rather than returned to the pool. Echoed keys
    -- can't be matched instead: memcached echoes a key raw or as base64
    -- according to how its item was stored, not how the request sent it, and
    -- a raw key can contain a newline.
    -- Gives the requests still to be answered and the replies so far, last
    -- first, or all the replies once the batch has ended.
    match response pending acc = do
      void (responseStatus response)
      let token = find (B.isPrefixOf "O") (responseTokens response)
          opaque = readDecimal . B.drop 1 =<< token
      case (responseCode response, token) of
        ("MN", _) -> return (Right (reverse acc))
        ("EN", Nothing) | _ : rest <- pending -> return (Left (rest, acc))
        _ -> case dropWhile (\(n, _, _) -> Just n /= opaque) pending of
          (n, key, _) : rest -> return (Left (rest, (n, (key, response)) : acc))
          [] -> throwIO $ ProtocolError UnexpectedResponse
            { protocolError = "Expected a reply to a request in the batch, got: "
                <> show (C.unwords (responseCode response : responseTokens response)) }

    request (_, _, req) = req

    batchSize = 256 :: Int

    -- The whole batch must be sent within a single timeout ('optsTimeout'), so
    -- a batch also closes once its requests reach 1 MiB, memcached's default
    -- item size limit. Sending a batch then takes no longer than sending a
    -- single large store; a request over the limit goes in a batch of its
    -- own. The limit counts the requests only: the values that come back in
    -- the replies have a timeout each, as a single get's does.
    batchBytes = 1048576 :: Int

    -- Batches sent together share the client's link, so the first reply may
    -- come only once nearly all of them have crossed it, within one timeout.
    -- So together they come to at most half of what a batch alone may.
    roundBytes = batchBytes `div` 2

-- | Split a list into parts of at most the given number of items and of the
-- given total size, or of one item.
split :: Int -> Int -> (a -> Int) -> [a] -> [[a]]
{-# INLINE split #-}
split most limit size = go
  where
    go [] = []
    go xs = part : go rest
      where (part, rest) = next 0 0 [] xs

    next !n !total part (x : xs)
      | n == 0 || (n < most && total' <= limit) = next (n + 1) total' (x : part) xs
      where total' = total + size x
    next _ _ part xs = (reverse part, xs)

-- | A batch sent on a connection that the operation holds.
data Sent = Sent
  { batch    :: (Server, [(Int, Key, ByteString)])
  , held     :: Held
  -- | The part that has come of the next reply.
  , partial  :: Maybe Partial
  -- | The requests still to be answered.
  , expected :: [(Int, Key, ByteString)]
  -- | The replies so far, last first.
  , got      :: [(Int, (Key, Response))]
  }

-- | Run a Memcached operation against any single server in the cluster,
-- handling any failures that occur, retrying the specified number of times.
-- As with 'keyedOp', of the replies it can read, only an error reply throws;
-- 'anyOpExpecting' also rejects a reply the request cannot get. Also as with
-- 'keyedOp', the request is sent again after a failure, so it must be one
-- that can be repeated.
anyOp :: Cluster -> ByteString -> IO Response
{-# INLINE anyOp #-}
anyOp c = anyOpWith c rejectProtocolError

-- | Like 'anyOp', but rejects a reply whose code is none of the given ones,
-- as 'keyedOpExpecting' does.
anyOpExpecting :: Cluster -> String -> [ByteString] -> ByteString -> IO Response
{-# INLINE anyOpExpecting #-}
anyOpExpecting c operation codes = anyOpWith c (expectReply operation codes)

-- | Run a request against any single server, checking its reply with the
-- given function.
anyOpWith :: Cluster -> (Response -> IO ()) -> ByteString -> IO Response
{-# INLINE anyOpWith #-}
anyOpWith c check req = do
    servers' <- aliveServers c
    case V.uncons servers' of
        Nothing     -> throwIO $ ClientError NoServersReady
        Just (s, _) -> serverOp c s Resend check req

-- | Run a Memcached operation against every server not marked failed, in
-- turn, handling any failures that occur, retrying the specified number of
-- times. A server that fails ends the operation, and the servers after it are
-- not sent the request. As with 'keyedOp', of the replies it can read, only
-- an error reply throws; 'allOpExpecting' also rejects a reply the request
-- cannot get. Also as with 'keyedOp', the request is sent again after a
-- failure, so it must be one that can be repeated.
allOp :: Cluster -> ByteString -> IO [(Server, Response)]
{-# INLINE allOp #-}
allOp c req = forAliveServers c $ \s -> serverOp c s Resend rejectProtocolError req

-- | Like 'allOp', but rejects a reply whose code is none of the given ones,
-- as 'keyedOpExpecting' does. The servers after one whose reply is rejected
-- are not sent the request, as with a server that fails. To send a request
-- to every server, including servers marked failed, and carry on past a
-- failure, run 'serverOpExpecting' for each server from 'getServers'.
allOpExpecting :: Cluster -> String -> [ByteString] -> ByteString -> IO [(Server, Response)]
{-# INLINE allOpExpecting #-}
allOpExpecting c operation codes req =
    forAliveServers c $ \s -> serverOp c s Resend (expectReply operation codes) req

-- | Run a request against the given server, such as one from 'getServers',
-- whether or not it is marked failed, rejecting a reply whose code is none
-- of the given ones, as 'keyedOpExpecting' does. As with 'keyedOp', the
-- request is sent again after a failure, so it must be one that can be
-- repeated. If every attempt fails, the server is marked failed, as by any
-- operation, and a server already marked failed is marked again from then. A
-- server marked failed that answers stays marked: the other operations skip
-- it until 'optsDeadTimeout' has passed since it was marked. @flush@ uses
-- this to send @flush_all@ to every server.
serverOpExpecting :: Cluster -> String -> [ByteString] -> Server -> ByteString -> IO Response
{-# INLINE serverOpExpecting #-}
serverOpExpecting c operation codes s = serverOp c s Resend (expectReply operation codes)

-- | Run a Memcached operation against every server not marked failed, handling
-- any failures that occur, retrying the specified number of times. Similar to
-- 'anyOp' but allows more flexible interaction with the 'Server' than a single
-- request and response. The operation must make its requests with
-- 'withSocket' on the 'Server' it is given, not on another value for the same
-- server, or its timeouts never mark the server down (see
-- 'optsTimeout'). Once one of its 'withSocket' calls has got a
-- connection, a timeout is a server failure, even while a later call waits
-- for one. So is any exception the operation throws other than an
-- 'OpError', a 'BadCommand' or 'UnknownOp' protocol error, or an
-- 'InvalidAuthentication' client error, which are rethrown at once. Each
-- server failure closes the server's idle connections, before the operation
-- is retried or the server marked down. The operation is run again from the
-- start after a failure, whatever requests it had sent, so its requests must
-- be ones that can be repeated.
allOp' :: Cluster -> (Server -> IO a) -> IO [(Server, a)]
{-# INLINE allOp' #-}
allOp' c op = forAliveServers c $ \s -> retryOp c s (\_ s' _ -> op s')

-- | Run an action against every server not marked as failed, pairing each
-- result with its server. Throws 'NoServersReady' if there are none.
forAliveServers :: Cluster -> (Server -> IO a) -> IO [(Server, a)]
{-# INLINE forAliveServers #-}
forAliveServers c f = do
    servers' <- aliveServers c
    if V.null servers'
        then throwIO $ ClientError NoServersReady
        else do
            res <- V.mapM f servers'
            return $ V.toList $ V.zip servers' res

-- | Run an IO operation, retrying it up to the allowed number of retries if an
-- exception is thrown, and marking the server as dead if every attempt fails.
-- Each attempt has one timeout, and is given an action that starts it again,
-- which a batch runs once it has read a reply, to give the next one its own
-- (see 'optsTimeout'). Each attempt is given the server with a new @slotTaken@,
-- which 'withSocket' sets once it holds a slot in the server's pool. An
-- attempt that runs out of time before that never reached the server. It is
-- retried like any failure, but if it is the last attempt, it throws
-- v'Timeout' without marking the server dead: the last attempt alone decides,
-- whatever the earlier ones did. Every other failure but a client fault first
-- closes the server's idle connections, before the operation is retried or
-- the server marked dead.
--
-- Each attempt is also given an 'IORef' that it sets just before it sends a
-- request that mustn't be sent twice. A failure after that isn't retried,
-- whatever retries are left: it marks the server dead, as the last attempt's
-- failure does, and is rethrown.
retryOp :: Cluster -> Server -> (IORef Bool -> Server -> IO () -> IO a) -> IO a
{-# INLINE retryOp #-}
retryOp = retryOpAfter Nothing

-- | @retryOp@, but if the first attempt has been made and has failed, start
-- from there, with the given delay before the second.
retryOpAfter
  :: forall a. Maybe (SomeException, Int) -> Cluster -> Server -> (IORef Bool -> Server -> IO () -> IO a) -> IO a
{-# INLINE retryOpAfter #-}
retryOpAfter failure Cluster{..} s op = case failure of
    Nothing -> go cRetries
    Just (err, delay) -> newIORef False >>= \sent -> handleErrs delay cRetries sent err
  where
    -- An attempt's exception is handled once 'try' has returned it, rather
    -- than in a handler. A handler runs with asynchronous exceptions masked,
    -- and so would the retry it started: nothing could then interrupt the
    -- retry until it blocked, not even its own timeout. This 'try' is
    -- unliftio's, which lets asynchronous exceptions through, so that the
    -- caller can still interrupt the operation.
    go :: Int -> IO a
    {-# INLINE go #-}
    go !n = do
        sent <- newIORef False
        try (attempt sent) >>= either (handleErrs cFailDelay n sent) return

    -- One attempt at the operation, with its own timeout and @slotTaken@.
    attempt :: IORef Bool -> IO a
    attempt sent = do
        taken <- newIORef False
        mr <- timeoutRestartable cTimeouts $ op sent s { slotTaken = Just taken }
        case mr of
            Just r  -> return r
            Nothing -> do
                held <- readIORef taken
                if held
                    then throwIO (ClientError Timeout)
                    else throwIO WaitedForSlot

    handleErrs :: Int -> Int -> IORef Bool -> SomeException -> IO a
    {-# INLINE handleErrs #-}
    handleErrs delay n sent err
        | clientFault err = throwIO err
        | otherwise = case fromException err of
            Just WaitedForSlot -> retryOr delay n $ throwIO (ClientError Timeout)
            Nothing -> do
                -- The attempt's own connection, if it had one, is closed
                -- already, unless the operation had given it back before
                -- failing. What made the attempt fail, such as a restart of
                -- the server, may have broken the idle ones too, and the
                -- retry, or the next operation once the server is back,
                -- would take one of those.
                close s
                -- The server may have carried out a request that mustn't be
                -- sent twice, so its failure ends the operation, like the
                -- last attempt's.
                once <- readIORef sent
                let giveUp = do
                      writeIORef (failed s) =<< getPOSIXTime
                      throwIO err
                if once then giveUp else retryOr delay n giveUp

    -- Retry the operation, after the delay, if it has retries left, or else
    -- give up.
    retryOr :: Int -> Int -> IO a -> IO a
    {-# INLINE retryOr #-}
    retryOr delay n giveUp
        | n <= 0 = giveUp
        | otherwise = threadDelay delay >> go (n - 1)

-- | Thrown by an attempt that runs out of time while it waits for a slot in
-- the server's pool. @retryOp@ retries it like a failure, but without closing
-- the idle connections, and if it is the last attempt, throws v'Timeout'
-- instead, without marking the server dead.
data WaitedForSlot = WaitedForSlot
  deriving Show

instance Exception WaitedForSlot

-- | A rejected command or a reported operation status is an answer, not a
-- server failure: retrying it will fail identically and must not count towards
-- marking the server dead. That includes the 'UnknownOp' a new connection
-- throws when it refuses the server's version: a retry would find the same
-- version. memcached's @ERROR Too many open connections@ is no answer, though:
-- it throws 'ServerError', as the server may take a connection later. Nor is
-- a reply out of step retried or counted: the server has the request, and may
-- have carried it out.
clientFault :: SomeException -> Bool
clientFault err = case fromException err of
    Just (ProtocolError BadCommand{}) -> True
    Just (ProtocolError UnknownOp{})  -> True
    Just (OpError _)                  -> True
    Just (ClientError InvalidAuthentication{}) -> True
    _                                 -> isJust (fromException err :: Maybe OutOfStep)
