{-# LANGUAGE OverloadedStrings #-}

-- | Benchmarks of the client: the pure parts of the protocol layer, the
-- client's own cost per operation against servers emulated in memory, and
-- operations against memcached, in plain text and over TLS.
module Main (main) where

import           Control.DeepSeq           (NFData (..))
import           Control.Exception         (evaluate, onException)
import           Control.Monad             (void)
import qualified Data.ByteString           as B
import qualified Data.ByteString.Char8     as C
import           Data.IORef
import           Database.Memcache.Client  (Client, Key, Options (..), Value)
import qualified Database.Memcache.Client  as M
import           Database.Memcache.Internal.Cluster (newCluster)
import qualified Database.Memcache.Internal.Ketama  as Ketama
import           Database.Memcache.Internal.Socket
import           Database.Memcache.Types   (Authentication (NoAuth), ServerSpec (..))
import qualified Network.Socket            as N
import           System.IO                 (hPutStrLn, stderr)
import           Test.Tasty                (localOption)
import           Test.Tasty.Bench
import           UnliftIO.Temporary        (withSystemTempDirectory)

import           Emulator
import           Memcached

main :: IO ()
main = do
  memcached <- findMemcached
  secure <- maybe (return False) servesTLS memcached
  case memcached of
    Nothing -> hPutStrLn stderr "memcached isn't on PATH, so the client and tls groups are left out."
    Just _ | not secure -> hPutStrLn stderr
      "openssl isn't on PATH, or memcached was built without TLS, so the tls group is left out."
    _ -> return ()
  withSystemTempDirectory "memcache-bench" $ \dir ->
    defaultMain $ [micro, overhead] <> case memcached of
      Nothing -> []
      Just path -> client path : [tls path dir | secure]

-- | The pure parts of the protocol layer, choosing a server for a key, and
-- reading replies, timed in CPU time.
micro :: Benchmark
micro = bgroup "micro"
  [ bgroup "encodeKey"
    [ bench "plain" $ whnf encodedLength "user:1234:profile"
    , bench "base64" $ whnf encodedLength "a key with spaces"
    , bench "250 bytes" $ whnf encodedLength (C.replicate 250 'k')
    ]
  , bgroup "request"
    [ bench "get" $ whnf getRequest key
    , bench "set 100 B" $ whnf (storeRequest Set key (C.replicate 100 'v') 10 0) Nothing
    , bench "set 64 KiB" $ whnf (storeRequest Set key (C.replicate 65536 'v') 10 0) Nothing
    , bench "increment" $ whnf (arithmeticRequest Incr key 1 (Just (0, 0))) Nothing
    ]
  , bgroup "response"
    [ bench "cas" $ whnf responseCas valueResponse
    , bench "flags" $ whnf responseFlags valueResponse
    , bench "number" $ whnf responseNumber (Response "VA" ["5"] "12345")
    ]
  , bgroup "routing"
    [ bench "keyHash" $ whnf Ketama.keyHash "user:1234:profile"
    , bench "owner, 8 servers" $ whnf (Ketama.owner (Ketama.ring servers)) 0x9e3779b9
    , bench "build ring, 8 servers" $ whnf (\s -> Ketama.owner (Ketama.ring s) 0) servers
      -- A Cluster has no NFData instance, but a function does.
    , env (route specs) $ \router ->
        bench "cluster, 8 servers" $ whnfIO (router "user:1234:profile")
    , env (route (take 1 specs)) $ \router ->
        bench "cluster, 1 server" $ whnfIO (router "user:1234:profile")
    ]
  , bgroup "recv"
    [ recv "EN" "EN\r\n"
    , recv "VA 16 B" (valueReply 16)
    , recv "VA 1 KiB" (valueReply 1024)
    , recv "VA 100 KiB" (valueReply 102400)
    ]
  ]
  where
    key = wire "key!"
    valueResponse = Response "VA" ["3", "f7", "c123456789", "kkey"] "abc"
    hosts = ["10.0.1." <> show i | i <- [1 .. 8 :: Int]]
    servers = [(C.pack host, 1) | host <- hosts]
    specs = [ServerSpec host "11211" NoAuth | host <- hosts]
    route serverSpecs = optsGetServerForKey M.def <$> newCluster serverSpecs M.def
    valueReply size = "VA " <> C.pack (show size) <> " f0 c1234567\r\n" <> C.replicate size 'v' <> "\r\n"

-- | Receive a reply with 'recvResponse', from a transport that sends it over
-- and over, at most the bytes asked for at a time and never past its end, so
-- that each receive reads it once, through 'bufferedRecv' as a socket's does.
-- The connection's socket is never connected.
recv :: String -> B.ByteString -> Benchmark
recv name reply = envWithCleanup replaying (\(Shared connection) -> closeConnection connection) $
  \ ~(Shared connection) -> bench name $ nfIO (fields <$> recvResponse connection)
  where
    replaying = do
      sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
      left <- newIORef $! reply
      receive <- bufferedRecv $ \buffer n -> do
        (chunk, rest) <- B.splitAt n . (\l -> if B.null l then reply else l) <$> readIORef left
        writeIORef left rest
        copyChunks buffer [chunk]
      Shared <$> newConnectionWith sock Transport
        { transportSend = \_ -> return ()
        , transportRecv = receive
        , transportPending = return True
        , transportGather = return (0, True)
        , transportClose = N.close sock
        }
    -- Response has no NFData instance.
    fields (Response code tokens value) = (code, tokens, value)

-- | The client's own work for each operation, timed in CPU time: clients of
-- one server and of four, whose connections are answered by servers emulated
-- in memory. Their operations have no timeout, as its cost varies from run to
-- run and would hide changes to the rest. @timeout@ times a get and a delete
-- with the default timeout, and @emulator@ times the emulator answering a get
-- alone, to subtract from @get/hit 16 B@.
overhead :: Benchmark
overhead = envWithCleanup emulated (\(Shared (_, _, _, stop)) -> stop) $ \ ~(Shared (one, four, timed, _)) ->
  bgroup "overhead"
    [ bgroup "get" [hit one tiny, hit one large, miss one]
    , bgroup "set" [store one tiny, store one large]
    , bgroup "delete" [deleteMiss one]
    , increment one
    , bgroup "getMany" [getMany one "100" keys100, getMany four "1000, 4 servers" keys1000]
    , bgroup "setMany" [setMany one]
    , bgroup "timeout" [bgroup "get" [hit timed tiny], bgroup "delete" [deleteMiss timed]]
    , env answering $ \ ~(Shared answer) -> bgroup "emulator" [bench "get" $ nfIO answer]
    ]
  where
    emulated = do
      (newServers, stop) <- emulatedServers
      -- The emulator gives each server a port of its own. A timeout below
      -- zero is none.
      let connect n timeout = M.newClient (replicate n M.defaultServerSpec)
            M.defaultOptions { optsServerSpecsToServers = newServers, optsTimeout = timeout }
      flip onException stop $ do
        one <- connect 1 (-1)
        four <- connect 4 (-1)
        timed <- connect 1 (optsTimeout M.defaultOptions)
        mapM_ preload [one, four, timed]
        return $ Shared (one, four, timed, mapM_ M.quit [one, four, timed] >> stop)
    -- The emulator, holding what the client's server holds, answering the
    -- request that @get/hit 16 B@ sends.
    answering = do
      build
      answer <- emulator [(k, v) | (k, v, _, _) <- stored]
      request <- evaluate (getRequest (wire (getKey tiny)))
      return $ Shared (answer request)

-- | Operations against a memcached started for the group, timed in wall-clock
-- time, and against four.
client :: FilePath -> Benchmark
client memcached = localOption WallTime $
  envWithCleanup (start 1) stopServers $ \ ~(Shared (c, connect, _)) -> bgroup "client"
    [ bgroup "get" $ map (hit c) [tiny, small, large, huge] <> [miss c]
    , bgroup "set" $ map (store c) [tiny, small, large, huge]
    , bgroup "delete" [deleteMiss c]
    , increment c
    , bgroup "getMany"
      [ getMany c "10" keys10, getMany c "100" keys100, getMany c "1000" keys1000
      , getMany c "100 x 1 KiB" kibKeys ]
    , bgroup "setMany" [setMany c]
    , bench "connect" $ whnfIO connect
    , envWithCleanup (start 4) stopServers $ \ ~(Shared (c4, _, _)) -> bgroup "4 servers"
      [ bgroup "getMany" [getMany c4 "1000" keys1000]
      , bgroup "get" [hit c4 tiny]
      ]
    ]
  where
    start n = startServers memcached memcachedArgs n M.defaultOptions

-- | Operations against a memcached started for the group, over TLS, timed in
-- wall-clock time, with certificates made in the directory.
tls :: FilePath -> FilePath -> Benchmark
tls memcached dir = localOption WallTime $
  envWithCleanup start stopServers $ \ ~(Shared (c, connect, _)) -> bgroup "tls"
    [ bgroup "get" [hit c tiny, hit c large]
    , bgroup "set" [store c tiny]
    , bgroup "getMany" [getMany c "100" keys100]
    , bench "connect" $ whnfIO connect
    ]
  where
    -- The certificates are made here, in the directory, so that only runs
    -- of this group make them.
    start = do
      (ca, chain, key) <- makeCertificates dir
      servers <- M.tlsServers M.defaultTLSOptions
        { M.tlsCAFile = Just ca, M.tlsServerName = Just "localhost" }
      startServers memcached
        (memcachedArgs <> ["-Z", "-o", "ssl_chain_cert=" <> chain <> ",ssl_key=" <> key]) 1
        M.defaultOptions { optsServerSpecsToServers = servers }

hit, store :: Client -> Sized -> Benchmark
hit c (name, k, _, _) = bench ("hit " <> name) $ nfIO (M.get c k)
store c (name, _, k, v) = bench name $ whnfIO (M.set c k v 0 0)

miss, deleteMiss, increment, setMany :: Client -> Benchmark
miss c = bench "miss" $ nfIO (M.get c missingKey)
deleteMiss c = bench "miss" $ whnfIO (M.delete c missingKey Nothing)
increment c = bench "increment" $ nfIO (M.increment c counterKey 1 Nothing Nothing)
setMany c = bench "100" $ nfIO (M.setMany c items100)

getMany :: Client -> String -> [Key] -> Benchmark
getMany c name keys = bench name $ nfIO (M.getMany c keys)

-- | Something a group sets up that has no 'NFData' instance, such as a
-- client. It is made in 'IO', so evaluating it is enough.
newtype Shared a = Shared a

instance NFData (Shared a) where
  rnf (Shared a) = a `seq` ()

-- | The memcached options of the client and tls groups.
memcachedArgs :: [String]
memcachedArgs = ["-m", "1024", "-I", "2m", "-t", "4", "-c", "4096"]

-- | Start memcached servers with the arguments, and a client of them with the
-- options, holding what 'preload' stores. Returns the client, an action that
-- connects a new client, asks for the version and quits, and one that stops
-- the client and the servers.
startServers :: FilePath -> [String] -> Int -> Options -> IO (Shared (Client, IO B.ByteString, IO ()))
startServers memcached args count options = do
  started <- startAll count
  let stop = mapM_ snd started
      specs = [ServerSpec "127.0.0.1" (show port) NoAuth | (port, _) <- started]
  flip onException stop $ do
    c <- M.newClient specs options
    preload c `onException` M.quit c
    return $ Shared (c, M.withClient specs options M.version, M.quit c >> stop)
  where
    startAll :: Int -> IO [(Int, IO ())]
    startAll 0 = return []
    startAll n = do
      server <- startMemcached memcached args
      (server :) <$> startAll (n - 1) `onException` snd server

stopServers :: Shared (Client, IO B.ByteString, IO ()) -> IO ()
stopServers (Shared (_, _, stop)) = stop

-- | A value the benchmarks use: its name, the key it is stored at for the
-- benchmarks that get it, the key the benchmarks that set it overwrite, and
-- the value.
type Sized = (String, Key, Key, Value)

tiny, small, large, huge :: Sized
tiny = sized "16 B" 16
small = sized "1 KiB" 1024
large = sized "100 KiB" 102400
huge = sized "1 MB" 1000000

sized :: String -> Int -> Sized
sized name size = (name, "bench:get:" <> tag, "bench:set:" <> tag, C.replicate size 'v')
  where tag = C.pack (show size)

getKey :: Sized -> Key
getKey (_, k, _, _) = k

-- | Keys of 16 B values, and of 1 KiB values.
keys10, keys100, keys1000, kibKeys :: [Key]
keys1000 = ["bench:many:" <> C.pack (show i) | i <- [1 .. 1000 :: Int]]
keys10 = take 10 keys1000
keys100 = take 100 keys1000
kibKeys = ["bench:kib:" <> C.pack (show i) | i <- [1 .. 100 :: Int]]

-- | What @setMany/100@ stores: 16 B values at keys of their own.
items100 :: [(Key, Value, M.Flags, M.Expiration)]
items100 = [("bench:setMany:" <> C.pack (show i), value tiny, 0, 0) | i <- [1 .. 100 :: Int]]
  where value (_, _, _, v) = v

-- | A key that is never stored, and the counter @increment@ adds to, which
-- starts with ten digits, so that it keeps as many.
missingKey, counterKey :: Key
missingKey = "bench:missing"
counterKey = "bench:counter"

-- | Everything the benchmarks get, and every key they overwrite.
stored :: [(Key, Value, M.Flags, M.Expiration)]
stored =
  [(k, v, 0, 0) | (_, getK, setK, v) <- [tiny, small, large, huge], k <- [getK, setK]]
  <> [(k, v, 0, 0) | let (_, _, _, v) = tiny, k <- keys1000]
  <> [(k, v, 0, 0) | let (_, _, _, v) = small, k <- kibKeys]
  <> items100
  <> [(counterKey, "1000000000", 0, 0)]

-- | Evaluate every key and value the benchmarks use, so that none is built
-- while one is timed.
build :: IO ()
build = evaluate $ rnf
  (tiny, small, large, huge, (keys10, keys100, keys1000, kibKeys), (missingKey, counterKey), (items100, stored))

-- | Store everything the benchmarks get, and every key they overwrite.
preload :: Client -> IO ()
preload c = build >> void (M.setMany c stored)

-- | Encode a key, failing if it is rejected.
wire :: B.ByteString -> WireKey
wire = either (error . show) id . encodeKey

-- | Force the whole encoded key by measuring it, failing if the key is
-- rejected so a benchmark can't quietly time the error path instead.
encodedLength :: B.ByteString -> Int
encodedLength = B.length . wireKey . wire
