{-# LANGUAGE OverloadedStrings #-}

module Main where

import           Control.Applicative      ((<|>))
import           Control.Concurrent       (newEmptyMVar, putMVar, takeMVar, threadDelay)
import           Control.Exception        (bracket, displayException, finally, onException)
import           Control.Monad            (filterM, forM, forM_, forever, replicateM, replicateM_, unless, void,
                                           when, (>=>))
import           Data.Bits                (xor)
import qualified Data.ByteString          as BS
import qualified Data.ByteString.Char8    as B
import           Data.Char                (isAscii)
import           Data.Foldable            (toList)
import           Data.IORef               (atomicModifyIORef', newIORef, readIORef, writeIORef)
import           Data.List                (intercalate, isInfixOf)
import           Data.Maybe               (isJust)
import           Data.Time.Clock.POSIX    (getPOSIXTime)
import qualified Database.Memcache.Client as M
import qualified Database.Memcache.ElastiCacheClient as EC
import qualified Database.Memcache.Internal.Cluster as Cluster
import qualified Database.Memcache.Internal.Ketama as K
import qualified Database.Memcache.Internal.Server as Server
import qualified Database.Memcache.Internal.Socket as Socket
import           Database.Memcache.Types  (ServerSpec (..))
import           Network.Socket           (Family (AF_INET), SocketOption (ReuseAddr),
                                           SocketType (Stream), bind, close, defaultProtocol,
                                           setSocketOption, socket, socketPort,
                                           tupleToHostAddress)
import qualified Network.Socket           as N
import qualified Network.Socket.ByteString as NB
import           System.Directory         (doesFileExist, findExecutable, getTemporaryDirectory,
                                           removeFile, removePathForcibly)
import qualified System.Directory         as Dir
import           System.Exit              (ExitCode (..))
import           System.IO                (hClose, hPutStr, openTempFile,
                                           openTempFileWithDefaultPermissions)
import           System.IO.Error          (ioeGetLocation)
import           System.Process           (ProcessHandle, callProcess, createProcess, getCurrentPid,
                                           getPid, getProcessExitCode, proc,
                                           readProcessWithExitCode, terminateProcess,
                                           waitForProcess)
import           System.Timeout           (timeout)
import           Test.Hspec
import qualified UnliftIO.Async           as Async
import           UnliftIO.Exception       (try, tryIO)
import           UnliftIO.Temporary       (withSystemTempDirectory)

main :: IO ()
main = do
  executable <- findExecutable "memcached"
  case executable of
    Nothing ->
      hspec $
        it "requires memcached" $
          pendingWith "memcached command not found"
    Just path ->
      withMemcached path [] $ \port ->
      withAuthfile $ \authfile ->
      withMemcached path ["-Y", authfile] $ \authPort ->
      withMemcacheds path 3 $ \clusterPorts ->
      -- 2 MiB of memory, and -M to report running out instead of evicting.
      withMemcached path ["-M", "-m", "2"] $ \fullPort ->
      withCertificates path $ \certificates ->
        hspec $ do
          describe "single server" $ integrationSpecs port
          describe "auth-file authentication" $ authSpecs authPort
          describe "three-server cluster" $ clusterSpecs clusterPorts
          describe "restarted server" $ restartSpecs path
          describe "paused server" $ pausedSpecs path
          describe "server at its connection limit" $ connectionLimitSpecs path authfile
          describe "Unix socket" $ unixSocketSpecs path
          describe "server out of memory" $ outOfMemorySpecs fullPort
          describe "server with a 256 MiB item size limit" $ largeItemSpecs path
          describe "server without CAS" $ noCasSpecs path
          describe "ElastiCache discovery" $ elastiCacheSpecs port
          describe "TLS" $ tlsSpecs path port authPort authfile certificates

integrationSpecs :: Int -> Spec
integrationSpecs port = beforeAll (newClient port) $ do
  it "reports its version" $ \client -> do
    version <- M.version client
    version `shouldSatisfy` (not . B.null)

  it "sets and gets values with flags and CAS" $ \client -> do
    cas <- M.set client "integration-set" "value" 7 0
    M.get client "integration-set" `shouldReturn` Just ("value", 7, cas)

  it "returns misses" $ \client ->
    M.get client "integration-missing" `shouldReturn` Nothing

  it "adds and replaces values" $ \client -> do
    stamp <- round . (* 1000000) <$> getPOSIXTime :: IO Integer
    let key = B.pack ("integration-add-" <> show port <> "-" <> show stamp)
    _ <- M.set client key "one" 0 0

    M.add client key "two" 0 0 `shouldReturn` Nothing

    M.replace client "integration-no-replace" "two" 0 0 Nothing `shouldReturn` Nothing

  it "updates values with CAS" $ \client -> do
    old <- M.set client "integration-cas" "old" 0 0
    new <- M.cas client "integration-cas" "new" 0 0 old

    new `shouldSatisfy` isJust

    M.cas client "integration-cas" "stale" 0 0 old `shouldReturn` Nothing

  it "deletes values" $ \client -> do
    _ <- M.set client "integration-delete" "value" 0 0

    M.delete client "integration-delete" Nothing `shouldReturn` True
    M.delete client "integration-delete" Nothing `shouldReturn` False

  it "touches and gets with expiry" $ \client -> do
    _ <- M.set client "integration-touch" "value" 0 0
    touched <- M.touch client "integration-touch" 60
    touched `shouldSatisfy` isJust

    gated <- M.gat client "integration-touch" 60
    gated `shouldSatisfy` isJust

    M.touch client "integration-no-touch" 60 `shouldReturn` Nothing

  it "tells a plain key from another key's base64 form" $ \client -> do
    -- " " is sent as IA== with the b flag.
    _ <- M.set client "IA==" "plain" 0 0
    _ <- M.set client " " "space" 0 0
    values <- M.getMany client ["IA==", " "]
    map (\(key, (value, _, _)) -> (key, value)) values
      `shouldMatchList` [("IA==", "plain"), (" ", "space")]

  it "gets many keys, including encoded keys" $ \client -> do
    _ <- M.set client "integration-many" "one" 0 0
    _ <- M.set client "integration key" "two" 0 0

    values <-
      M.getMany
        client
        [ "integration-many"
        , "integration key"
        , "integration-no-many"
        ]
    lookup "integration-many" values `shouldSatisfy` isJust
    lookup "integration key" values `shouldSatisfy` isJust

  it "sets many keys, including encoded keys, and gets them back" $ \client -> do
    let items = [("integration-set-many", "one", 1, 0), ("integration set many", "two", 2, 0)]
        keys = [key | (key, _, _, _) <- items]
    versions <- M.setMany client items
    map fst versions `shouldBe` keys
    values <- M.getMany client keys
    values `shouldMatchList`
      [(key, (value, flags, version)) | ((key, value, flags, _), (_, version)) <- zip items versions]

  it "sets a plain key and another key's base64 form separately" $ \client -> do
    -- " " is sent as IA== with the b flag.
    versions <- M.setMany client [("IA==", "plain", 0, 0), (" ", "space", 0, 0)]
    map fst versions `shouldBe` ["IA==", " "]
    M.getMany client ["IA==", " "] `shouldReturn`
      [(key, (value, 0, version)) | ((key, version), value) <- zip versions ["plain", "space"]]

  it "sets and gets many keys containing byte 0xa0" $ \client -> do
    -- In UTF-8, 0xa0 is the last byte of U+00E0 (C3 A0) and of the Cyrillic
    -- Er (D0 A0). Cut off at 0xa0, the third key is the fourth.
    let keys =
          ["integration-voil\xc3\xa0", "integration-city:\xd0\xa0\xd0\xbe", "integration-x\xa0", "integration-x"]
    versions <- M.setMany client [(key, key, 0, 0) | key <- keys]
    map fst versions `shouldBe` keys
    M.getMany client keys `shouldReturn` [(key, (key, 0, version)) | (key, version) <- versions]

  it "sets a key repeated in a batch to its last value" $ \client -> do
    let key = "integration-set-many-twice"
    [(_, old), (_, new)] <- M.setMany client [(key, "old", 0, 0), (key, "new", 0, 0)]
    new `shouldSatisfy` (/= old)
    M.get client key `shouldReturn` Just ("new", 0, new)

  it "deletes many keys, present and missing" $ \client -> do
    let keys = ["integration-delete-many", "integration delete many", "integration-delete-many-missing"]
    _ <- M.setMany client [(key, "value", 0, 0) | key <- take 2 keys]
    M.deleteMany client keys
    M.getMany client keys `shouldReturn` []
    -- Every key is missing now, which is not an error.
    M.deleteMany client keys

  it "gets many keys that increments created" $ \client -> do
    -- memcached echoes the key of an item an increment created raw, even when
    -- the request sent it as base64. Echoed, "integration-x\ny" would end its
    -- reply line at the newline and pass for "integration-x".
    let keys = ["integration-incr-many", "integration incr many", "integration-x\ny"]
    created <- mapM (\key -> M.increment client key 1 (Just (5, 0)) Nothing) keys
    map (fmap fst) created `shouldBe` replicate 3 (Just 5)
    plain <- M.set client "integration-x" "plain" 0 0
    M.getMany client (keys ++ ["integration-x"]) `shouldReturn`
      [(key, ("5", 0, version)) | (key, Just (_, version)) <- zip keys created]
        ++ [("integration-x", ("plain", 0, plain))]

  it "gets many keys after an append" $ \client -> do
    -- An append replaces the item, and memcached then echoes an encoded key raw.
    let keys = ["integration-append-many", "integration append many"]
    forM_ keys $ \key -> M.set client key "x" 0 0
    appended <- mapM (\key -> M.append client key "y" Nothing) keys
    appended `shouldSatisfy` all isJust
    M.getMany client keys `shouldReturn`
      [(key, ("xy", 0, version)) | (key, Just version) <- zip keys appended]

  it "increments and decrements counters" $ \client -> do
    _ <- M.delete client "integration-counter" Nothing
    incremented <- M.increment client "integration-counter" 2 (Just (10, 0)) Nothing
    incremented `shouldSatisfy` maybe False ((== 10) . fst)

    decremented <- M.decrement client "integration-counter" 3 (Just (0, 0)) Nothing
    decremented `shouldSatisfy` isJust

  it "reads the largest counter and flags values" $ \client -> do
    _ <- M.set client "integration-max" "18446744073709551614" maxBound 0
    fmap fst <$> M.increment client "integration-max" 1 (Just (0, 0)) Nothing `shouldReturn` Just maxBound
    result <- M.get client "integration-max"
    fmap (\(_, flags, _) -> flags) result `shouldBe` Just maxBound

  it "appends and prepends" $ \client -> do
    cas <- M.set client "integration-modify" "middle" 0 0
    appended <- M.append client "integration-modify" "-end" (Just cas)
    appended `shouldSatisfy` isJust

    prepended <- M.prepend client "integration-modify" "start-" Nothing
    prepended `shouldSatisfy` isJust

    result <- M.get client "integration-modify"
    fmap first result `shouldBe` Just "start-middle-end"

  it "appends and prepends only when the key exists and the CAS matches" $ \client -> do
    old <- M.set client "integration-modify-cas" "middle" 0 0
    Just appended <- M.append client "integration-modify-cas" "-end" (Just old)
    M.append client "integration-modify-cas" "-stale" (Just old) `shouldReturn` Nothing

    Just prepended <- M.prepend client "integration-modify-cas" "start-" (Just appended)
    M.prepend client "integration-modify-cas" "stale-" (Just old) `shouldReturn` Nothing

    M.get client "integration-modify-cas" `shouldReturn` Just ("start-middle-end", 0, prepended)

    M.append client "integration-no-modify" "-end" (Just old) `shouldReturn` Nothing
    M.prepend client "integration-no-modify" "start-" (Just old) `shouldReturn` Nothing

  it "modifies encoded keys" $ \client -> do
    _ <- M.set client "integration modify key" "middle" 0 0
    _ <- M.append client "integration modify key" "-end" Nothing
    result <- M.get client "integration modify key"
    fmap first result `shouldBe` Just "middle-end"

  it "flushes values" $ \client -> do
    _ <- M.set client "integration-flush" "value" 0 0
    M.flush client Nothing
    M.get client "integration-flush" `shouldReturn` Nothing

  it "reads stats" $ \client -> do
    stats <- M.stats client Nothing
    stats `shouldSatisfy` not . all (null . snd)

  -- Count connections over one socket kept open for the whole test, rather
  -- than through stats: stats closes the connection it used, which memcached
  -- notices only asynchronously, so each count through stats would leave a
  -- connection of its own that the next count might still see.
  it "closes the connection withClient opened" $ \_ ->
    withConnectionCount port $ \count -> do
      let -- memcached notices a closed connection asynchronously.
          waitFor expected attempts = do
            current <- count
            if current == expected || attempts <= (0 :: Int)
              then current `shouldBe` expected
              else threadDelay 10000 >> waitFor expected (attempts - 1)
          -- The count a previous test's closed connection leaves behind takes a
          -- moment to clear, so read the baseline only once two readings agree.
          settle attempts = do
            a <- count
            threadDelay 50000
            b <- count
            if a == b || attempts <= (0 :: Int) then return b else settle (attempts - 1)
      initial <- settle 100
      other <- M.withClient [ServerSpec "127.0.0.1" (show port) M.NoAuth] M.def $ \c -> do
        _ <- M.version c
        waitFor (initial + 1) 100
        return c
      waitFor initial 100
      -- Using the client afterwards keeps it reachable, so the garbage
      -- collector can't be what closed its connection.
      M.quit other

  it "roundtrips a large value" $ \client -> do
    let value = B.replicate 100000 'x'
    _ <- M.set client "integration-large" value 0 0
    result <- M.get client "integration-large"

    fmap first result `shouldBe` Just value

  it "roundtrips an encoded key" $ \client -> do
    _ <- M.set client "integration unsafe key" "value" 0 0
    result <- M.get client "integration unsafe key"

    fmap first result `shouldBe` Just "value"

  it "supports quit" M.quit

authSpecs :: Int -> Spec
authSpecs port = do
  it "serves a client with the right credentials" $ do
    client <- M.newClient [server (M.Auth "user" "secret")] M.def
    _ <- M.set client "integration-auth" "value" 0 0
    fmap first <$> M.get client "integration-auth" `shouldReturn` Just "value"

  it "rejects a wrong password" $ do
    client <- M.newClient [server (M.Auth "user" "wrong")] M.def
    M.get client "integration-auth" `shouldThrow` (== M.OpError M.TextAuthFail)

  it "rejects a client without credentials" $ do
    client <- M.newClient [server M.NoAuth] M.def
    M.get client "integration-auth" `shouldThrow` isBadCommand

  it "accepts a password containing ':'" $ do
    client <- M.newClient [server (M.Auth "colon" "se:cr:et")] M.def
    _ <- M.set client "integration-auth-colon" "value" 0 0
    fmap first <$> M.get client "integration-auth-colon" `shouldReturn` Just "value"

  -- memcached splits the credentials it is sent at spaces only, and its auth
  -- file ends a password only at CR, LF or NUL.
  it "accepts a username and a password containing a tab" $ do
    client <- M.newClient [server (M.Auth "tab\tuser" "tab\tsecret")] M.def
    _ <- M.set client "integration-auth-tab" "value" 0 0
    fmap first <$> M.get client "integration-auth-tab" `shouldReturn` Just "value"
 where
  server = ServerSpec "127.0.0.1" (show port)
  isBadCommand (M.ProtocolError (M.BadCommand _)) = True
  isBadCommand _ = False

-- | Tests against several servers.
clusterSpecs :: [Int] -> Spec
clusterSpecs ports = beforeAll newClusterClient $ do
  it "stores and reads back keys" $ \client -> do
    storeKeys client
    forM_ keys $ \key -> fmap first <$> M.get client key `shouldReturn` Just key

  it "stores each key on the server the ketama ring assigns it" $ \client -> do
    storeKeys client
    -- Ask each server on its own which keys it holds.
    held <- forM ports $ \port -> do
      single <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth] M.def
      found <- filterM (fmap isJust . M.get single) keys
      M.quit single
      return found
    -- Keys are hashed as given, not in the base64 form that keys with spaces
    -- are sent in.
    let ring = K.ring [(K.serverName "127.0.0.1" (B.pack (show port)), 1) | port <- ports]
        owner key = (ports !!) <$> K.owner ring (K.keyHash key)
    -- Before 0.5 only two servers got keys, so one of the three got none (#46).
    held `shouldSatisfy` (not . any null)
    held `shouldBe` [filter ((== Just port) . owner) keys | port <- ports]

  it "gets many keys in the order given" $ \client -> do
    storeKeys client
    values <- M.getMany client keys
    map fst values `shouldBe` keys

  it "sets and deletes many keys" $ \client -> do
    versions <- M.setMany client [(key, key, 0, 0) | key <- keys]
    map fst versions `shouldBe` keys
    values <- M.getMany client keys
    values `shouldBe` [(key, (key, 0, version)) | (key, version) <- versions]
    M.deleteMany client keys
    M.getMany client keys `shouldReturn` []

  -- The threads wait for each other's connections.
  it "runs batches from many threads over one connection to each server" $ \_ -> do
    client <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth | port <- ports]
      M.def { M.optsServerOptions = M.def { M.soNumResources = 1 }, M.optsTimeout = 10, M.optsServerRetries = 0 }
    Async.forConcurrently_ [1 .. 8 :: Int] $ \thread -> replicateM_ 10 $ do
      let mine = [(key <> B.pack ('-' : show thread), key) | key <- keys]
      versions <- M.setMany client [(key, value, 0, 0) | (key, value) <- mine]
      M.getMany client (map fst mine) `shouldReturn`
        [(key, (value, 0, version)) | ((key, value), (_, version)) <- zip mine versions]
      M.deleteMany client (map fst mine)
    M.quit client

  it "reads stats from every server" $ \client -> do
    stats <- M.stats client Nothing
    length stats `shouldBe` length ports

  it "flushes every server" $ \client -> do
    storeKeys client
    counts <- flushCounts client
    M.flush client Nothing
    flushCounts client `shouldReturn` map (+ 1) counts
    M.getMany client keys `shouldReturn` []

  -- Skipped, a server marked dead would keep its keys, and serve them once it
  -- is used again. The test's client has every server alive, so it can count
  -- the flushes and read every server's keys.
  it "flushes a server marked dead" $ \client -> do
    storeKeys client
    counts <- flushCounts client
    other <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth | port <- ports] M.def
    dead : _ <- toList <$> Cluster.getServers other
    -- A failure time in the future keeps the server marked dead.
    writeIORef (Server.failed dead) 1e10
    M.flush other Nothing
    flushCounts client `shouldReturn` map (+ 1) counts
    M.getMany client keys `shouldReturn` []
    readIORef (Server.failed dead) `shouldReturn` 1e10
    M.quit other
 where
  -- Keys with spaces are sent in base64.
  keys =
    [B.pack ("integration-cluster-" <> show n) | n <- [1 .. 300 :: Int]]
      <> [B.pack ("integration cluster " <> show n) | n <- [1 .. 60 :: Int]]
  storeKeys client = forM_ keys $ \key -> M.set client key key 0 0
  -- How many times each server has run flush_all, in server order.
  flushCounts client = do
    stats <- M.stats client Nothing
    return [maybe 0 (read @Int . B.unpack) (lookup "cmd_flush" s) | (_, s) <- stats]
  newClusterClient = do
    client <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth | port <- ports] M.def
    M.flush client Nothing
    return client

-- | memcached closes every connection when it stops, so a pool that held
-- several connections holds only closed ones once it is back.
restartSpecs :: FilePath -> Spec
restartSpecs executable = do
  it "isn't marked dead when the pool held several connections" $ do
    (port, client, server) <- withMemcached executable [] $ \port -> do
      client <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth]
        M.def { M.optsServerOptions = M.def { M.soNumResources = 3 } }
      [server] <- toList <$> Cluster.getServers client
      _ <- M.set client "integration-restart" "value" 0 0
      -- Hold three connections at once, so that the pool keeps three.
      Server.withSocket server $ \_ -> Server.withSocket server $ \_ ->
        Server.withSocket server $ \_ -> return ()
      return (port, client, server)
    -- That memcached has exited, closing all three. A new one starts empty,
    -- on the same port, which another process could take in between.
    withMemcachedOn executable [] port $ do
      M.get client "integration-restart" `shouldReturn` Nothing
      readIORef (Server.failed server) `shouldReturn` 0

  -- An increment mustn't be sent twice, so it can't be retried once sent. The
  -- client checks the pooled connection before sending it, finds it closed,
  -- and sends the increment once, on a new connection.
  it "sends an increment once, on a new connection, after a restart" $ do
    (port, client, server) <- withMemcached executable [] $ \port -> do
      client <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth] M.def
      [server] <- toList <$> Cluster.getServers client
      _ <- M.set client "integration-restart-counter" "0" 0 0
      return (port, client, server)
    withMemcachedOn executable [] port $ do
      other <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth] M.def
      _ <- M.set other "integration-restart-counter" "5" 0 0
      fmap fst <$> M.increment client "integration-restart-counter" 1 (Just (0, 0)) Nothing `shouldReturn` Just 6
      readIORef (Server.failed server) `shouldReturn` 0
      fmap first <$> M.get other "integration-restart-counter" `shouldReturn` Just "6"

-- | Tests against a memcached stopped with SIGSTOP while a request is on its
-- way, so that the request's reply times out, and the server carries the
-- request out once it continues.
pausedSpecs :: FilePath -> Spec
pausedSpecs executable = do
  it "doesn't send an increment again after its reply times out" $
    withPaused "integration-paused-counter" (Just "0") "incr_hits"
      (\client key -> void (M.increment client key 1 (Just (0, 0)) Nothing)) (Just "1")

  it "doesn't send an add again after its reply times out" $
    withPaused "integration-paused-add" Nothing "cmd_set"
      (\client key -> void (M.add client key "added" 0 0)) (Just "added")
 where
  -- Store the key's value, if any, then stop memcached and run the operation
  -- with a 300 ms timeout. memcached continues 650 ms later, after the first
  -- attempt's timeout and before a retry would start, 1 s after it. The
  -- operation must throw Timeout and mark the server dead, without a retry,
  -- and memcached must then carry the request out once: 300 ms after
  -- memcached continues, another client finds the key's value, and the stat
  -- counting such requests one higher than before. A retry would open a new
  -- connection, which asks for the server's version before it sends the
  -- request, so it can't send the request while memcached is stopped. It
  -- would start once memcached has continued, and send the request, which
  -- memcached would carry out too.
  withPaused key initial stat run expected =
    withMemcachedProcess executable [] $ \(port, process) -> do
      let spec = ServerSpec "127.0.0.1" (show port) M.NoAuth
      client <- M.newClient [spec]
        M.def { M.optsTimeout = 0.3, M.optsRetryDelay = 1 }
      other <- M.newClient [spec] M.def
      [server] <- toList <$> Cluster.getServers client
      mapM_ (\value -> M.set other key value 0 0) initial
      let counted = do
            [(_, stats)] <- M.stats other Nothing
            maybe (fail $ "no " <> B.unpack stat) (return . read @Int . B.unpack) (lookup stat stats)
      earlier <- counted
      -- Open the client's connection first, so the request is all that
      -- waits for memcached.
      _ <- M.get client key
      -- Whatever fails from the STOP on, continue memcached: it acts on the
      -- SIGTERM that ends it after the test only once it continues.
      -- Otherwise it continues 650 ms after the operation starts, whether or
      -- not the operation has finished. Give the operation 5 s more, so that
      -- one that never ends fails the test rather than hanging it, and cancel
      -- it if it is still running then.
      result <- (signal "STOP" process >> waitStopped process
                  >> Async.withAsync (run client key) (\running -> do
                       threadDelay 650000
                       signal "CONT" process
                       timeout 5000000 (try (Async.wait running))))
        `finally` signal "CONT" process
      result `shouldBe` Just (Left (M.ClientError M.Timeout))
      readIORef (Server.failed server) >>= (`shouldNotBe` 0)
      threadDelay 300000
      fmap first <$> M.get other key `shouldReturn` expected
      counted `shouldReturn` earlier + 1

-- | Tests against a memcached at its connection limit, which answers a new
-- connection with ERROR Too many open connections and closes it. Each test
-- starts a memcached that takes few connections, and holds connections to it
-- until it turns one away.
connectionLimitSpecs :: FilePath -> FilePath -> Spec
connectionLimitSpecs executable authfile = do
  it "counts a server at its connection limit against it, and uses it again once it has room" $
    atLimit [] M.NoAuth

  -- With credentials, the request sent before them, to check that the
  -- server is in auth-file mode, gets the line.
  it "does the same when the client has credentials" $
    atLimit ["-Y", authfile] (M.Auth "user" "secret")
 where
  atLimit args auth =
    withMemcached executable (["-c", "64"] ++ args) $ \port -> do
      -- A server marked dead is tried again at once, so that a get shows
      -- when memcached has room again.
      client <- M.newClient [ServerSpec "127.0.0.1" (show port) auth]
        M.def { M.optsRetryDelay = 0.01, M.optsDeadTimeout = 0 }
      [server] <- toList <$> Cluster.getServers client
      withConnectionsHeld port $ do
        M.get client "integration-limit"
          `shouldThrow` (== M.ProtocolError (M.ServerError "Too many open connections"))
        readIORef (Server.failed server) >>= (`shouldNotBe` 0)
      -- memcached notices the closed connections asynchronously. A try that
      -- it turns away takes about 20 ms, wait included, so this gives it
      -- about 5 s.
      let untilRoom attempts = do
            result <- try (M.get client "integration-limit")
            case result of
              Left (M.ProtocolError (M.ServerError _)) | attempts > (0 :: Int) ->
                threadDelay 10000 >> untilRoom (attempts - 1)
              _ -> result `shouldBe` Right Nothing
      untilRoom 250

-- | Tests against a memcached that listens on a Unix socket.
unixSocketSpecs :: FilePath -> Spec
unixSocketSpecs executable =
  it "sets and gets through a memcached:/// URI" $
    withSocketPath $ \path -> do
      -- memcached makes its socket at the path's bytes, which ssHost holds
      -- one per Char. Outside ASCII, the path's Chars needn't be its bytes:
      -- under a UTF-8 or the POSIX locale they aren't. The URI below encodes
      -- the Chars, so the test is pending for a path that isn't ASCII.
      unless (all isAscii path) $
        pendingWith $ "the socket's path isn't ASCII: " <> show path
      -- With -s, memcached listens on the socket alone. The port only names
      -- its pid file.
      port <- freePort
      withMemcachedOn executable ["-s", path, "-a", "0700"] port $ do
        -- The path is percent-encoded, but for its slashes and unreserved
        -- characters, as in the spec's test of the same URI, in case the
        -- temporary directory's name has an ASCII character a URI can't hold
        -- as it is, such as a space, or an @, which a socket path's URI must
        -- write as %40.
        let unreserved = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "-._~"
            hex = B.index "0123456789ABCDEF"
            escape c
              | c == '/' || c `elem` unreserved = [c]
              | otherwise = ['%', hex (fromEnum c `div` 16), hex (fromEnum c `mod` 16)]
        spec <- either fail return $ M.parseServerSpec ("memcached://" <> concatMap escape path)
        ssHost spec `shouldBe` path
        client <- M.newClient [spec] M.def
        cas <- M.set client "integration-unix" "value" 5 0
        M.get client "integration-unix" `shouldReturn` Just ("value", 5, cas)

-- | Tests against a server that reports running out of memory instead of
-- evicting.
outOfMemorySpecs :: Int -> Spec
outOfMemorySpecs port =
  it "reports a counter it has no memory to create as a status, and isn't marked dead" $ do
    client <- newClient port
    -- 200 batches of 256 small values need over twice the server's 2 MiB.
    let batch n = [(B.pack ("integration-fill-" <> show (n * 256 + i)), "x", 0, 0) | i <- [0 .. 255]]
    mapM_ (M.setMany client . batch) [0 .. 199 :: Int] `shouldThrow` (== M.OpError M.ErrOutOfMemory)
    -- The counter needs as much memory as one of the values, so there is none
    -- left for it either: memcached replies "Out of memory allocating new item".
    M.increment client "integration-counter" 1 (Just (0, 0)) Nothing `shouldThrow` (== M.OpError M.ErrOutOfMemory)
    fmap first <$> M.get client "integration-fill-0" `shouldReturn` Just "x"

-- | Tests against a memcached started with -I 256m, which stores values over
-- 128 MiB. It needs -m of at least twice that, but takes memory only as it
-- stores items.
largeItemSpecs :: FilePath -> Spec
largeItemSpecs executable =
  it "stores a value over 128 MiB and reads it back" $
    withMemcached executable ["-I", "256m", "-m", "1024"] $ \port -> do
      -- Each attempt has 10 s, as sending or reading the value can take
      -- longer than the default 750 ms on a busy machine.
      client <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth]
        M.def { M.optsTimeout = 10 }
      let key = "integration-over-128-mib"
          value = B.replicate (128 * 1024 * 1024 + 1) 'v'
      version <- M.set client key value 5 0
      M.get client key `shouldReturn` Just (value, 5, version)
      M.gat client key 0 `shouldReturn` Just (value, 5, version)
      M.getMany client [key] `shouldReturn` [(key, (value, 5, version))]
      M.quit client

-- | Tests against a memcached started with -C, which gives every value
-- version 0.
noCasSpecs :: FilePath -> Spec
noCasSpecs executable =
  it "doesn't store a cas or replace with the version 0 that get returns" $
    withMemcached executable ["-C"] $ \port -> do
      -- Not newClient, which flushes: without CAS, a flush also hides values
      -- stored later in the same second.
      client <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth] M.def
      let key = "integration-no-cas"
      _ <- M.set client key "old" 0 0
      Just (_, _, version) <- M.get client key
      version `shouldBe` 0
      M.cas client key "new" 0 0 version `shouldReturn` Nothing
      M.replace client key "new" 0 0 (Just version) `shouldReturn` Nothing
      M.get client key `shouldReturn` Just ("old", 0, 0)
      M.quit client

-- | ElastiCache discovery against plain memcached, which has no config
-- command: it answers config get cluster with ERROR and keeps the connection
-- open.
elastiCacheSpecs :: Int -> Spec
elastiCacheSpecs port =
  it "throws when the endpoint isn't ElastiCache" $ do
    -- The endpoint check only looks for ".cfg" somewhere in the URI.
    endpoint <- either fail pure $
      EC.parseConfigurationEndpoint ("memcached://127.0.0.1:" <> show port <> "/x.cfg")
    -- The outer timeout turns a hang into a failure.
    timeout 5000000 (EC.newClient M.def endpoint 3600) `shouldThrow`
      (== M.DiscoveryError "Configuration endpoint replied: ERROR")

-- | Tests against a memcached serving TLS (-Z) with a certificate the run's
-- CA issued, each with its own memcached, and against the memcacheds without
-- TLS at the ports given, the second in auth-file mode.
tlsSpecs :: FilePath -> Int -> Int -> FilePath -> Either String Certificates -> Spec
tlsSpecs executable plainPort authPort authfile certificates = do
  it "runs single-key operations" $ serving False [] $ \certs port -> do
    servers <- trusting certs Nothing Nothing
    client <- tlsClient servers "localhost" port M.NoAuth
    version <- M.version client
    version `shouldSatisfy` (not . B.null)
    cas <- M.set client "integration-tls" "middle" 7 0
    M.get client "integration-tls" `shouldReturn` Just ("middle", 7, cas)
    M.add client "integration-tls" "other" 0 0 `shouldReturn` Nothing
    Just appended <- M.append client "integration-tls" "-end" (Just cas)
    Just prepended <- M.prepend client "integration-tls" "start-" (Just appended)
    M.get client "integration-tls" `shouldReturn` Just ("start-middle-end", 7, prepended)
    fmap first <$> M.gat client "integration-tls" 60 `shouldReturn` Just "start-middle-end"
    fmap fst <$> M.increment client "integration-tls-counter" 2 (Just (10, 0)) Nothing `shouldReturn` Just 10
    fmap fst <$> M.decrement client "integration-tls-counter" 3 Nothing Nothing `shouldReturn` Just 7
    M.delete client "integration-tls" Nothing `shouldReturn` True
    M.get client "integration-tls" `shouldReturn` Nothing
    M.quit client

  it "runs batches" $ serving False [] $ \certs port -> do
    servers <- trusting certs Nothing Nothing
    client <- tlsClient servers "localhost" port M.NoAuth
    let keys = ["integration-tls-many", "integration tls many", "integration-tls-many-3"]
    versions <- M.setMany client [(key, key, 0, 0) | key <- keys]
    map fst versions `shouldBe` keys
    M.getMany client keys `shouldReturn` [(key, (key, 0, version)) | (key, version) <- versions]
    M.deleteMany client keys
    M.getMany client keys `shouldReturn` []
    M.quit client

  -- The second time, each server has a connection open, and the batches go to
  -- both at once.
  it "runs batches on two servers" $ serving False [] $ \certs port -> serving False [] $ \_ other -> do
    servers <- trusting certs Nothing Nothing
    client <- M.newClient [ServerSpec "localhost" (show p) M.NoAuth | p <- [port, other]]
      M.def { M.optsServerSpecsToServers = servers }
    let items = [(B.pack ("integration-tls-two-" <> show i), B.replicate (i * 100) 'v') | i <- [1 .. 300 :: Int]]
    replicateM_ 2 $ do
      versions <- M.setMany client [(key, value, 0, 0) | (key, value) <- items]
      M.getMany client (map fst items) `shouldReturn`
        [(key, (value, 0, version)) | ((key, value), (_, version)) <- zip items versions]
    M.quit client

  -- memcached before 1.6.39 can stall a pipelined batch over TLS if a record
  -- holds the end of a value begun in an earlier record, and then another
  -- request. Each of these batches would have such a record if it were cut
  -- into records regardless of its requests. The last has requests of exactly
  -- 16 KiB, the most a record holds, and of a byte more, and two requests
  -- that together are exactly 16 KiB.
  forM_ [ ("200 short values", replicate 200 300)
        , ("3 values longer than a record", replicate 3 20000)
        , ("values of about 16 KiB and 8 KiB", concat [[16320 + i, 8120 + i, 8120 + i] | i <- [0 .. 32]]) ] $
    \(name, sizes) -> it ("runs batches of " <> name) $ serving False [] $ \certs port -> do
      servers <- trusting certs Nothing Nothing
      client <- tlsClient servers "localhost" port M.NoAuth
      let keyFor i = B.pack ("integration-tls-" <> show (length sizes) <> "-" <> show i)
          items = [(keyFor i, B.replicate size 'v') | (i, size) <- zip [1 :: Int ..] sizes]
          keys = map fst items
      versions <- M.setMany client [(key, value, 0, 0) | (key, value) <- items]
      map fst versions `shouldBe` keys
      M.getMany client keys `shouldReturn` [(key, (value, 0, version)) | ((key, value), (_, version)) <- zip items versions]
      M.deleteMany client keys
      M.getMany client keys `shouldReturn` []
      M.quit client

  -- memcached, 1.6.47 too, can stall a pipelined batch over TLS if a request
  -- line runs across records. Each of these batches nearly fills two records;
  -- cut into records regardless of their requests, about a third would stall.
  it "runs getMany batches that fill two records" $ serving False [] $ \certs port -> do
    servers <- trusting certs Nothing Nothing
    client <- tlsClient servers "localhost" port M.NoAuth
    forM_ [100 .. 160] $ \len -> do
      let keyFor i = B.take len (B.pack ("integration-tls-" <> show len <> "-" <> show i <> "-") <> B.replicate len 'k')
          -- One batch: it holds up to 256 requests, plus the no-op.
          requests = [Socket.getManyRequest (Socket.WireKey (keyFor i) False) i | i <- [0 .. 255]]
          count = length (takeWhile (<= 2 * 16384 - B.length Socket.noOpRequest) (scanl1 (+) (map B.length requests)))
      M.getMany client (map keyFor [0 .. count - 1]) `shouldReturn` []
    M.quit client

  -- A value longer than a TLS record, which holds at most 16 KiB.
  it "roundtrips a large value, reads stats and flushes" $ serving False [] $ \certs port -> do
    servers <- trusting certs Nothing Nothing
    client <- tlsClient servers "localhost" port M.NoAuth
    let value = B.replicate 100000 'x'
    version <- M.set client "integration-tls-large" value 0 0
    M.get client "integration-tls-large" `shouldReturn` Just (value, 0, version)
    stats <- M.stats client Nothing
    stats `shouldSatisfy` not . all (null . snd)
    M.flush client Nothing
    M.get client "integration-tls-large" `shouldReturn` Nothing
    M.quit client

  it "authenticates" $ serving False ["-Y", authfile] $ \certs port -> do
    servers <- trusting certs Nothing Nothing
    client <- tlsClient servers "localhost" port (M.Auth "user" "secret")
    _ <- M.set client "integration-tls-auth" "value" 0 0
    fmap first <$> M.get client "integration-tls-auth" `shouldReturn` Just "value"
    wrong <- tlsClient servers "localhost" port (M.Auth "user" "wrong")
    M.get wrong "integration-tls-auth" `shouldThrow` (== M.OpError M.TextAuthFail)
    M.quit client

  -- memcached answers ElastiCache's config command with ERROR, which the
  -- client reads only through a TLS connection to the endpoint.
  it "connects to an ElastiCache endpoint through TLS" $ serving False [] $ \certs port -> do
    servers <- trusting certs Nothing Nothing
    endpoint <- either fail pure $
      EC.parseConfigurationEndpoint ("memcached://localhost:" <> show port <> "/x.cfg")
    timeout 5000000 (EC.newClient M.def { M.optsServerSpecsToServers = servers } endpoint 3600)
      `shouldThrow` (== M.DiscoveryError "Configuration endpoint replied: ERROR")

  -- memcached sends a close_notify alert before it closes a connection that
  -- sat idle for too long, which the check before an add finds waiting.
  it "sends an add on a new connection once the server has closed the idle one" $
    serving False ["-o", "idle_timeout=1"] $ \certs port -> do
      servers <- trusting certs Nothing Nothing
      client <- M.newClient [ServerSpec "localhost" (show port) M.NoAuth]
        M.def { M.optsServerRetries = 1, M.optsServerSpecsToServers = servers }
      [server] <- toList <$> Cluster.getServers client
      _ <- M.set client "integration-tls-idle" "value" 0 0
      -- memcached looks for idle connections about once a second. Another
      -- client, kept busy, sees when it has closed the first one's.
      other <- tlsClient servers "localhost" port M.NoAuth
      let waitClosed attempts = do
            [(_, stats)] <- M.stats other Nothing
            let kicks = lookup "idle_kicks" stats
            if kicks /= Just "0" || attempts <= (0 :: Int)
              then kicks `shouldBe` Just "1"
              else threadDelay 100000 >> waitClosed (attempts - 1)
      waitClosed 100
      M.add client "integration-tls-idle-add" "value" 0 0 >>= (`shouldSatisfy` isJust)
      readIORef (Server.failed server) `shouldReturn` 0
      M.quit client
      M.quit other

  -- The server's certificate is for localhost, not 127.0.0.1.
  it "checks the certificate for the server name given instead of the host" $ serving False [] $ \certs port -> do
    servers <- trusting certs (Just "localhost") Nothing
    client <- tlsClient servers "127.0.0.1" port M.NoAuth
    _ <- M.set client "integration-tls-name" "value" 0 0
    fmap first <$> M.get client "integration-tls-name" `shouldReturn` Just "value"
    M.quit client
    byHost <- trusting certs Nothing Nothing
    other <- tlsClient byHost "127.0.0.1" port M.NoAuth
    M.version other `shouldThrow` certificateRefused "NameMismatch \"127.0.0.1\""

  -- A refused certificate is the client's fault, like refused credentials.
  it "refuses a certificate for another name, without marking the server failed" $
    serving False [] $ \certs port -> do
      servers <- trusting certs (Just "memcached.invalid") Nothing
      client <- tlsClient servers "localhost" port M.NoAuth
      [server] <- toList <$> Cluster.getServers client
      M.version client `shouldThrow` certificateRefused "NameMismatch \"memcached.invalid\""
      readIORef (Server.failed server) `shouldReturn` 0

  it "refuses a certificate from a CA it doesn't trust" $ serving False [] $ \_ port -> do
    -- The system's CAs, which don't include the run's.
    loaded <- tryIO (M.tlsServers M.def)
    case loaded of
      Left err -> pendingWith (displayException err)
      Right servers -> do
        client <- tlsClient servers "localhost" port M.NoAuth
        M.version client `shouldThrow` certificateRefused "UnknownCA"

  -- The client's certificate is from the run's CA and for localhost too, but
  -- only for client authentication.
  it "refuses a certificate that isn't for a server" $ servingWith clientCert False [] $ \certs port -> do
    servers <- trusting certs Nothing Nothing
    client <- tlsClient servers "localhost" port M.NoAuth
    M.version client `shouldThrow` certificateRefused "LeafKeyPurposeNotAllowed"

  -- tls checks this itself too, but only after its hook that checks the
  -- certificate, and throws its own exception.
  it "refuses a certificate whose key may not sign, without marking the server failed" $
    servingWith encipheringCert False [] $ \certs port -> do
      servers <- trusting certs Nothing Nothing
      client <- tlsClient servers "localhost" port M.NoAuth
      [server] <- toList <$> Cluster.getServers client
      M.version client `shouldThrow` certificateRefused "LeafKeyUsageNotAllowed"
      readIORef (Server.failed server) `shouldReturn` 0

  -- The same settings without the certificate fail, which shows that the
  -- server asks for one, as do settings with the server's certificate, which
  -- isn't for a client. Under TLS 1.3, memcached refuses them after the
  -- handshake, which tls before 2.0 learns of only from the first exchange.
  it "sends a client certificate to a server that requires one" $ serving True [] $ \certs port -> do
    servers <- trusting certs Nothing (Just (clientCert certs))
    client <- tlsClient servers "localhost" port M.NoAuth
    _ <- M.set client "integration-tls-client" "value" 0 0
    fmap first <$> M.get client "integration-tls-client" `shouldReturn` Just "value"
    M.quit client
    noCert <- trusting certs Nothing Nothing
    without <- tlsClient noCert "localhost" port M.NoAuth
    M.version without `shouldThrow` (== M.ClientError (M.InvalidAuthentication "server requires a client certificate"))
    serverOnly <- trusting certs Nothing (Just (serverCert certs))
    wrong <- tlsClient serverOnly "localhost" port M.NoAuth
    M.version wrong `shouldThrow` (== M.ClientError (M.InvalidAuthentication "server refused the client certificate"))

  -- Only the server's alert is taken for a refusal of the client's
  -- certificate. Here the first record after the handshake, from a server
  -- that took the certificate, fails tls's integrity check instead.
  it "throws a TLS failure while the server could still refuse the client certificate as an IOException" $
    serving True [] $ \certs port -> withCorruptingProxy True port $ \proxyPort _ -> do
      servers <- trusting certs Nothing (Just (clientCert certs))
      client <- M.newClient [ServerSpec "localhost" (show proxyPort) M.NoAuth]
        M.def { M.optsServerRetries = 1, M.optsServerSpecsToServers = servers }
      [server] <- toList <$> Cluster.getServers client
      M.version client `shouldThrow` ((== "TLS") . ioeGetLocation)
      readIORef (Server.failed server) >>= (`shouldNotBe` 0)

  -- memcached without TLS takes the handshake for a command it doesn't know,
  -- or in auth-file mode for one sent before authenticating. In auth-file
  -- mode, it closes some connections without a reply instead, depending on
  -- the handshake's random bytes, which the retries get past.
  forM_ [ ("UnknownOp", "", plainPort, M.UnknownOp "ERROR in reply to the TLS handshake; the port isn't serving TLS")
        , ( "BadCommand", " in auth-file mode", authPort
          , M.BadCommand "unauthenticated in reply to the TLS handshake; the port isn't serving TLS" ) ] $
    \(name, mode, plaintext, err) ->
      it ("throws " <> name <> " naming TLS for a port that isn't serving TLS" <> mode) $ do
        loaded <- tryIO (M.tlsServers M.def)
        case loaded of
          Left reason -> pendingWith (displayException reason)
          Right servers -> do
            client <- M.newClient [ServerSpec "127.0.0.1" (show plaintext) M.NoAuth]
              M.def { M.optsServerRetries = 5, M.optsServerSpecsToServers = servers }
            [server] <- toList <$> Cluster.getServers client
            M.version client `shouldThrow` (== M.ProtocolError err)
            readIORef (Server.failed server) `shouldReturn` 0

  -- memcached at its connection limit sends its line before any handshake.
  -- The connections are held through a listener without TLS, on a port of
  -- its own.
  it "counts a server at its connection limit against it" $
    servingAndPort serverCert False (\held -> ["-c", "64", "-l", "notls:127.0.0.1:" <> show held]) $
      \certs port held -> do
        servers <- trusting certs Nothing Nothing
        client <- tlsClient servers "localhost" port M.NoAuth
        [server] <- toList <$> Cluster.getServers client
        withConnectionsHeld held $ do
          M.get client "integration-tls-limit"
            `shouldThrow` (== M.ProtocolError (M.ServerError "Too many open connections"))
          readIORef (Server.failed server) >>= (`shouldNotBe` 0)

  -- A record changed on the way fails tls's integrity check.
  it "throws a TLS failure after the handshake as an IOException" $ serving False [] $ \certs port ->
    withCorruptingProxy False port $ \proxyPort corruptNext -> do
      servers <- trusting certs Nothing Nothing
      client <- M.newClient [ServerSpec "localhost" (show proxyPort) M.NoAuth]
        M.def { M.optsServerRetries = 0, M.optsServerSpecsToServers = servers }
      _ <- M.set client "integration-tls-corrupt" "value" 0 0
      corruptNext
      M.get client "integration-tls-corrupt" `shouldThrow` ((== "TLS") . ioeGetLocation)

  -- The proxy holds back the last byte of each reply, which takes one record,
  -- and then sends it, or closes the connection.
  it "doesn't wait for the rest of a record" $ serving False [] $ \certs port -> do
    holding <- newIORef False
    held <- newEmptyMVar
    finish <- newEmptyMVar
    let relay send from = do
          bytes <- NB.recv from 65536
          goOn <- if BS.null bytes then return False else send bytes
          when goOn $ relay send from
        toServer server bytes = True <$ NB.sendAll server bytes
        toClient client bytes = do
          hold <- readIORef holding
          let (start, end) = BS.splitAt (BS.length bytes - 1) bytes
          NB.sendAll client start
          goOn <- if hold then putMVar held () >> takeMVar finish else return True
          goOn <$ when goOn (NB.sendAll client end)
    withProxy port (\client server -> Async.race_ (relay (toServer server) client) (relay (toClient client) server)) $
      \proxyPort -> do
        servers <- trusting certs Nothing Nothing
        [server] <- servers M.def [ServerSpec "localhost" (show proxyPort) M.NoAuth]
        Server.withSocket server $ \connection -> do
          writeIORef holding True
          let receive = Socket.recvMore connection Nothing
              receiveStart = do
                Socket.sendRaw connection Socket.versionRequest
                takeMVar held
                -- The record's header, and then the rest but for the last byte.
                Just [header, rest] <- timeout 5000000 (replicateM 2 receive)
                (header, rest) `shouldSatisfy` (\(h, r) -> h == 5 && r > 0)
                Socket.isReadable connection `shouldReturn` False
          receiveStart
          putMVar finish True
          receive `shouldReturn` 1
          reply <- Socket.takeResponse connection Nothing
          either (const "") Socket.responseCode reply `shouldBe` "VERSION"
          receiveStart
          putMVar finish False
          receive `shouldThrow` ((== "TLS") . ioeGetLocation)
 where
  serving = servingWith serverCert
  -- Run a test against a memcached serving TLS with the run's certificate
  -- that the function picks, started with the extra arguments, and
  -- requiring a client certificate the run's CA issued if asked to. Pending
  -- without certificates.
  servingWith pick requireCert args test =
    servingAndPort pick requireCert (const args) (\certs port _ -> test certs port)
  -- Like servingWith, with extra arguments made from another free port,
  -- which the test is given too.
  servingAndPort pick requireCert args test = case certificates of
    Left reason -> pendingWith reason
    Right certs -> do
      let (chain, key) = pick certs
          options = ["ssl_chain_cert=" <> chain, "ssl_key=" <> key]
            <> if requireCert then ["ssl_ca_cert=" <> caFile certs, "ssl_verify_mode=2"] else []
      withMemcachedAndPort executable (\other -> ["-Z", "-o", intercalate "," options] <> args other) $
        \(port, other, _) -> test certs port other
  -- Servers that trust the run's CA, with the server name and client
  -- certificate given.
  trusting certs name cert =
    M.tlsServers M.def { M.tlsCAFile = Just (caFile certs), M.tlsServerName = name, M.tlsClientCert = cert }

newClient :: Int -> IO M.Client
newClient port = do
  client <- M.newClient [ServerSpec "127.0.0.1" (show port) M.NoAuth] M.def
  M.flush client Nothing
  return client

first :: (a, b, c) -> a
first (value, _, _) = value

-- | Run an action that can read memcached's @curr_connections@ over a single
-- socket, opened before the action and closed after it. Counting connections
-- this way keeps the counting itself from opening and closing connections,
-- which memcached notices only asynchronously. A count that takes more than
-- 5 s fails, so that a memcached that stops answering fails the test rather
-- than hanging it.
withConnectionCount :: Int -> (IO Int -> IO a) -> IO a
withConnectionCount port action = bracket open close $ \sock -> action (currConnections sock)
 where
  open = do
    sock <- socket AF_INET Stream defaultProtocol
    N.connect sock (N.SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))
      `onException` close sock
    return sock
  -- Send a plain stats request and read its reply up to the END line.
  currConnections sock = do
    reply <- timeout 5000000 (NB.sendAll sock "stats\r\n" >> recvToEnd sock "")
    case reply of
      Just r  -> return (fromReply r)
      Nothing -> fail "memcached didn't answer a stats request within 5 s"
  recvToEnd sock acc = do
    chunk <- NB.recv sock 4096
    if B.null chunk
      then fail "memcached closed the stats connection"
      else let reply = acc <> chunk
           in if "END\r\n" `B.isSuffixOf` reply then return reply else recvToEnd sock reply
  fromReply reply =
    case [n | line <- B.lines reply, ["STAT", "curr_connections", n] <- [B.words line]] of
      value:_ -> read (B.unpack value)
      []      -> 0

-- | Hold connections to memcached until it turns one away with ERROR Too many
-- open connections, as it does at its connection limit, then run the action,
-- and close the connections held once it is done. Each connection sends a
-- version request: memcached answers it on a connection it has taken, with
-- its version, or CLIENT_ERROR in auth-file mode, and sends the line to one
-- it turns away whatever that sent. Fails if memcached takes 1,000
-- connections, or closes one without a reply, or doesn't answer one within
-- 5 s.
withConnectionsHeld :: Int -> IO a -> IO a
withConnectionsHeld port action = hold (1000 :: Int)
 where
  -- Each connection is held open until the action, run once memcached has
  -- turned one away, is done.
  hold attempts = bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
    N.connect sock (N.SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))
    NB.sendAll sock "version\r\n"
    reply <- timeout 5000000 (recvReply sock "")
    case reply of
      Just "ERROR Too many open connections\r\n" -> action
      Just "" -> fail "memcached closed a connection without answering its version request"
      Just _ | attempts > 1 -> hold (attempts - 1)
      Just _ -> fail "memcached took 1,000 connections without turning one away"
      Nothing -> fail "memcached didn't answer a version request within 5 s"
  -- Read up to the end of the first line, or until memcached closes the
  -- connection.
  recvReply sock acc = do
    chunk <- NB.recv sock 1024
    let reply = acc <> chunk
    if B.null chunk || "\n" `B.isSuffixOf` reply then return reply else recvReply sock reply

-- | Run an action against a memcached started with the given extra
-- arguments on a free port.
withMemcached
  :: FilePath
  -> [String]
  -> (Int -> IO a)
  -> IO a
withMemcached executable args action = withMemcachedProcess executable args (action . fst)

-- | Like 'withMemcached', giving the action memcached's process too.
withMemcachedProcess
  :: FilePath
  -> [String]
  -> ((Int, ProcessHandle) -> IO a)
  -> IO a
withMemcachedProcess executable args action =
  withMemcachedAndPort executable (const args) (\(port, _, process) -> action (port, process))

-- | Like 'withMemcachedProcess', with extra arguments made from another free
-- port, which the action is given too.
withMemcachedAndPort
  :: FilePath
  -> (Int -> [String])
  -> ((Int, Int, ProcessHandle) -> IO a)
  -> IO a
withMemcachedAndPort executable args = bracket (start (5 :: Int)) (\(_, _, process) -> stopMemcached process)
 where
  -- Another process can take a port before memcached listens on it, as
  -- when several runs of these tests share a machine. memcached then exits,
  -- so try other ports.
  start attempts = do
    port <- freePort
    other <- freePort
    started <- startMemcached executable (args other) port
    case started of
      Right process -> return (port, other, process)
      Left status
        | attempts > 1 -> start (attempts - 1)
        | otherwise -> fail $ "memcached exited before becoming ready: " <> show status

-- | Run an action against a memcached started with the given extra
-- arguments on the given port, and stop it once the action is done.
withMemcachedOn
  :: FilePath
  -> [String]
  -> Int
  -> IO a
  -> IO a
withMemcachedOn executable args port action =
  withMemcachedProcessOn executable args port (const action)

-- | Like 'withMemcachedOn', giving the action memcached's process.
withMemcachedProcessOn
  :: FilePath
  -> [String]
  -> Int
  -> (ProcessHandle -> IO a)
  -> IO a
withMemcachedProcessOn executable args port = bracket acquire stopMemcached
 where
  acquire = startMemcached executable args port
    >>= either (\status -> fail $ "memcached exited before becoming ready: " <> show status) return

-- | Send a signal, such as @STOP@ or @CONT@, to a process with kill(1).
signal :: String -> ProcessHandle -> IO ()
signal name process = do
  pid <- getPid process
  mapM_ (\p -> callProcess "kill" ["-" <> name, show p]) pid

-- | Wait until every thread of a process sent @STOP@ has stopped. kill(1)
-- returns once the signal is pending: on Linux one thread takes it and only
-- then stops the others, which until then can still read and answer a
-- request. A stopped thread is in state T, or t if the process is traced, as
-- under strace. Where there is no @\/proc@ to check, wait a moment instead.
waitStopped :: ProcessHandle -> IO ()
waitStopped process = getPid process >>= mapM_ (go (500 :: Int))
  where
    go 0 pid = fail $ "process " <> show pid <> " did not stop within 5 s of SIGSTOP"
    go attempts pid = do
      let dir = "/proc/" <> show pid <> "/task/"
      checkable <- Dir.doesDirectoryExist dir
      if not checkable then threadDelay 100000 else do
        threads <- Dir.listDirectory dir
        -- A thread's state follows its name, which is in parentheses.
        states <- forM threads $ \thread ->
          B.take 1 . B.drop 1 . snd . B.breakEnd (== ')') <$> B.readFile (dir <> thread <> "/stat")
        if all (`elem` ["T", "t"]) states then return () else threadDelay 10000 >> go (attempts - 1) pid

-- | Run an action against @n@ memcached servers.
withMemcacheds :: FilePath -> Int -> ([Int] -> IO a) -> IO a
withMemcacheds _ 0 action = action []
withMemcacheds executable n action =
  withMemcached executable [] $ \port ->
    withMemcacheds executable (n - 1) $ \ports -> action (port : ports)

-- | Run an action with an auth file allowing @user@ / @secret@,
-- @colon@ / @se:cr:et@, and "tab\tuser" / "tab\tsecret", which hold tabs.
withAuthfile :: (FilePath -> IO a) -> IO a
withAuthfile action = do
  tmp <- getTemporaryDirectory
  -- Default permissions, so a memcached that drops privileges (e.g. when
  -- started as root with -u) can still read it.
  bracket (openTempFileWithDefaultPermissions tmp "memcached-auth") (removeFile . fst) $ \(path, handle) -> do
    hPutStr handle "user:secret\ncolon:se:cr:et\ntab\tuser:tab\tsecret\n"
    hClose handle
    action path

-- | The files of a CA, and of the certificates it issued, each with its key:
-- one for memcached, for localhost; one for a client, for localhost too but
-- only for client authentication; and one like memcached's whose key may
-- only encipher, not sign.
data Certificates = Certificates
  { caFile          :: FilePath
  , serverCert      :: (FilePath, FilePath)
  , clientCert      :: (FilePath, FilePath)
  , encipheringCert :: (FilePath, FilePath)
  }

-- | Run an action with certificates made for this run, in a temporary
-- directory that is removed afterwards, or with why there are none: memcached
-- was built without TLS, or there is no openssl command to make them.
withCertificates :: FilePath -> (Either String Certificates -> IO a) -> IO a
withCertificates executable action = do
  (_, help, _) <- readProcessWithExitCode executable ["-h"] ""
  openssl <- findExecutable "openssl"
  case openssl of
    _ | not ("--enable-ssl" `isInfixOf` help) -> action (Left "memcached was built without TLS")
    Nothing -> action (Left "openssl command not found")
    Just command -> withSystemTempDirectory "memcache-tls" (makeCertificates command >=> action . Right)

-- | Make a CA, and the certificates it issues, in the directory, with the
-- given openssl command.
makeCertificates :: FilePath -> FilePath -> IO Certificates
makeCertificates openssl dir = do
  issue "ca" "/CN=memcache-hs test CA" "1" ["-signkey", file "ca.key"]
    ["basicConstraints=critical,CA:TRUE", "keyUsage=critical,keyCertSign,cRLSign"]
  issue "server" "/CN=localhost" "2" byCA
    [ "basicConstraints=CA:FALSE", "keyUsage=critical,digitalSignature,keyEncipherment"
    , "extendedKeyUsage=serverAuth", "subjectAltName=DNS:localhost" ]
  issue "client" "/CN=memcache-hs test client" "3" byCA
    [ "basicConstraints=CA:FALSE", "keyUsage=critical,digitalSignature"
    , "extendedKeyUsage=clientAuth", "subjectAltName=DNS:localhost" ]
  issue "enciphering" "/CN=localhost" "4" byCA
    [ "basicConstraints=CA:FALSE", "keyUsage=critical,keyEncipherment"
    , "extendedKeyUsage=serverAuth", "subjectAltName=DNS:localhost" ]
  return Certificates
    { caFile = file "ca.pem"
    , serverCert = (file "server.pem", file "server.key")
    , clientCert = (file "client.pem", file "client.key")
    , encipheringCert = (file "enciphering.pem", file "enciphering.key")
    }
 where
  file name = dir <> "/" <> name
  byCA = ["-CA", file "ca.pem", "-CAkey", file "ca.key"]
  -- A new key, and a certificate for it with the subject, serial number and
  -- extensions, signed as the arguments say.
  issue name subject serial signer extensions = do
    writeFile (file (name <> ".ext")) (unlines extensions)
    run [ "req", "-new", "-newkey", "rsa:2048", "-nodes", "-subj", subject
        , "-keyout", file (name <> ".key"), "-out", file (name <> ".csr") ]
    run $ [ "x509", "-req", "-in", file (name <> ".csr"), "-out", file (name <> ".pem")
          , "-days", "2", "-set_serial", serial, "-extfile", file (name <> ".ext") ] <> signer
  run args = do
    (status, _, err) <- readProcessWithExitCode openssl args ""
    unless (status == ExitSuccess) $ fail $ unwords ("openssl" : args) <> " failed: " <> err

-- | A client of the memcached at the host and port that connects with TLS,
-- through servers from 'M.tlsServers'.
tlsClient :: (M.ServerOptions -> [ServerSpec] -> IO [M.Server]) -> N.HostName -> Int -> M.Authentication -> IO M.Client
tlsClient servers host port auth =
  M.newClient [ServerSpec host (show port) auth] M.def { M.optsServerSpecsToServers = servers }

-- | The refusal of the server's certificate, for the reason given.
certificateRefused :: String -> M.MemcacheError -> Bool
certificateRefused reason =
  (== M.ClientError (M.InvalidAuthentication ("server certificate rejected: " <> reason)))

-- | Run an action with a proxy on 127.0.0.1 to the port, relaying one
-- connection at a time, record by record. The action is passed the proxy's
-- port, and an action that has it flip a bit in the next TLS record it
-- relays from the server. If asked to, it also flips one, on each
-- connection, in the first record from the server after the client's first
-- encrypted one: under TLS 1.3, the first after the handshake.
withCorruptingProxy :: Bool -> Int -> (Int -> IO () -> IO a) -> IO a
withCorruptingProxy afterHandshake target action = do
    corrupt <- newIORef False
    let relay client server = do
          -- Nothing until the client's first encrypted record, which, before
          -- it goes on and so before any reply, sets it to flip the next
          -- record from the server.
          armed <- newIORef Nothing
          let fromClient header = do
                when (afterHandshake && BS.index header 0 == 23) $
                  atomicModifyIORef' armed (\state -> (state <|> Just True, ()))
                return False
              fromServer _ = do
                next <- atomicModifyIORef' corrupt (False,)
                afterFlight <- atomicModifyIORef' armed (\state -> (False <$ state, state == Just True))
                return (next || afterFlight)
          Async.race_ (records fromClient client server) (records fromServer server client)
        -- A record is a 5-byte header, ending with its length, and then that
        -- many bytes. Whether to flip a bit in it depends on its header.
        records flipIf from to = do
          header <- recvExactly from 5
          unless (BS.length header < 5) $ do
            body <- recvExactly from (fromIntegral (BS.index header 3) * 256 + fromIntegral (BS.index header 4))
            flipped <- flipIf header
            NB.sendAll to $ header <> if flipped && not (BS.null body)
              then BS.init body `BS.snoc` (BS.last body `xor` 1) else body
            records flipIf from to
        -- Fewer bytes only at the end of the stream.
        recvExactly sock n
          | n <= 0 = return BS.empty
          | otherwise = do
              bytes <- NB.recv sock n
              if BS.null bytes then return bytes else (bytes <>) <$> recvExactly sock (n - BS.length bytes)
    withProxy target relay $ \port -> action port (writeIORef corrupt True)

-- | Run an action with the port of a proxy on 127.0.0.1 to the given port,
-- which relays one connection at a time with the given function, from the
-- client's socket and the server's.
withProxy :: Int -> (N.Socket -> N.Socket -> IO ()) -> (Int -> IO a) -> IO a
withProxy target relay action =
  bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
    bind listener (N.SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
    N.listen listener 1
    port <- fromIntegral <$> socketPort listener
    let serve = forever $ bracket (fst <$> N.accept listener) close $ \client ->
          tryIO $ bracket (socket AF_INET Stream defaultProtocol) close $ \server -> do
            N.connect server (N.SockAddrInet (fromIntegral target) (tupleToHostAddress (127, 0, 0, 1)))
            relay client server
    Async.withAsync serve $ \_ -> action port

-- | Run an action with the path of a Unix socket in the temporary directory,
-- at which nothing exists yet, and remove whatever is there afterwards, such
-- as the socket memcached made.
withSocketPath :: (FilePath -> IO a) -> IO a
withSocketPath = bracket freshPath removePathForcibly
  where
    -- A temporary file's name is one no other file has. Remove the file, so
    -- that memcached can make its socket in its place.
    freshPath = do
      tmp <- getTemporaryDirectory
      (path, file) <- openTempFile tmp "memcached.sock"
      hClose file
      removeFile path
      return path

freePort :: IO Int
freePort = bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
  setSocketOption sock ReuseAddr 1
  bind sock (N.SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  fromIntegral <$> socketPort sock

-- | Start memcached with the given extra arguments on the given port, and
-- wait until it listens there. If it exits first, as it does when another
-- process listens on the port, return how it exited.
startMemcached
  :: FilePath
  -> [String]
  -> Int
  -> IO (Either ExitCode ProcessHandle)
startMemcached executable args port = do
  -- memcached writes its pid file once it listens on the port. A connection
  -- to the port would show that something listens there, but not that it is
  -- this memcached. The file's name has this run's pid, so no other run uses
  -- it, but a run that was killed can leave it behind.
  tmp <- getTemporaryDirectory
  pid <- getCurrentPid
  let pidFile = tmp <> "/memcached-" <> show pid <> "-" <> show port <> ".pid"
  removePathForcibly pidFile
  (_, _, _, process) <- createProcess $
    proc executable (["-l", "127.0.0.1", "-p", show port, "-U", "0", "-P", pidFile] ++ args)
  let wait :: Int -> IO (Either ExitCode ProcessHandle)
      wait 0 = fail $ "memcached did not write its pid file " <> pidFile
        <> " within 5 s of starting on port " <> show port
      wait attempts = do
        listening <- doesFileExist pidFile
        if listening
          then removeFile pidFile >> return (Right process)
          else do
            exited <- getProcessExitCode process
            case exited of
              Just status -> return (Left status)
              Nothing -> threadDelay 100000 >> wait (attempts - 1)
  -- If it is still running but never wrote the file, or anything else goes
  -- wrong, stop it rather than leave it running.
  wait 50 `onException` stopMemcached process

-- | Stop a memcached and wait for it to exit.
stopMemcached :: ProcessHandle -> IO ()
stopMemcached process = do
  terminateProcess process
  void (waitForProcess process)
