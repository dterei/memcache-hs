{-# LANGUAGE OverloadedStrings #-}

module Main where

import           FileLimit
import           MockServer
import           RoutingSpec
import qualified Database.Memcache.Client  as Client
import qualified Database.Memcache.ElastiCacheClient as EC
import           Database.Memcache.Errors
import qualified Database.Memcache.Errors  as E
import qualified Database.Memcache.Internal.Auth    as Auth
import qualified Database.Memcache.Internal.Cluster as Cluster
import           Database.Memcache.Internal.Lookup  (addressesOf, newLookup)
import qualified Database.Memcache.Internal.Server  as Server
import           Database.Memcache.Internal.Socket
import qualified Database.Memcache.Internal.TLS     as TLS
import           Database.Memcache.Types   (ServerSpec (..), parseServerSpec, validateCredentials)
import           Test.Hspec
import           Test.Hspec.QuickCheck     (modifyMaxSuccess, prop)
import           Test.QuickCheck
import qualified Data.ByteString           as B
import qualified Data.ByteString.Base64    as Base64
import qualified Data.ByteString.Char8     as C
import           Data.ByteString.Unsafe    (unsafePackMallocCStringLen)
import           Data.Char                 (isAscii, isPrint)
import qualified Network.Socket            as N
import qualified Network.Socket.ByteString as N
import           Control.Concurrent        (MVar, ThreadId, forkIO, getNumCapabilities,
                                            killThread, myThreadId, newEmptyMVar, putMVar,
                                            readMVar, takeMVar, threadDelay, tryPutMVar, yield)
import           Control.Exception         (MaskingState (..), SomeException, bracket,
                                            displayException, finally, getMaskingState, mask_,
                                            try, uninterruptibleMask_)
import           Control.Monad             (filterM, forM_, forever, replicateM, replicateM_, unless, void,
                                            when, (>=>))
import           Data.Either               (isLeft, isRight)
import           Data.Foldable             (toList)
import           Data.IORef                (atomicModifyIORef', modifyIORef', newIORef, readIORef,
                                            writeIORef)
import           Data.List                 (find, isInfixOf, isPrefixOf, nub, sort)
import           Foreign.Marshal.Alloc     (mallocBytes)
import           GHC.Clock                 (getMonotonicTime)
import           GHC.Conc                  (ThreadStatus (..), getAllocationCounter, readTVarIO,
                                            threadStatus)
import           System.IO.Error           (isDoesNotExistError)
import           System.Mem                (performMajorGC)
import           System.Timeout            (timeout)
import           UnliftIO.Async            (Async, AsyncCancelled (..), async, asyncOn,
                                            asyncThreadId, cancel, forConcurrently, mapConcurrently,
                                            wait, withAsync)
import           UnliftIO.Exception        (tryIO)

main :: IO ()
main = hspec $ do
  describe "meta command encoding" $ do
    it "leaves safe keys unchanged and encodes unsafe keys" $ do
      fmap wireKey (encodeKey "safe-key") `shouldBe` Right "safe-key"
      fmap wireKey (encodeKey "a b") `shouldBe` Right (Base64.encode "a b")

    it "terminates arithmetic commands" $
      arithmeticRequest Incr (wire "counter") 1 Nothing Nothing `shouldSatisfy` C.isSuffixOf "\r\n"

    it "validates encoded key length" $
      encodeKey (C.replicate 251 'a') `shouldSatisfy` isLeft

    it "rejects empty keys" $
      encodeKey "" `shouldSatisfy` isLeft

    it "accepts a key of exactly 250 bytes unchanged" $
      encodeKey (C.replicate 250 'a') `shouldBe` Right (WireKey (C.replicate 250 'a') False)

    it "base64-encodes keys containing control bytes or DEL" $ do
      fmap wireB64 (encodeKey "tab\tkey") `shouldBe` Right True
      fmap wireB64 (encodeKey "line\nkey") `shouldBe` Right True
      fmap wireB64 (encodeKey "del\DELkey") `shouldBe` Right True

    it "sends bytes above 0x7f unencoded" $
      encodeKey "caf\xc3\xa9" `shouldBe` Right (WireKey "caf\xc3\xa9" False)

    it "rejects a key whose base64 form exceeds 250 bytes" $ do
      -- 186 bytes encode to 248 base64 bytes; 187 bytes encode to 252.
      fmap (B.length . wireKey) (encodeKey (C.replicate 186 ' ')) `shouldBe` Right 248
      encodeKey (C.replicate 187 ' ') `shouldBe` Left (InvalidKey "encoded key exceeds 250 bytes")

    prop "round-trips every key it accepts" $
      forAll keyGen $ \key -> case encodeKey key of
        Right (WireKey bytes True) ->
          Base64.decode bytes === Right key .&&. B.length bytes <= 250
        Right (WireKey bytes False) ->
          bytes === key .&&. not (B.any unsafeByte key)
        Left _ ->
          property (B.length key > 250 || (B.any unsafeByte key && base64Length key > 250))

    prop "only ever sends safe bytes as a key" $
      forAll keyGen $ \key -> case encodeKey key of
        Right (WireKey bytes _) -> not (B.any unsafeByte bytes)
        Left _ -> True

    prop "encodes each non-storage request as exactly one line" $
      forAll keyGen $ \key -> case encodeKey key of
        Left _ -> property True
        Right w -> conjoin
          [ oneLine (getRequest w)
          , oneLine (getManyRequest w 7)
          , oneLine (gatRequest w 30)
          , oneLine (touchRequest w 30)
          , oneLine (deleteRequest w (Just 7))
          , oneLine (deleteManyRequest w 7)
          , oneLine (arithmeticRequest Incr w 2 (Just (1, 30)) (Just 7))
          ]

    prop "encodes batch requests as the single-key request plus an opaque" $
      forAll ((,,,) <$> keyGen <*> valueGen <*> arbitrary <*> arbitrary) $ \(key, value, flags, expiry) ->
      forAll arbitrary $ \opaque ->
        case encodeKey key of
          Left _ -> property True
          Right w -> conjoin
            [ getManyRequest w opaque === addFlags (" q O" <> C.pack (show opaque)) (getRequest w)
            , setManyRequest w value flags expiry opaque
                === addFlags (" O" <> C.pack (show opaque)) (storeRequest Set w value flags expiry Nothing)
            , deleteManyRequest w opaque === addFlags (" O" <> C.pack (show opaque)) (deleteRequest w Nothing)
            ]

    it "rejects over-long keys without contacting the server" $
      withClient [MR "VA 3 f2 c7\r\nfoo\r\n"] $ \client -> do
        Client.get client (C.replicate 251 'a') `shouldThrow` isInvalidKey
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

    it "rejects unsafe stats keys before sending them" $ do
      client <- Client.newClient [Client.def] Client.def
      Client.stats client (Just "items\r\nset injected 0 0 1\r\nx")
        `shouldThrow` isInvalidArgument

    it "encodes all core request forms" $ do
      getRequest (wire "key") `shouldBe` "mg key v f c\r\n"
      getManyRequest (wire "key") 3 `shouldBe` "mg key v f c q O3\r\n"
      gatRequest (wire "key") 30 `shouldBe` "mg key v f c T30\r\n"
      touchRequest (wire "key") 30 `shouldBe` "mg key T30 c\r\n"
      deleteRequest (wire "key") (Just 9) `shouldBe` "md key C9\r\n"
      deleteManyRequest (wire "key") 3 `shouldBe` "md key O3\r\n"
      flushRequest Nothing `shouldBe` "flush_all\r\n"
      flushRequest (Just 30) `shouldBe` "flush_all 30\r\n"
      versionRequest `shouldBe` "version\r\n"
      statsRequest Nothing `shouldBe` "stats\r\n"
      statsRequest (Just "key") `shouldBe` "stats key\r\n"
      quitRequest `shouldBe` "quit\r\n"
      noOpRequest `shouldBe` "mn\r\n"
      authRequest "user pass" `shouldBe` "set auth 0 0 9\r\nuser pass\r\n"

    it "flags encoded keys on every keyed request" $ do
      let encoded = Base64.encode "a b"
      getRequest (wire "a b") `shouldBe` "mg " <> encoded <> " b v f c\r\n"
      deleteRequest (wire "a b") Nothing `shouldBe` "md " <> encoded <> " b\r\n"
      modifyRequest Append (wire "a b") "x" Nothing `shouldBe` "ms " <> encoded <> " 1 MA b c\r\nx\r\n"
      getManyRequest (wire "a b") 0 `shouldBe` "mg " <> encoded <> " b v f c q O0\r\n"
      setManyRequest (wire "a b") "x" 0 0 0 `shouldBe` "ms " <> encoded <> " 1 F0 T0 MS b c O0\r\nx\r\n"
      deleteManyRequest (wire "a b") 0 `shouldBe` "md " <> encoded <> " b O0\r\n"

    it "places the binary-key flag after the data length" $
       storeRequest Set (wire "a b") "value" 3 20 Nothing
         `shouldBe` "ms " <> Base64.encode "a b" <> " 5 F3 T20 MS b c\r\nvalue\r\n"

    it "encodes store modes and CAS" $ do
      storeRequest Add (wire "key") "v" 1 2 Nothing `shouldBe` "ms key 1 F1 T2 ME c\r\nv\r\n"
      storeRequest Replace (wire "key") "v" 1 2 (Just 5) `shouldBe` "ms key 1 F1 T2 C5 MR c\r\nv\r\n"
      modifyRequest Append (wire "key") "xyz" (Just 5) `shouldBe` "ms key 3 MA C5 c\r\nxyz\r\n"
      modifyRequest Prepend (wire "key") "xyz" Nothing `shouldBe` "ms key 3 MP c\r\nxyz\r\n"
      setManyRequest (wire "key") "v" 1 2 5 `shouldBe` "ms key 1 F1 T2 MS c O5\r\nv\r\n"

    it "encodes arithmetic with auto-creation" $
      arithmeticRequest Decr (wire "n") 2 (Just (10, 60)) (Just 7) `shouldBe` "ma n D2 C7 MD v c N60 J10\r\n"

    it "encodes arithmetic without auto-creation" $
      arithmeticRequest Incr (wire "key") 1 Nothing Nothing
      `shouldBe` "ma key D1 MI v c\r\n"

    it "sends the maximum expiration for arithmetic auto-creation" $
      arithmeticRequest Incr (wire "key") 1 (Just (0, maxBound)) Nothing
      `shouldBe` "ma key D1 MI v c N4294967295 J0\r\n"

    it "omits an absent CAS" $
      storeRequest Set (wire "key") "v" 0 0 Nothing `shouldBe` "ms key 1 F0 T0 MS c\r\nv\r\n"

    it "sends a CAS of zero" $ do
      storeRequest Set (wire "key") "v" 0 0 (Just 0) `shouldBe` "ms key 1 F0 T0 C0 MS c\r\nv\r\n"
      modifyRequest Append (wire "key") "v" (Just 0) `shouldBe` "ms key 1 MA C0 c\r\nv\r\n"
      arithmeticRequest Incr (wire "key") 1 Nothing (Just 0) `shouldBe` "ma key D1 C0 MI v c\r\n"
      deleteRequest (wire "key") (Just 0) `shouldBe` "md key C0\r\n"

    -- Most encoders write into a single buffer for speed; check them all
    -- against the plainest possible spelling of each request.
    prop "encodes every request as the concatenation of its pieces" $
      forAll wireKeyGen $ \key ->
      forAll requestValueGen $ \value ->
      forAll ((,,) <$> numberGen <*> numberGen <*> liftArbitrary numberGen) $ \(flags, expiry, version) ->
      forAll ((,,) <$> liftArbitrary ((,) <$> numberGen <*> numberGen) <*> numberGen <*> numberGen) $ \(create, delta, opaque) ->
      forAll ((,) <$> elements [Set, Add, Replace, Append, Prepend] <*> elements [Incr, Decr]) $ \(mode, arith) ->
        let keyArgs = wireKey key <> binaryFlag key
            binaryFlag k = if wireB64 k then " b" else ""
            casArg = maybe "" (\n -> " C" <> decimal n)
            decimal :: Show a => a -> B.ByteString
            decimal = C.pack . show
            modeLetter m = case m of
              Set -> "S"
              Add -> "E"
              Replace -> "R"
              Append -> "A"
              Prepend -> "P"
            arithLetter m = case m of
              Incr -> "I"
              Decr -> "D"
        in conjoin
          [ getRequest key === B.concat ["mg ", keyArgs, " v f c\r\n"]
          , getManyRequest key opaque === B.concat ["mg ", keyArgs, " v f c q O", decimal opaque, "\r\n"]
          , gatRequest key expiry === B.concat ["mg ", keyArgs, " v f c T", decimal expiry, "\r\n"]
          , touchRequest key expiry === B.concat ["mg ", keyArgs, " T", decimal expiry, " c\r\n"]
          , storeRequest mode key value flags expiry version === B.concat
              [ "ms ", wireKey key, " ", decimal (B.length value), " F", decimal flags
              , " T", decimal expiry, casArg version, " M", modeLetter mode, binaryFlag key
              , " c\r\n", value, "\r\n" ]
          , setManyRequest key value flags expiry opaque === B.concat
              [ "ms ", wireKey key, " ", decimal (B.length value), " F", decimal flags
              , " T", decimal expiry, " MS", binaryFlag key, " c O", decimal opaque
              , "\r\n", value, "\r\n" ]
          , modifyRequest mode key value version === B.concat
              [ "ms ", wireKey key, " ", decimal (B.length value), " M", modeLetter mode
              , binaryFlag key, casArg version, " c\r\n", value, "\r\n" ]
          , arithmeticRequest arith key delta create version === B.concat
              [ "ma ", keyArgs, " D", decimal delta, casArg version, " M", arithLetter arith, " v c"
              , maybe "" (\(initial, e) -> " N" <> decimal e <> " J" <> decimal initial) create
              , "\r\n" ]
          , deleteRequest key version === B.concat ["md ", keyArgs, casArg version, "\r\n"]
          , deleteManyRequest key opaque === B.concat ["md ", keyArgs, " O", decimal opaque, "\r\n"]
          , flushRequest (Just expiry) === B.concat ["flush_all ", decimal expiry, "\r\n"]
          , flushRequest Nothing === "flush_all\r\n"
          , statsRequest Nothing === "stats\r\n"
          , statsRequest (Just (wireKey key)) === B.concat ["stats ", wireKey key, "\r\n"]
          , versionRequest === "version\r\n"
          , quitRequest === "quit\r\n"
          , noOpRequest === "mn\r\n"
          , authRequest value === B.concat ["set auth 0 0 ", decimal (B.length value), "\r\n", value, "\r\n"]
          ]

  describe "response parsing" $ do
    it "parses values and protocol errors" $ do
      recvResponseFrom "VA 3 f7 c9 O2\r\nabc\r\n" `shouldReturn` Response "VA" ["3", "f7", "c9", "O2"] "abc"
      (recvResponseFrom "SERVER_ERROR broken\r\n" >>= responseStatus) `shouldThrow` isServerError
      (recvResponseFrom "CLIENT_ERROR bad\r\n" >>= responseStatus) `shouldThrow` isBadCommand

    it "maps protocol statuses" $ do
      (recvResponseFrom "VA 0 f1 c2\r\n\r\n" >>= responseStatus) `shouldReturn` NoError
      (recvResponseFrom "EN\r\n" >>= responseStatus) `shouldReturn` ErrKeyNotFound
      (recvResponseFrom "NF\r\n" >>= responseStatus) `shouldReturn` ErrKeyNotFound
      (recvResponseFrom "HD\r\n" >>= responseStatus) `shouldReturn` NoError
      (recvResponseFrom "EX\r\n" >>= responseStatus) `shouldReturn` ErrKeyExists
      (recvResponseFrom "NS\r\n" >>= responseStatus) `shouldReturn` ErrItemNotStored
      (recvResponseFrom "MN\r\n" >>= responseStatus) `shouldReturn` NoError
      (recvResponseFrom "VERSION 1.6.0\r\n" >>= responseStatus) `shouldReturn` NoError
      (recvResponseFrom "STAT curr_items 2\r\n" >>= responseStatus) `shouldReturn` NoError

    it "maps server error text back to operation statuses" $ do
      (recvResponseFrom "SERVER_ERROR object too large for cache\r\n" >>= responseStatus)
        `shouldThrow` (== OpError ErrValueTooLarge)
      (recvResponseFrom "SERVER_ERROR out of memory storing object\r\n" >>= responseStatus)
        `shouldThrow` (== OpError ErrOutOfMemory)
      (recvResponseFrom "CLIENT_ERROR cannot increment or decrement non-numeric value\r\n" >>= responseStatus)
        `shouldThrow` (== OpError ErrValueNonNumeric)

    -- Every out-of-memory error in memcached's text protocol. It capitalises
    -- two: for a large value it runs out of memory while reading, and for a
    -- counter it can't create.
    forM_
      [ "out of memory storing object", "out of memory", "Out of memory allocating new item"
      , "Out of memory during read", "out of memory reading request"
      , "out of memory writing get response", "out of memory writing stats" ] $ \text ->
      it ("maps SERVER_ERROR " <> C.unpack text <> " to ErrOutOfMemory") $
        (recvResponseFrom ("SERVER_ERROR " <> text <> "\r\n") >>= responseStatus)
          `shouldThrow` (== OpError ErrOutOfMemory)

    it "rejects unknown and empty response lines" $ do
      (recvResponseFrom "ERROR\r\n" >>= responseStatus) `shouldThrow` isUnknownOp
      (recvResponseFrom "XX\r\n" >>= responseStatus) `shouldThrow` isUnknownStatus
      recvResponseFrom "\r\n" `shouldThrow` isUnknownPkt

    -- memcached sends this line to a new connection, and then closes it, when
    -- it is at its connection limit. Only that exact text is a server failure:
    -- another server may send text after ERROR for a command it doesn't know,
    -- which stays a rejected command, with the line kept.
    it "maps memcached's ERROR at its connection limit to a server error, and keeps other ERROR lines" $ do
      (recvResponseFrom "ERROR Too many open connections\r\n" >>= responseStatus)
        `shouldThrow` (== ProtocolError (E.ServerError "Too many open connections"))
      forM_
        [ "ERROR", "ERROR unknown command", "ERROR too many open connections"
        , "ERROR Too many open connections now", "ERROR Too many" ] $ \line ->
        (recvResponseFrom (line <> "\r\n") >>= responseStatus)
          `shouldThrow` (== ProtocolError (UnknownOp (C.unpack line)))

    -- Byte 0xa0 is part of many UTF-8 characters, such as the Cyrillic Er
    -- (D0 A0) here.
    it "splits response lines on spaces only" $ do
      recvResponseFrom "VA 1 f0 c23 k\xd0\xa0\xd0\xbe\r\nr\r\n"
        `shouldReturn` Response "VA" ["1", "f0", "c23", "k\xd0\xa0\xd0\xbe"] "r"
      recvResponseFrom "HD c1 kx\t\v\f\r\xa0y\r\n" `shouldReturn` Response "HD" ["c1", "kx\t\v\f\r\xa0y"] ""
      recvResponseFrom "HD  c1 \r\n" `shouldReturn` Response "HD" ["c1"] ""
      recvResponseFrom "HD c1\n" `shouldReturn` Response "HD" ["c1"] ""

    -- memcached echoes a key after a space, raw or as base64 and a b flag.
    prop "keeps intact the key echo of every key encodeKey accepts" $
      forAll separatorKeyGen $ \key -> case encodeKey key of
        Left _ -> property True
        Right w -> ioProperty $ do
          let echo = ("k" <> wireKey w) : ["b" | wireB64 w]
          value <- recvResponseFrom (C.unwords ("VA 1 f0 c1" : echo) <> "\r\nv\r\n")
          stored <- recvResponseFrom (C.unwords ("HD c2" : echo) <> "\r\n")
          return $ responseTokens value === ["1", "f0", "c1"] ++ echo
            .&&. responseTokens stored === "c2" : echo

    it "rejects a value without its trailing line break" $
      recvResponseFrom "VA 3\r\nabcX\r\n" `shouldThrow` isBadLength

    it "reads flags, CAS and numbers from responses" $ do
      responseCas (Response "HD" ["c42"] "") `shouldBe` 42
      responseCas (Response "HD" [] "") `shouldBe` 0
      responseCas (Response "HD" ["cxyz"] "") `shouldBe` 0
      responseFlags (Response "VA" ["5", "f7", "c9"] "") `shouldBe` 7
      responseFlags (Response "VA" ["5"] "") `shouldBe` 0
      responseNumber (Response "VA" ["2"] "42") `shouldBe` 42
      responseNumber (Response "VA" ["3"] "abc") `shouldBe` 0

    prop "reads every CAS, flags and counter value written in decimal" $
      forAll ((,) <$> wordGen <*> wordGen) $ \(cas, flags) ->
        let response = Response "VA" ["1", "f" <> asDecimal flags, "c" <> asDecimal cas] (asDecimal cas)
        in (responseCas response, responseFlags response, responseNumber response)
             === (cas, flags, cas)

    it "reads numbers a stock memcached never sends as invalid" $ do
      -- Most of these would read as a non-zero number if accepted.
      let malformed = ["-1", "+5", "(5)", "0x10", "1e3", "5x", "", "18446744073709551616"]
      mapM_ (\n -> responseCas (Response "HD" ["c" <> n] "") `shouldBe` 0) malformed
      mapM_ (\n -> responseNumber (Response "VA" ["1"] n) `shouldBe` 0) (malformed ++ [" 5", "5 ", "5\r\n"])
      mapM_ (\n -> responseFlags (Response "HD" ["f" <> n] "") `shouldBe` 0) ["-1", "(5)", "4294967296"]

    prop "reads numbers too large for their type as invalid rather than wrapping them" $
      forAll (choose (0, 2 ^ (40 :: Int))) $ \excess ->
        let tooBig bits = asDecimal (2 ^ (bits :: Int) + excess :: Integer)
        in responseCas (Response "HD" ["c" <> tooBig 64] "") === 0
           .&&. responseFlags (Response "HD" ["f" <> tooBig 32] "") === 0
           .&&. responseNumber (Response "VA" ["1"] (tooBig 64)) === 0

    it "rejects a value length memcached never sends" $
      mapM_ (\n -> recvResponseFrom ("VA " <> n <> "\r\nabc\r\n") `shouldThrow` isBadLength)
        ["(3)", "+3", "-3", "0x3", "3x", "18446744073709551619"]

    it "rejects a value reply with no length" $
      mapM_ (\reply -> recvResponseFrom reply `shouldThrow` isBadLength) ["VA\r\n", "VA \r\n", "VA\r\nabc\r\n"]

    -- Reply lines are split on spaces alone, so a token can also hold other
    -- whitespace, which a lenient parser would skip around a number.
    it "reads a number that shares its token with other whitespace as invalid" $ do
      let padded n = [n <> "\t", "\t" <> n, n <> "\v", n <> "\f", n <> "\r", n <> "\xa0"]
      forM_ (padded "7") $ \n -> do
        response <- recvResponseFrom ("HD c" <> n <> " f" <> n <> "\r\n")
        (responseCas response, responseFlags response) `shouldBe` (0, 0)
      forM_ (padded "3") $ \n ->
        recvResponseFrom ("VA " <> n <> "\r\nabc\r\n") `shouldThrow` isBadLength

  describe "connection buffering" $ do
    it "keeps bytes after a parsed response" $
      bracket
      (N.socketPair N.AF_UNIX N.Stream 0)
      (\(left, right) -> N.close left >> N.close right) $ \(left, right) -> do
        connection <- newConnection left
        _ <- forkIO $ N.sendAll right "VA 3 f1 c2\r\nabc\r\nMN\r\n"
        recvResponse connection `shouldReturn` Response "VA" ["3", "f1", "c2"] "abc"
        recvResponse connection `shouldReturn` Response "MN" [] ""

    it "handles a value split across packets" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
        connection <- newConnection left
        _ <- forkIO $ N.sendAll right "VA 5 f1 c2\r\nhe" >> N.sendAll right "llo\r\n"
        recvResponse connection `shouldReturn` Response "VA" ["5", "f1", "c2"] "hello"

    modifyMaxSuccess (const 50) $
      prop "parses responses however they are split across packets" $
        forAll ((,) <$> valueGen <*> listOf (choose (0, 1.0 :: Double))) $ \(value, cuts) ->
          ioProperty $ do
            let bytes = "VA " <> C.pack (show (B.length value)) <> " f1 c2\r\n"
                          <> value <> "\r\nHD c3\r\n"
                pieces = splitAtFractions cuts bytes
            bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
              connection <- newConnection left
              _ <- forkIO $ mapM_ (\piece -> N.sendAll right piece >> threadDelay 200) pieces
              first <- recvResponse connection
              second <- recvResponse connection
              return $ first === Response "VA" [C.pack (show (B.length value)), "f1", "c2"] value
                .&&. second === Response "HD" ["c3"] ""

    it "reads through a delimiter split across packets" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
        connection <- newConnection left
        _ <- forkIO $ N.sendAll right "CONFIG x\r\nEN" >> threadDelay 1000 >> N.sendAll right "D\r\nrest\r\n"
        recvRawUntil "END\r\n" connection `shouldReturn` "CONFIG x\r\nEND\r\n"
        recvLine connection `shouldReturn` "rest\r"

    -- The client reads a line, and with it the first 2,045 bytes of the first
    -- reply, before the rest is sent. So its 16 KiB reads are out of step with
    -- the reply, and the reply's END comes in a read that crosses 1 MiB. The
    -- stream ends after the second reply, so that a read with no limit ends
    -- too.
    it "reads through a delimiter that ends 1 MiB in, but no further without one" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
        connection <- newConnection left
        let reply = C.replicate (1024 * 1024 - 5) 'x' <> "END\r\n"
        lineRead <- newEmptyMVar
        sent <- newEmptyMVar
        _ <- forkIO $ (N.sendAll right ("a\r\n" <> B.take 2045 reply) >> takeMVar lineRead
            >> N.sendAll right (B.drop 2045 reply <> C.replicate (1024 * 1024 + 8192) 'x')
            >> N.shutdown right N.ShutdownSend)
          `finally` putMVar sent ()
        recvLine connection `shouldReturn` "a\r"
        putMVar lineRead ()
        recvRawUntil "END\r\n" connection `shouldReturn` reply
        recvRawUntil "END\r\n" connection `shouldThrow` isBadLength
        takeMVar sent

    it "reports EOF in a value" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
        connection <- newConnection left
        _ <- forkIO $ N.sendAll right "VA 5\r\nhe" >> N.close right
        recvResponse connection `shouldThrow` isUnexpectedEOF

    -- Receive a reply that claims a value of the given length, sends the
    -- first three bytes of it, and closes the connection. So a length that
    -- is accepted ends in UnexpectedEOF, rather than waiting for the rest.
    let recvClaimingValue n =
          bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
            connection <- newConnection left
            _ <- forkIO $ N.sendAll right ("VA " <> n <> "\r\nabc") >> N.close right
            recvResponse connection

    -- 1 GiB is the longest value the client sends, and more than any
    -- memcached server can store.
    it "rejects a value length over 1 GiB" $
      forM_ ["1073741825", "2147483648", "9223372036854775807"] $ \n ->
        recvClaimingValue n `shouldThrow` isBadLength

    -- A length of up to 1 GiB is accepted. A length over 128 MiB used to be
    -- rejected, so a value memcached had stored couldn't be read.
    it "accepts a value length of up to 1 GiB" $
      forM_ ["134217729", "1073741824"] $ \n ->
        recvClaimingValue n `shouldThrow` isUnexpectedEOF

    -- The value is read as it arrives, not allocated whole first, so a reply
    -- of a few bytes that claims 1 GiB doesn't make the client allocate
    -- 1 GiB. The allocation counter counts down, and counts only this
    -- thread, which is the one that reads.
    it "reads a value claimed to be 1 GiB as it arrives, without allocating it first" $ do
      start <- getAllocationCounter
      recvClaimingValue "1073741824" `shouldThrow` isUnexpectedEOF
      end <- getAllocationCounter
      (start - end) `shouldSatisfy` (< 16 * 1024 * 1024)

    it "rejects an unterminated response line" $
      recvResponseFrom (C.replicate (16 * 1024) 'x') `shouldThrow` isBadLength

  describe "idle check" $ do
    -- A read can take more than the reply it is for. The rest then waits in
    -- the connection's buffer, where the socket doesn't show it.
    it "rejects bytes waiting in the connection's buffer" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
        connection <- newConnection left
        N.sendAll right "MN\r\nMN\r\n"
        recvResponse connection `shouldReturn` Response "MN" [] ""
        checkIdle connection `shouldThrow` isUnexpectedResponse
        recvResponse connection `shouldReturn` Response "MN" [] ""
        checkIdle connection

    -- The check fails on a reset that nothing has read with the error that
    -- reading would get, not as on a connection the server closed. The mock
    -- answers the mn, then resets the connection.
    it "reports a reset that nothing has read as an IOException" $ do
      reset <- newEmptyMVar
      withServerAndClient [ReplyThenReset "MN\r\n" reset] $ \_ client -> do
        [s] <- toList <$> Cluster.getServers client
        Server.withSocket s $ \c -> do
          sendRaw c "mn\r\n"
          recvResponse c `shouldReturn` Response "MN" [] ""
          timeout 5000000 (takeMVar reset) `shouldReturn` Just ()
          checkIdle c `shouldThrow` anyIOException

  describe "error messages" $ do
    -- Not DiscoveryError, as discovery escapes its message itself.
    let everyError detail =
          map OpError
            [ NoError, ErrKeyNotFound, ErrKeyExists, ErrValueTooLarge
            , ErrItemNotStored, ErrValueNonNumeric, ErrOutOfMemory, TextAuthFail ] ++
          map ClientError
            [ NoServersReady, Timeout, InvalidAuthentication detail, InvalidKey detail
            , InvalidArgument detail ] ++
          map (ProtocolError . ($ detail))
            [ UnknownPkt, UnknownOp, UnknownStatus, BadLength, UnexpectedResponse
            , E.ServerError, E.BadCommand, UnexpectedEOF ]
        -- Bytes as a server may send them, sometimes far more than are quoted.
        detailGen = do
          len <- frequency [(3, choose (0, 20)), (1, choose (190, 3000))]
          vectorOf len (frequency [(4, choose (' ', '~')), (1, choose ('\0', '\255'))])
        displays message err = displayException (err :: MemcacheError) == message

    it "describes errors in plain words" $ do
      displayException (OpError ErrKeyNotFound)
        `shouldBe` "memcached operation failed: key not found"
      displayException (ClientError NoServersReady)
        `shouldBe` "memcache client error: no servers ready"
      displayException (ClientError (InvalidKey "empty key"))
        `shouldBe` "memcache client error: invalid key: empty key"
      displayException (ClientError (InvalidArgument "stats argument"))
        `shouldBe` "memcache client error: invalid argument: stats argument"
      displayException (ProtocolError (UnknownStatus "XX"))
        `shouldBe` "memcached protocol error: unknown response code: XX"
      displayException (DiscoveryError "Configuration lists no nodes")
        `shouldBe` "ElastiCache discovery failed: Configuration lists no nodes"

    it "describes an empty response line" $
      recvResponseFrom "\r\n" `shouldThrow` displays "memcached protocol error: empty response line"

    it "escapes control characters the server sent" $
      withClient [MR "CLIENT_ERROR \ESC]0;owned\a bad data chunk\r\n"] $ \client ->
        Client.get client "key" `shouldThrow` displays
          "memcached protocol error: command rejected by server: \\ESC]0;owned\\a bad data chunk"

    it "describes ERROR replies with their text" $ do
      (recvResponseFrom "ERROR Too many open connections\r\n" >>= responseStatus)
        `shouldThrow` displays "memcached protocol error: server error: Too many open connections"
      (recvResponseFrom "ERROR unknown command\r\n" >>= responseStatus)
        `shouldThrow` displays "memcached protocol error: command not recognized by server: ERROR unknown command"

    it "escapes bytes outside ASCII" $
      displayException (ProtocolError (E.ServerError "caf\233 \195\169"))
        `shouldBe` "memcached protocol error: server error: caf\\233 \\195\\169"

    it "quotes at most 200 characters of a detail" $
      displayException (ProtocolError (E.ServerError (replicate 300 'x')))
        `shouldBe` "memcached protocol error: server error: " <> replicate 200 'x' <> "..."

    prop "puts every error on one short line of printable ASCII" $
      forAll detailGen $ \detail -> conjoin
        [ counterexample message $
            -- The prefix, then at most 200 characters, each at most six once escaped.
            not (null message) && all (\c -> isAscii c && isPrint c) message
              && length message <= 1300
        | message <- map displayException (everyError detail) ]

    prop "gives each constructor its own message" $
      forAll detailGen $ \detail ->
        let messages = map displayException (everyError detail)
        in length (nub messages) === length messages

    it "keeps the derived show" $
      show (ProtocolError (UnknownStatus "XX"))
        `shouldBe` "ProtocolError (UnknownStatus {protocolError = \"XX\"})"

  describe "getMany" $ do
    it "matches replies by opaque and skips misses" $
      withServerAndClient [MR "VA 5 f1 c11 O0\r\nfirst\r\n", Noop, MR "MN\r\n"] $ \server client -> do
        Client.getMany client ["one", "two"] `shouldReturn` [("one", ("first", 1, 11))]
        mockRequests server `shouldReturn`
          ["version\r\n", "mg one v f c q O0\r\n", "mg two v f c q O1\r\n", "mn\r\n"]

    it "maps encoded keys back to the caller's key" $
      withClient [MR "VA 3 f0 c4 O0\r\nabc\r\n", MR "MN\r\n"] $ \client ->
        Client.getMany client ["a b"] `shouldReturn` [("a b", ("abc", 0, 4))]

    it "tells a plain key from another key's base64 form" $
      -- " " is sent as IA== with the b flag.
      withServerAndClient [MR "VA 1 f0 c1 O0\r\na\r\n", MR "VA 1 f0 c2 O1\r\nb\r\n", MR "MN\r\n"] $
        \server client -> do
          Client.getMany client ["IA==", " "] `shouldReturn` [("IA==", ("a", 0, 1)), (" ", ("b", 0, 2))]
          mockRequests server `shouldReturn`
            ["version\r\n", "mg IA== v f c q O0\r\n", "mg IA== b v f c q O1\r\n", "mn\r\n"]

    -- memcached echoes a key raw or as base64 according to how its item was
    -- stored, not how the request sent it: "a b" raw once an increment has
    -- created it, and "foo" as base64 once another client has stored it with
    -- the b flag.
    it "matches replies by opaque, not by the key they echo" $
      withClient [MR "VA 1 f0 c1 ka b O0\r\n5\r\n", MR "VA 1 f0 c2 kZm9v b O1\r\nz\r\n", MR "MN\r\n"] $ \client ->
        Client.getMany client ["a b", "foo"] `shouldReturn` [("a b", ("5", 0, 1)), ("foo", ("z", 0, 2))]

    -- memcached writes no leading zeros, but an opaque is read by its value.
    it "matches an opaque written with leading zeros" $
      withClient [Noop, MR "VA 1 f0 c1 O01\r\na\r\n", MR "MN\r\n"] $ \client ->
        Client.getMany client ["one", "two"] `shouldReturn` [("two", ("a", 0, 1))]

    -- Echoed raw, as it is once an increment has created it, the key's
    -- newline would end the reply line, so the request asks for no echo.
    it "gets a key containing a newline and a space" $
      withServerAndClient [MR "VA 1 f0 c1 O0\r\n5\r\n", MR "VA 4 f7 c2 O1\r\nxval\r\n", MR "MN\r\n"] $
        \server client -> do
          Client.getMany client ["x\ny z", "x"] `shouldReturn` [("x\ny z", ("5", 0, 1)), ("x", ("xval", 7, 2))]
          mockRequests server `shouldReturn`
            [ "version\r\n"
            , "mg " <> Base64.encode "x\ny z" <> " b v f c q O0\r\n", "mg x v f c q O1\r\n", "mn\r\n" ]

    it "returns a repeated key once per hit" $
      withClient [MR "VA 1 f0 c1 O0\r\na\r\n", Noop, MR "VA 1 f0 c1 O2\r\na\r\n", MR "MN\r\n"] $ \client ->
        Client.getMany client ["key", "other", "key"] `shouldReturn` [("key", ("a", 0, 1)), ("key", ("a", 0, 1))]

    it "returns the hits in the order of the keys, across servers" $
      withTwoServerClient
        [MR "VA 2 f0 c1 O0\r\na1\r\n", Noop, MR "VA 2 f0 c5 O4\r\na3\r\n", MR "MN\r\n"]
        [MR "VA 2 f0 c2 O1\r\nb1\r\n", MR "VA 2 f0 c4 O3\r\nb2\r\n", MR "MN\r\n"] $ \_ _ client ->
          Client.getMany client ["a1", "b1", "a2", "b2", "a3"] `shouldReturn`
            [("a1", ("a1", 0, 1)), ("b1", ("b1", 0, 2)), ("b2", ("b2", 0, 4)), ("a3", ("a3", 0, 5))]

    -- Server a answers only once server b has its batch, which it would never
    -- get if the batches went one server after another.
    it "sends the servers their batches at the same time" $ do
      bHasBatch <- newEmptyMVar
      withTwoConnectedServers Client.def
        [RunThen (readMVar bHasBatch) (MR "VA 1 f0 c1 O0\r\nx\r\n"), MR "MN\r\n"]
        [RunThen (putMVar bHasBatch ()) (MR "VA 1 f0 c2 O1\r\ny\r\n"), MR "MN\r\n"] $ \_ _ client ->
          Client.getMany client ["a1", "b1"] `shouldReturn` [("a1", ("x", 0, 1)), ("b1", ("y", 0, 2))]

    -- Server b has no connection open, which mustn't keep server c waiting.
    it "sends every server with an open connection its batch at the same time" $ do
      cHasBatch <- newEmptyMVar
      withMockMemcached supportedVersion
        [RunThen (readMVar cHasBatch) (MR "VA 1 f0 c1 O0\r\nx\r\n"), MR "MN\r\n"] $ \a ->
        withMockMemcached supportedVersion [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"] $ \b ->
        withMockMemcached supportedVersion
          [RunThen (putMVar cHasBatch ()) (MR "VA 1 f0 c3 O2\r\nz\r\n"), MR "MN\r\n"] $ \c -> do
          client <- clientFor Client.def [("a", a), ("b", b), ("c", c)]
          connectTo client [a, c]
          Client.getMany client ["a", "b", "c"] `shouldReturn`
            [("a", ("x", 0, 1)), ("b", ("y", 0, 2)), ("c", ("z", 0, 3))]

    -- Server a has a batch more than server b.
    it "sends each server its batches one after another" $ do
      let hit (n :: Int) = MR ("VA 1 f0 c" <> C.pack (show n) <> " O" <> C.pack (show n) <> "\r\nx\r\n")
          keys = [C.pack ("a" <> show i) | i <- [0 .. 299 :: Int]]
      withTwoConnectedServers Client.def
        (map hit [0 .. 255] <> [MR "MN\r\n"] <> map hit [256 .. 299] <> [MR "MN\r\n"])
        [MR "VA 1 f0 c300 O300\r\ny\r\n", MR "MN\r\n"] $ \a _ client -> do
          Client.getMany client (keys <> ["b"]) `shouldReturn`
            ([(key, ("x", 0, n)) | (key, n) <- zip keys [0 ..]] <> [("b", ("y", 0, 300))])
          batchEnds <$> mockRequests a `shouldReturn` [257, 302]

    it "sends only a server that fails its batch again" $
      withTwoConnectedServers fastFailover
        [CloseConnection, MR "VA 1 f0 c1 O0\r\nx\r\n", MR "MN\r\n"]
        [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n", MR "VA 1 c3\r\nz\r\n"] $ \a b client -> do
          Client.getMany client ["a1", "b1"] `shouldReturn` [("a1", ("x", 0, 1)), ("b1", ("y", 0, 2))]
          mockRequests a `shouldReturn`
            ["version\r\n", "mg a1 v f c q O0\r\n", "version\r\n", "mg a1 v f c q O0\r\n", "mn\r\n"]
          -- Server b's connection is still open, and serves the next request.
          Client.get client "b2" `shouldReturn` Just ("z", 0, 3)
          mockRequests b `shouldReturn`
            ["version\r\n", "mg b1 v f c q O1\r\n", "mn\r\n", "mg b2 v f c\r\n"]

    it "waits once before it retries servers that failed at the same time" $ do
      let failing n = withMockMemcached supportedVersion
            [CloseConnection, MR ("VA 1 f0 c1 O" <> n <> "\r\nx\r\n"), MR "MN\r\n"]
          keys = ["a", "b", "c"]
      failing "0" $ \a -> failing "1" $ \b -> failing "2" $ \c -> do
        client <- clientFor Client.def { Client.optsRetryDelay = 0.5 } (zip keys [a, b, c])
        connectTo client [a, b, c]
        start <- getMonotonicTime
        Client.getMany client keys `shouldReturn` [(key, ("x", 0, 1)) | key <- keys]
        elapsed <- subtract start <$> getMonotonicTime
        elapsed `shouldSatisfy` (\t -> t >= 0.5 && t < 1.2)

    -- Server a closes its first connection before it can be sent its batch.
    it "sends the other servers their batches when one can't be reached at first" $
      withMockServer
        [CloseConnection, MR "VERSION 1.6.24\r\n", MR "VA 1 f0 c1 O0\r\nx\r\n", MR "MN\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"] $ \b -> do
        client <- clientFor fastFailover [("a", a), ("b", b)]
        connectTo client [b]
        Client.getMany client ["a1", "b1"] `shouldReturn` [("a1", ("x", 0, 1)), ("b1", ("y", 0, 2))]

    -- A third attempt at server b's batch would be recorded.
    it "marks only a server dead whose batch fails at every attempt" $
      withTwoConnectedServers fastFailover
        [MR "VA 1 f0 c1 O0\r\nx\r\n", MR "MN\r\n", MR "VA 1 c3\r\nz\r\n"]
        [Noop, MR "XX O1\r\n", Noop, MR "XX O1\r\n", Noop, Noop] $ \a b client -> do
          Client.getMany client ["a1", "b1"] `shouldThrow` (== ProtocolError (UnknownStatus "XX"))
          mockRequests b `shouldReturn`
            [ "version\r\n", "mg b1 v f c q O1\r\n", "mn\r\n"
            , "version\r\n", "mg b1 v f c q O1\r\n", "mn\r\n" ]
          deadPorts client `shouldReturn` [mockPort b]
          -- Server a's connection is still open, and serves the next request.
          Client.get client "a2" `shouldReturn` Just ("z", 0, 3)
          mockRequests a `shouldReturn`
            ["version\r\n", "mg a1 v f c q O0\r\n", "mn\r\n", "mg a2 v f c\r\n"]

    -- An error reply is an answer, not a failure of the server. The next request
    -- needs a new connection, as the batch's last reply is still to be read.
    it "throws a server's error reply without sending its batch again" $
      withTwoConnectedServers fastFailover
        [MR "CLIENT_ERROR bad\r\n", MR "MN\r\n", MR "VA 1 c3\r\nz\r\n"]
        [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"] $ \a _ client -> do
          Client.getMany client ["a1", "b1"] `shouldThrow` isBadCommand
          deadPorts client `shouldReturn` []
          _ <- waitForRequests a 3
          Client.get client "a2" `shouldReturn` Just ("z", 0, 3)
          mockRequests a `shouldReturn`
            ["version\r\n", "mg a1 v f c q O0\r\n", "mn\r\n", "version\r\n", "mg a2 v f c\r\n"]

    -- Server b is silent for longer than the timeout, but only while server
    -- a's replies are read.
    it "doesn't count the time it reads one server's replies against another" $
      withTwoConnectedServers oneAttempt { Client.optsTimeout = 0.5 }
        (map (DelayMS 200) [MR "VA 1 f0 c1 O0\r\nx\r\n", MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"])
        [DelayMS 700 (MR "VA 1 f0 c3 O2\r\nz\r\n"), MR "MN\r\n"] $ \_ _ client ->
          Client.getMany client ["a1", "a2", "b1"] `shouldReturn`
            [("a1", ("x", 0, 1)), ("a2", ("y", 0, 2)), ("b1", ("z", 0, 3))]

    it "fails after one timeout when every server stops answering" $
      withTwoConnectedServers oneAttempt { Client.optsTimeout = 0.5 }
        [Noop, Noop, Noop] [Noop, Noop, Noop] $ \_ _ client ->
          timeout 850000 (Client.getMany client ["a1", "b1"]) `shouldThrow` (== ClientError Timeout)

    -- Each server sends its first reply and part of the second.
    forM_ waysToConnect $ \(how, connect) ->
      it ("fails after one timeout when every server stops part-way through its replies" <> how) $ do
        let stopping n = withMockMemcached supportedVersion
              [MR ("VA 1 f0 c1 O" <> n <> "\r\nx\r\nVA"), Noop, Noop, Noop]
            opts = oneAttempt
              { Client.optsTimeout = 0.5, Client.optsServerSpecsToServers = mapM . Server.newServerWith connect }
        stopping "0" $ \a -> stopping "2" $ \b -> stopping "4" $ \c -> stopping "6" $ \d -> do
          client <- clientFor opts [("a", a), ("b", b), ("c", c), ("d", d)]
          connectTo client [a, b, c, d]
          timeout 850000 (Client.getMany client ["a1", "a2", "b1", "b2", "c1", "c2", "d1", "d2"])
            `shouldThrow` (== ClientError Timeout)

    -- Server a's first reply comes in five parts, 0.2 s apart.
    it "counts a timeout for a whole reply, not for each part of it" $
      withTwoConnectedServers oneAttempt { Client.optsTimeout = 0.5 }
        (map (DelayMS 200 . MR) ["VA 1", " f0", " c1", " O0\r\n", "x\r\nMN\r\n"] <> [Noop])
        [MR "VA 1 f0 c2 O4\r\ny\r\n", MR "MN\r\n"] $ \_ _ client ->
          Client.getMany client ["a1", "a2", "a3", "a4", "b1"] `shouldThrow` (== ClientError Timeout)

    -- Half of each server's value comes 0.3 s after half of the other's, as it
    -- can over a slow link that they share.
    it "starts the timeout again when as many bytes have come as the longest reply has" $ do
      let half = B.replicate 500 120
      withTwoConnectedServers oneAttempt { Client.optsTimeout = 0.5 }
        [MR ("VA 1000 f0 c1 O0\r\n" <> half), DelayMS 600 (MR (half <> "\r\nMN\r\n")), Noop]
        [DelayMS 300 (MR ("VA 1000 f0 c2 O2\r\n" <> half)), DelayMS 600 (MR (half <> "\r\nMN\r\n")), Noop] $
          \_ _ client -> Client.getMany client ["a1", "a2", "b1", "b2"] `shouldReturn`
            [("a1", (half <> half, 0, 1)), ("b1", (half <> half, 0, 2))]

    -- The same, but as over TLS, where nothing is known of a reply until all of
    -- a record, here a line, has come.
    it "starts the timeout again when as many bytes have come as a TLS record holds" $ do
      let half = B.replicate 10000 32
      withTwoConnectedServers
        oneAttempt { Client.optsTimeout = 0.5, Client.optsServerSpecsToServers = mapM . Server.newServerWith lineByLine }
        [MR ("VA 1 f0 c1 O0" <> half), DelayMS 600 (MR (half <> "\r\nx\r\nMN\r\n")), Noop]
        [DelayMS 300 (MR ("VA 1 f0 c2 O2" <> half)), DelayMS 600 (MR (half <> "\r\ny\r\nMN\r\n")), Noop] $
          \_ _ client -> Client.getMany client ["a1", "a2", "b1", "b2"] `shouldReturn`
            [("a1", ("x", 0, 1)), ("b1", ("y", 0, 2))]

    -- Server a's value comes in parts, 0.2 s apart. Server b sends a longer
    -- one, and then part of a shorter one.
    it "doesn't start the timeout again when only the shortest reply has as few bytes as have come" $ do
      let part = B.replicate 100 120
      withTwoConnectedServers oneAttempt { Client.optsTimeout = 0.5 }
        (map (DelayMS 200 . MR) ["VA 1000 f0 c1 O0\r\n", part, part, part, B.replicate 700 120 <> "\r\n"] <> [Noop])
        (MR ("VA 2000 f0 c2 O4\r\n" <> B.replicate 2000 121 <> "\r\nVA 9 f0 c3 O5\r\ny") : replicate 3 Noop) $
          \_ _ client -> timeout 1000000 (Client.getMany client ["a1", "a2", "a3", "a4", "b1", "b2"])
            `shouldThrow` (== ClientError Timeout)

    -- Server a stops in a short reply. Server b sends the first line of its own in
    -- parts, 0.2 s apart, so the length of that reply isn't known.
    it "doesn't start the timeout again for a short reply when the length of another isn't known" $
      withTwoConnectedServers oneAttempt { Client.optsTimeout = 0.5 }
        [MR "VA 9 f0 c1 O0\r\nx", Noop, Noop]
        (map (DelayMS 200 . MR) ("VA 1 f0 c2 O1" : replicate 3 (B.replicate 30 32)) <> [Noop, Noop]) $
          \_ _ client -> timeout 1000000 (Client.getMany client ["a1", "b1", "b2", "b3", "b4"])
            `shouldThrow` (== ClientError Timeout)

    -- Neither server answers the version check of a new connection.
    it "fails after one timeout when no server can be reached" $
      withMockServer [Noop, Noop] $ \a -> withMockServer [Noop, Noop] $ \b -> do
        client <- clientFor oneAttempt { Client.optsTimeout = 0.5 } [("a", a), ("b", b)]
        timeout 850000 (Client.getMany client ["a1", "b1"]) `shouldThrow` (== ClientError Timeout)

    forM_ [("nothing", Noop), ("part of a reply", MR "VA 9 f0 c1 O0\r\nx")] $ \(what, reply) ->
      it ("counts a timeout only against the server that sent " <> what) $
        withTwoConnectedServers oneAttempt { Client.optsTimeout = 0.3 }
          [reply, Noop, Noop] [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n", MR "VA 1 c3\r\nz\r\n"] $ \a b client -> do
            timeout 5000000 (Client.getMany client ["a1", "b1"]) `shouldThrow` (== ClientError Timeout)
            deadPorts client `shouldReturn` [mockPort a]
            Client.get client "b2" `shouldReturn` Just ("z", 0, 3)
            length . filter (== "version\r\n") <$> mockRequests b `shouldReturn` 1

    it "reads a server's replies wherever they are split" $ do
      let replies = "VA 1 f0 c1 O0\r\nw\r\nVA 2 f0 c2 O1\r\nxy\r\nMN\r\n"
      forM_ [1 .. B.length replies - 1] $ \cut -> do
        let (start, end) = B.splitAt cut replies
        withTwoConnectedServers Client.def
          [MR start, DelayMS 5 (MR end), Noop] [MR "VA 1 f0 c3 O2\r\nz\r\n", MR "MN\r\n"] $ \_ _ client ->
            Client.getMany client ["a1", "a2", "b1"] `shouldReturn`
              [("a1", ("w", 0, 1)), ("a2", ("xy", 0, 2)), ("b1", ("z", 0, 3))]

    -- The call looks at server a's connection between server b's replies, which
    -- come once server a has reset it.
    it "throws the error of a connection that a server reset" $ do
      reset <- newEmptyMVar
      withTwoConnectedServers oneAttempt
        [ReplyThenReset "" reset]
        [RunThen (takeMVar reset) (MR "VA 1 f0 c1 O0\r\nx\r\n"), DelayMS 100 (MR "MN\r\n")] $ \_ _ client ->
          Client.getMany client ["b1", "a1"] `shouldThrow` anyIOException

    -- Another request holds server a's only connection until server b has its
    -- batch.
    it "sends a server its batch while the first server's connection is in use" $
      withTwoConnectedServers (oneConnection Client.def { Client.optsTimeout = 30 })
        [MR "VA 1 f0 c1 O0\r\nx\r\n", MR "MN\r\n"] [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"] $ \a b client -> do
          many <- withConnectionsTo client [a] $
            async (Client.getMany client ["a1", "b1"])
              <* (waitForRequests b 3 `shouldReturn` ["version\r\n", "mg b1 v f c q O1\r\n", "mn\r\n"])
          timeout 5000000 (wait many) `shouldReturn` Just [("a1", ("x", 0, 1)), ("b1", ("y", 0, 2))]

    -- Other requests hold the only connections.
    forM_ [("one server's connection", take 1), ("any server's connection", id)] $ \(what, busy) ->
      it ("times out waiting for " <> what) $
        withTwoConnectedServers (oneConnection oneAttempt { Client.optsTimeout = 0.3 })
          [Noop] [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"] $ \a b client -> do
            withConnectionsTo client (busy [a, b]) $
              timeout 5000000 (Client.getMany client ["a1", "b1"]) `shouldThrow` (== ClientError Timeout)
            deadPorts client `shouldReturn` []
            servers <- toList <$> Cluster.getServers client
            mapM (readTVarIO . Server.waiting) servers `shouldReturn` [0, 0]

    -- Server a doesn't read its batch, which is larger than the socket buffers.
    -- Server b answers meanwhile.
    it "times out sending a server its batch" $
      withSilentListener $ \port _ _ ->
      withMockMemcached supportedVersion
        [DelayMS 50 (MR "HD c2 O0\r\n"), MR "MN\r\n", MR "VA 1 c2\r\ny\r\n"] $ \b -> do
        let a = MockServer { mockPort = port, mockRequests = return [], mockClosed = return 0 }
        client <- clientFor (smallBuffers (oneConnection oneAttempt)) [("a", a), ("b", b)]
        connectTo client [a, b]
        timeout 5000000 (Client.setMany client [("b", "y", 0, 0), ("a", C.replicate 250000 'x', 0, 0)])
          `shouldThrow` (== ClientError Timeout)
        deadPorts client `shouldReturn` [port]
        -- The connection's place in the pool is free again.
        timeout 5000000 (connectTo client [a]) `shouldReturn` Just ()
        -- Server b's connection is still open, and serves the next request.
        Client.get client "b" `shouldReturn` Just ("y", 0, 2)
        length . filter (== "version\r\n") <$> mockRequests b `shouldReturn` 1

    it "fails after one timeout when no server reads its batch" $
      withSilentListener $ \portA _ _ -> withSilentListener $ \portB _ _ -> do
        let silent port = MockServer { mockPort = port, mockRequests = return [], mockClosed = return 0 }
            large = C.replicate 250000 'x'
        client <- clientFor (smallBuffers oneAttempt { Client.optsTimeout = 0.5 }) [("a", silent portA), ("b", silent portB)]
        connectTo client [silent portA, silent portB]
        timeout 850000 (Client.setMany client [("a", large, 0, 0), ("b", large, 0, 0)])
          `shouldThrow` (== ClientError Timeout)

    -- Server a starts to read its second batch, which is larger than the socket
    -- buffers, after 0.6 s. Both servers answer their second one in 0.6 s.
    it "doesn't count the time it takes to send a batch against its replies" $
      withTwoConnectedServers (smallBuffers oneAttempt { Client.optsTimeout = 1 })
        [MR "HD c1 O0\r\nMN\r\n", DelayMS 600 Noop, DelayMS 600 (MR "HD c2 O0\r\nMN\r\n"), Noop]
        [MR "HD c3 O1\r\n", MR "MN\r\n", DelayMS 600 (MR "HD c4 O1\r\n"), MR "MN\r\n"] $ \_ _ client -> do
          let items size = [("a", C.replicate size 'x', 0, 0), ("b", "x", 0, 0)]
          Client.setMany client (items 1) `shouldReturn` [("a", 1), ("b", 3)]
          Client.setMany client (items 250000) `shouldReturn` [("a", 2), ("b", 4)]

    -- Server a answers once server b has its batch, and server c has had time to
    -- get its own.
    it "sends servers at most 512 KiB together" $ do
      sent <- newEmptyMVar
      withMockMemcached supportedVersion [MR "HD c3 O2\r\n", MR "HD c4 O3\r\n", MR "MN\r\n"] $ \b ->
        withMockMemcached supportedVersion [MR "HD c5 O4\r\n", MR "HD c6 O5\r\n", MR "MN\r\n"] $ \c -> do
          let look = waitForRequests b 4 >> threadDelay 50000 >> mapM (fmap length . mockRequests) [b, c]
              keys = ["a1", "a2", "b1", "b2", "c1", "c2"]
          withMockMemcached supportedVersion
            [RunThen (look >>= putMVar sent) (MR "HD c1 O0\r\n"), MR "HD c2 O1\r\n", MR "MN\r\n"] $ \a -> do
            client <- clientFor Client.def { Client.optsTimeout = 30 } [("a", a), ("b", b), ("c", c)]
            connectTo client [a, b, c]
            Client.setMany client [(key, C.replicate 100000 'x', 0, 0) | key <- keys] `shouldReturn` zip keys [1 ..]
            takeMVar sent `shouldReturn` [4, 1]

    -- Server a doesn't answer until the end. The request for c2 needs the only
    -- connection to server c, which the call has to give up as soon as server
    -- c's replies are there, before or after the request starts to wait.
    forM_ [("have arrived", False), ("are still to come", True)] $ \(state, late) ->
      it ("gives back a connection that a request waits for, when its replies " <> state) $ do
        [answerA, answerC] <- replicateM 2 newEmptyMVar
        unless late $ putMVar answerC ()
        withMockMemcached supportedVersion
          [RunThen (readMVar answerA) (MR "VA 1 f0 c1 O0\r\nw\r\n"), MR "MN\r\n"] $ \a ->
          withMockMemcached supportedVersion [MR "VA 1 f0 c2 O1\r\nx\r\n", MR "MN\r\n"] $ \b ->
          withMockMemcached supportedVersion
            [RunThen (readMVar answerC) (MR "VA 1 f0 c3 O2\r\ny\r\n"), MR "MN\r\n", MR "VA 1 c4\r\nz\r\n"] $ \c -> do
            client <- clientFor (oneConnection Client.def { Client.optsTimeout = 30 }) [("a", a), ("b", b), ("c", c)]
            connectTo client [a, b, c]
            withAsync (Client.getMany client ["a1", "b1", "c1"]) $ \many -> do
              _ <- waitForRequests a 2
              _ <- waitForRequests c (if late then 2 else 3)
              withAsync (Client.get client "c2") $ \other -> do
                when late $ waitUntilBlocked other >> threadDelay 50000 >> putMVar answerC ()
                timeout 5000000 (wait other) `shouldReturn` Just (Just ("z", 0, 4))
              servers <- toList <$> Cluster.getServers client
              mapM (readTVarIO . Server.waiting) servers `shouldReturn` [0, 0, 0]
              putMVar answerA ()
              wait many `shouldReturn` [("a1", ("w", 0, 1)), ("b1", ("x", 0, 2)), ("c1", ("y", 0, 3))]

    -- Server a sends its first reply, and the rest of its second one only at the
    -- end, while requests wait for both connections.
    let long = C.pack (take 100000 (cycle ['a' .. 'z']))
        reply = "VA 100000 f0 c2 O1\r\n" <> long <> "\r\n"
    forM_ [ (part <> how, cut, connect)
          | (part, cut) <- [("batch", 0), ("first line", 4), ("value", 70000), ("last line break", B.length reply - 1)]
          , (how, connect) <- waysToConnect ] $ \(part, cut, connect) ->
      it ("gives back a connection that a request waits for in the middle of another server's " <> part) $ do
        finish <- newEmptyMVar
        let (start, end) = B.splitAt cut reply
        withTwoConnectedServers (oneConnection Client.def
            { Client.optsTimeout = 30, Client.optsServerSpecsToServers = mapM . Server.newServerWith connect })
          [ MR ("VA 1 f0 c1 O0\r\nw\r\n" <> start), RunThen (readMVar finish) (MR (end <> "MN\r\n")), Noop
          , MR "VA 1 c3\r\nx\r\n" ]
          [MR "VA 1 f0 c4 O2\r\ny\r\nMN\r\n", Noop, MR "VA 1 c5\r\nz\r\n"] $ \a b client ->
            withAsync (Client.getMany client ["a1", "a2", "b1"]) $ \many -> do
              _ <- waitForRequests a 3 >> waitForRequests b 3
              withAsync (Client.get client "a3") $ \other -> do
                waitUntilBlocked other
                timeout 5000000 (Client.get client "b2") `shouldReturn` Just (Just ("z", 0, 5))
                putMVar finish ()
                wait other `shouldReturn` Just ("x", 0, 3)
              wait many `shouldReturn` [("a1", ("w", 0, 1)), ("a2", (long, 0, 2)), ("b1", ("y", 0, 4))]

    -- After the first batches, servers b and c read no more until they are told
    -- to. Their second ones are larger than the socket buffers.
    it "gives back a connection that a request waits for before it sends another batch" $ do
      [readB, readC] <- replicateM 2 newEmptyMVar
      let slow ready n = withMockMemcached supportedVersion
            [ MR ("HD c1 O" <> n <> "\r\nMN\r\n"), RunThen (readMVar ready) Noop
            , MR ("HD c2 O" <> n <> "\r\n"), MR "MN\r\n" ]
          items size = [(key, C.replicate n 'x', 0, 0) | (key, n) <- [("a", 1), ("b", size), ("c", size)]]
      withMockMemcached supportedVersion
        [MR "HD c1 O0\r\n", MR "MN\r\n", MR "HD c2 O0\r\n", MR "MN\r\n", MR "VA 1 c3\r\nz\r\n"] $ \a ->
        slow readB "1" $ \b -> slow readC "2" $ \c -> do
          client <- clientFor (smallBuffers (oneConnection Client.def { Client.optsTimeout = 30 }))
            [("a", a), ("b", b), ("c", c)]
          connectTo client [a, b, c]
          Client.setMany client (items 1) `shouldReturn` [("a", 1), ("b", 1), ("c", 1)]
          withAsync (Client.setMany client (items 250000)) $ \many -> do
            _ <- waitForRequests a 5
            withAsync (Client.get client "a2") $ \other -> do
              waitUntilBlocked other >> threadDelay 50000 >> putMVar readB ()
              timeout 5000000 (wait other) `shouldReturn` Just (Just ("z", 0, 3))
            putMVar readC ()
            wait many `shouldReturn` [("a", 2), ("b", 2), ("c", 2)]

    -- Server b answers last, and server a only once a request waits for b's
    -- connection. The one for a2 needs a's.
    it "reads a server's replies while a request waits for the connection to a silent one" $ do
      [answerA, answerB] <- replicateM 2 newEmptyMVar
      withTwoConnectedServers (oneConnection Client.def { Client.optsTimeout = 30 })
        [RunThen (readMVar answerA) (MR "VA 1 f0 c1 O0\r\nw\r\n"), MR "MN\r\n", MR "VA 1 c2\r\nx\r\n"]
        [RunThen (readMVar answerB) (MR "VA 1 f0 c3 O1\r\ny\r\n"), MR "MN\r\n", MR "VA 1 c4\r\nz\r\n"] $
        \a b client -> withAsync (Client.getMany client ["a1", "b1"]) $ \many -> do
          _ <- waitForRequests a 2 >> waitForRequests b 2
          withAsync (Client.get client "b2") $ \other -> do
            waitUntilBlocked other >> threadDelay 50000 >> putMVar answerA ()
            timeout 5000000 (Client.get client "a2") `shouldReturn` Just (Just ("x", 0, 2))
            putMVar answerB ()
            wait other `shouldReturn` Just ("z", 0, 4)
          wait many `shouldReturn` [("a1", ("w", 0, 1)), ("b1", ("y", 0, 3))]

    -- Server b's replies are read out of turn, as a request waits for its
    -- connection. Server a answers only at the end.
    it "sends only a server that fails its batch again, whichever is read first" $ do
      [answerA, closeB] <- replicateM 2 newEmptyMVar
      withTwoConnectedServers (oneConnection fastFailover { Client.optsTimeout = 30 })
        [RunThen (readMVar answerA) (MR "VA 1 f0 c1 O0\r\nw\r\n"), MR "MN\r\n"]
        [ RunThen (readMVar closeB) CloseConnection, MR "VA 1 c2\r\nx\r\n"
        , MR "VA 1 f0 c3 O1\r\ny\r\n", MR "MN\r\n" ] $ \a b client ->
          withAsync (Client.getMany client ["a1", "b1"]) $ \many -> do
            _ <- waitForRequests a 2 >> waitForRequests b 2
            withAsync (Client.get client "b2") $ \other -> do
              waitUntilBlocked other >> threadDelay 50000 >> putMVar closeB ()
              timeout 5000000 (wait other) `shouldReturn` Just (Just ("x", 0, 2))
            putMVar answerA ()
            wait many `shouldReturn` [("a1", ("w", 0, 1)), ("b1", ("y", 0, 3))]
            mockRequests a `shouldReturn` ["version\r\n", "mg a1 v f c q O0\r\n", "mn\r\n"]

    -- One call holds server b's only connection, and another gets keys from
    -- both servers. It must give a's back while it waits for b's.
    it "holds no connection while it waits for one" $ do
      answer <- newEmptyMVar
      withTwoConnectedServers (oneConnection Client.def { Client.optsTimeout = 30 })
        [MR "VA 1 f0 c1 O0\r\nx\r\n", MR "MN\r\n", MR "VA 1 c2\r\ny\r\n"]
        [ RunThen (readMVar answer) (MR "VA 1 f0 c3 O0\r\nz\r\n"), MR "MN\r\n"
        , MR "VA 1 f0 c4 O1\r\nw\r\n", MR "MN\r\n" ] $ \a b client ->
          withAsync (Client.getMany client ["b1"]) $ \one -> do
            _ <- waitForRequests b 2
            withAsync (Client.getMany client ["a1", "b2"]) $ \both -> do
              _ <- waitForRequests a 3
              timeout 5000000 (Client.get client "a2") `shouldReturn` Just (Just ("y", 0, 2))
              putMVar answer ()
              wait one `shouldReturn` [("b1", ("z", 0, 3))]
              wait both `shouldReturn` [("a1", ("x", 0, 1)), ("b2", ("w", 0, 4))]

    -- Server b never answers the version check of the connection being opened.
    it "holds no connection while it opens one" $
      withMockMemcached supportedVersion
        [MR "VA 1 f0 c1 O0\r\nx\r\n", MR "MN\r\n", MR "VA 1 c2\r\ny\r\n"] $ \a ->
      withMockServer [Noop, Noop] $ \b -> do
        client <- clientFor (oneConnection Client.def { Client.optsTimeout = 30 }) [("a", a), ("b", b)]
        withAsync (Client.getMany client ["a1", "b1"]) $ \_ -> do
          waitForRequests b 1 `shouldReturn` ["version\r\n"]
          timeout 5000000 (Client.get client "a2") `shouldReturn` Just (Just ("y", 0, 2))

    it "closes every server's connection when the caller is interrupted" $
      withTwoConnectedServers (oneConnection Client.def { Client.optsTimeout = 30 })
        [Noop, Noop, MR "VA 1 c1\r\nx\r\n"] [Noop, Noop, MR "VA 1 c2\r\ny\r\n"] $ \a b client ->
          withAsync (Client.getMany client ["a1", "b1"]) $ \running -> do
            waitForRequests a 3 `shouldReturn` ["version\r\n", "mg a1 v f c q O0\r\n", "mn\r\n"]
            waitForRequests b 3 `shouldReturn` ["version\r\n", "mg b1 v f c q O1\r\n", "mn\r\n"]
            timeout 5000000 (cancel running) `shouldReturn` Just ()
            waitFor 1 (mockClosed a) `shouldReturn` 1
            waitFor 1 (mockClosed b) `shouldReturn` 1
            -- Their places in the pools are free again.
            timeout 5000000 (Client.get client "a2") `shouldReturn` Just (Just ("x", 0, 1))
            timeout 5000000 (Client.get client "b2") `shouldReturn` Just (Just ("y", 0, 2))

    -- A server's sid hashes its host and port, so two servers can have the
    -- same sid. They are still two servers, and each gets its own keys.
    -- Where the requests went is checked first, as the batch fails if both
    -- keys go to one server.
    it "sends each server its own keys when their sids are equal" $
      withSameSidClient [MR "VA 1 f0 c1 O0\r\nx\r\n", MR "MN\r\n"] [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"] $
        \a b client -> do
          result <- tryIO (Client.getMany client ["a1", "b1"])
          mockRequests a `shouldReturn` ["version\r\n", "mg a1 v f c q O0\r\n", "mn\r\n"]
          mockRequests b `shouldReturn` ["version\r\n", "mg b1 v f c q O1\r\n", "mn\r\n"]
          result `shouldBe` Right [("a1", ("x", 0, 1)), ("b1", ("y", 0, 2))]

    -- A router can return a Server value made apart from the cluster's, but
    -- equal to it, so for the same host and port.
    it "sends the keys of equal servers in one batch" $
      withMockMemcached supportedVersion
        [MR "VA 1 f0 c1 O0\r\nx\r\n", MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"] $ \server -> do
          other <- Server.newServerDefault Server.defaultServerOptions (mockServerSpec server)
          let route cluster key
                | key == "k2" = return (Just other)
                | otherwise = find (== other) <$> Cluster.getServers cluster
          client <- Client.newClient [mockServerSpec server] Client.def { Client.optsGetServerForKey = route }
          Client.getMany client ["k1", "k2"] `shouldReturn` [("k1", ("x", 0, 1)), ("k2", ("y", 0, 2))]
          mockRequests server `shouldReturn`
            ["version\r\n", "mg k1 v f c q O0\r\n", "mg k2 v f c q O1\r\n", "mn\r\n"]

    it "sends each server its own keys when they share a failed IORef" $
      withSharedFailedClient [MR "VA 1 f0 c1 O0\r\nx\r\n", MR "MN\r\n"] [MR "VA 1 f0 c2 O1\r\ny\r\n", MR "MN\r\n"] $
        \a b client -> do
          result <- tryIO (Client.getMany client ["a1", "b1"])
          mockRequests a `shouldReturn` ["version\r\n", "mg a1 v f c q O0\r\n", "mn\r\n"]
          mockRequests b `shouldReturn` ["version\r\n", "mg b1 v f c q O1\r\n", "mn\r\n"]
          result `shouldBe` Right [("a1", ("x", 0, 1)), ("b1", ("y", 0, 2))]

    -- A batch is written whole before its replies are read, so it must be
    -- small enough that the replies can't fill the socket buffers first,
    -- which would leave both ends blocked until the attempt runs out of
    -- time. A server's requests go in batches of at most 256, each ended by
    -- an mn, and the opaques count on from one batch to the next.
    it "closes a batch once it holds 256 requests" $
      withServerAndClient
        (replicate 256 Noop ++ [MR "MN\r\n"] ++ replicate 43 Noop ++ [MR "VA 1 f0 c1 O299\r\nv\r\n", MR "MN\r\n"]) $
        \server client -> do
          Client.getMany client batchKeys `shouldReturn` [("key299", ("v", 0, 1))]
          (version, requests) <- splitAt 1 <$> mockRequests server
          version `shouldBe` ["version\r\n"]
          batchEnds requests `shouldBe` [256, 301]

    it "reads a malformed CAS or flags as zero rather than wrapping them" $
      withClient [MR "VA 3 f2 c-1 O0\r\nfoo\r\n", MR "VA 3 f4294967298 c7 O1\r\nbar\r\n", MR "MN\r\n"] $ \client ->
        Client.getMany client ["one", "two"] `shouldReturn` [("one", ("foo", 2, 0)), ("two", ("bar", 0, 7))]

    it "rejects a reply with a malformed value length" $
      withServerAndClientOpts oneAttempt [MR "VA (3) f2 c7 O0\r\nfoo\r\n", MR "MN\r\n"] $ \_ client ->
        Client.getMany client ["one"] `shouldThrow` isBadLength

    -- memcached sends a bare EN in place of a hit's VA line when reading the
    -- value from extstore misses, and before 1.6.18 for any miss that is not
    -- quiet.
    it "skips a miss reply with no opaque" $
      withServerAndClientOpts oneAttempt
        [ MR "VA 1 f0 c1 O0\r\na\r\n", MR "EN\r\n", MR "VA 1 f0 c3 O2\r\nc\r\n", MR "MN\r\n"
        , MR "VA 3 f2 c7\r\nfoo\r\n" ] $ \server client -> do
          Client.getMany client ["one", "two", "three"]
            `shouldReturn` [("one", ("a", 0, 1)), ("three", ("c", 0, 3))]
          Client.get client "other" `shouldReturn` Just ("foo", 2, 7)
          mockRequests server `shouldReturn`
            [ "version\r\n"
            , "mg one v f c q O0\r\n", "mg two v f c q O1\r\n", "mg three v f c q O2\r\n", "mn\r\n"
            , "mg other v f c\r\n" ]

    -- Each bare EN answers a request, so here the second is a reply too many.
    it "rejects bare EN replies without end, then uses a new connection" $
      withServerAndClientOpts oneAttempt
        [Repeat "EN\r\n", MR "VA 1 f0 c1 O0\r\ny\r\nMN\r\n"] $ \_ client -> do
          Client.getMany client ["one"] `shouldThrow` isUnexpectedResponse
          Client.getMany client ["one"] `shouldReturn` [("one", ("y", 0, 1))]

    it "rejects a bare EN after the reply to the last request" $
      withServerAndClientOpts oneAttempt [Noop, MR "VA 1 f0 c2 O1\r\nb\r\nEN\r\nMN\r\n"] $ \_ client ->
        Client.getMany client ["one", "two"] `shouldThrow` isUnexpectedResponse

    forM_
      [ ("no opaque", "VA 1 f0 c1\r\na\r\n")
      , ("an unknown opaque", "VA 1 f0 c1 O2\r\na\r\n")
      , ("an opaque out of order", "VA 1 f0 c2 O1\r\nb\r\nVA 1 f0 c1 O0\r\na\r\n")
      , ("a repeated opaque", "VA 1 f0 c1 O0\r\na\r\nVA 1 f0 c1 O0\r\na\r\n")
      , ("the opaque of the request a bare EN was counted for", "EN\r\nVA 1 f0 c1 O0\r\na\r\n")
      , ("an opaque that isn't a number", "VA 1 f0 c1 Ox\r\na\r\n")
      , ("an empty opaque", "VA 1 f0 c1 O\r\na\r\n")
      , ("an opaque too large for an Int", "VA 1 f0 c1 O18446744073709551616\r\na\r\n")
      , ("a miss whose opaque isn't a number", "EN Ox\r\n")
      ] $ \(problem, replies) ->
      it ("rejects a reply with " <> problem) $
        withServerAndClientOpts oneAttempt [Noop, Noop, MR (replies <> "MN\r\n")] $ \_ client ->
          Client.getMany client ["one", "two"] `shouldThrow` isUnexpectedResponse

    it "rejects a reply with an unknown code and no opaque as an unknown status" $
      withServerAndClientOpts oneAttempt [Noop, MR "XX\r\nMN\r\n"] $ \_ client ->
        Client.getMany client ["one"] `shouldThrow` (== ProtocolError (UnknownStatus "XX"))

    it "closes the connection after a reply out of step, so the next request gets its own reply" $
      -- Kept, the connection would answer the get with the stale VA.
      withServerAndClientOpts oneAttempt
        [Noop, MR "VA 1 f0 c1 O7\r\nx\r\nVA 3 f9 c9\r\nold\r\nMN\r\n", MR "VA 3 f2 c7\r\nfoo\r\n"] $
        \server client -> do
          Client.getMany client ["one"] `shouldThrow` isUnexpectedResponse
          Client.get client "two" `shouldReturn` Just ("foo", 2, 7)
          mockRequests server `shouldReturn`
            ["version\r\n", "mg one v f c q O0\r\n", "mn\r\n", "version\r\n", "mg two v f c\r\n"]

    it "closes the connection after a reply with an unknown code, so the next request gets its own reply" $
      -- The client can't tell where such a reply ends. Here the reply's two
      -- bytes read as the batch's MN, so, kept, the connection would answer
      -- the get with the real MN.
      withServerAndClientOpts oneAttempt
        [MR "XX 2 O0\r\nMN\r\n", MR "MN\r\n", MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server client -> do
          Client.getMany client ["one"] `shouldThrow` (== ProtocolError (UnknownStatus "XX"))
          Client.get client "two" `shouldReturn` Just ("foo", 2, 7)
          checksFirst <$> mockRequests server `shouldReturn`
            ["version\r\n", "version\r\n", "mg one v f c q O0\r\n", "mn\r\n", "mg two v f c\r\n"]

    -- A SERVER_ERROR whose text names no status, as memcached's proxy sends
    -- when a backend fails, is a server failure in a batch too: the batch is
    -- sent again on a new connection, and the retry's success leaves the
    -- server alive. The mock answers the first attempt's mn, as the proxy
    -- does, and keeps the connection open, so only the SERVER_ERROR can make
    -- the client send the batch again.
    it "sends the batch again after a server error" $
      withServerAndClientOpts fastFailover
        [MR "SERVER_ERROR backend failure\r\n", MR "MN\r\n", Noop, MR "VA 1 c5 O0\r\nv\r\nMN\r\n"] $
        \server client -> do
          Client.getMany client ["key"] `shouldReturn` [("key", ("v", 0, 5))]
          checksFirst <$> mockRequests server `shouldReturn`
            [ "version\r\n", "version\r\n"
            , "mg key v f c q O0\r\n", "mn\r\n", "mg key v f c q O0\r\n", "mn\r\n" ]
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) `shouldReturn` 0

    -- The proxy goes on to answer the batch's other keys and its mn. Here
    -- only the first key's backend has failed, so the second key's hit
    -- follows the SERVER_ERROR. The whole batch must still be sent again,
    -- and the result is the retry's.
    it "sends the whole batch again after a server error for one of its keys" $
      withServerAndClientOpts fastFailover
        [ MR "SERVER_ERROR backend failure\r\n", Noop, MR "VA 1 c1 O1\r\nw\r\nMN\r\n"
        , Noop, Noop, MR "VA 1 c5 O0\r\nv\r\nVA 1 c1 O1\r\nw\r\nMN\r\n" ] $
        \server client -> do
          Client.getMany client ["a", "b"] `shouldReturn` [("a", ("v", 0, 5)), ("b", ("w", 0, 1))]
          checksFirst <$> mockRequests server `shouldReturn`
            [ "version\r\n", "version\r\n"
            , "mg a v f c q O0\r\n", "mg b v f c q O1\r\n", "mn\r\n"
            , "mg a v f c q O0\r\n", "mg b v f c q O1\r\n", "mn\r\n" ]
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) `shouldReturn` 0

    -- As for a server failure, the batch is sent again on a new connection,
    -- and the failure counts towards marking the server dead.
    it "sends the batch again after a reply with an unknown code" $
      withServerAndClientOpts fastFailover
        [MR "XX O0\r\n", MR "MN\r\n", MR "VA 3 f2 c7 O0\r\nfoo\r\n", MR "MN\r\n"] $ \server client -> do
          Client.getMany client ["one"] `shouldReturn` [("one", ("foo", 2, 7))]
          checksFirst <$> mockRequests server `shouldReturn`
            [ "version\r\n", "version\r\n"
            , "mg one v f c q O0\r\n", "mn\r\n", "mg one v f c q O0\r\n", "mn\r\n" ]

    -- The mock closes the connection instead of answering the second request,
    -- so it never reads the first attempt's mn. The hit read before the close
    -- is dropped: the results come from the retry, where "two" misses quietly.
    it "sends the batch again after the server closes the connection part-way" $
      withServerAndClientOpts fastFailover
        [MR "VA 1 f0 c1 O0\r\na\r\n", CloseConnection, MR "VA 1 f0 c2 O0\r\nb\r\n", Noop, MR "MN\r\n"] $
          \server client -> do
            Client.getMany client ["one", "two"] `shouldReturn` [("one", ("b", 0, 2))]
            mockRequests server `shouldReturn`
              [ "version\r\n", "mg one v f c q O0\r\n", "mg two v f c q O1\r\n"
              , "version\r\n", "mg one v f c q O0\r\n", "mg two v f c q O1\r\n", "mn\r\n" ]

    -- The unknown reply answers the batch's mn, so the mock has recorded both
    -- requests of each attempt before the client sees it.
    it "marks the server dead once every attempt at a batch gets an unknown code" $
      withServerAndClientOpts fastFailover
        [Noop, MR "XX O0\r\nMN\r\n", Noop, MR "XX O0\r\nMN\r\n"] $ \server client -> do
          Client.getMany client ["one"] `shouldThrow` (== ProtocolError (UnknownStatus "XX"))
          Client.get client "two" `shouldThrow` (== ClientError NoServersReady)
          mockRequests server `shouldReturn`
            [ "version\r\n", "mg one v f c q O0\r\n", "mn\r\n"
            , "version\r\n", "mg one v f c q O0\r\n", "mn\r\n" ]

    -- A SERVER_ERROR whose text names no status counts against the server
    -- in a batch too. Each answers the batch's mn, so the mock has recorded
    -- both requests of each attempt before the client sees it.
    it "marks the server dead once every attempt at a batch gets a server error" $
      withServerAndClientOpts fastFailover
        [Noop, MR "SERVER_ERROR backend failure\r\nMN\r\n", Noop, MR "SERVER_ERROR backend failure\r\nMN\r\n"] $
        \server client -> do
          Client.getMany client ["key"] `shouldThrow` (== ProtocolError (E.ServerError "backend failure"))
          mockRequests server `shouldReturn`
            [ "version\r\n", "mg key v f c q O0\r\n", "mn\r\n"
            , "version\r\n", "mg key v f c q O0\r\n", "mn\r\n" ]
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

  describe "setMany" $ do
    it "stores each pair and returns its version" $
      withServerAndClient [MR "HD c1 O0\r\n", MR "HD c2 O1\r\n", MR "MN\r\n"] $ \server client -> do
        Client.setMany client [("one", "first", 1, 30), ("two", "second", 2, 0)]
          `shouldReturn` [("one", 1), ("two", 2)]
        mockRequests server `shouldReturn`
          [ "version\r\n"
          , "ms one 5 F1 T30 MS c O0\r\nfirst\r\n"
          , "ms two 6 F2 T0 MS c O1\r\nsecond\r\n"
          , "mn\r\n"
          ]

    it "maps encoded keys back to the caller's key" $
      withClient [MR "HD c4 O0\r\n", MR "MN\r\n"] $ \client ->
        Client.setMany client [("a b", "v", 0, 0)] `shouldReturn` [("a b", 4)]

    it "tells a plain key from another key's base64 form" $
      withServerAndClient [MR "HD c1 O0\r\n", MR "HD c2 O1\r\n", MR "MN\r\n"] $ \server client -> do
        Client.setMany client [("IA==", "a", 0, 0), (" ", "b", 0, 0)] `shouldReturn` [("IA==", 1), (" ", 2)]
        mockRequests server `shouldReturn`
          [ "version\r\n"
          , "ms IA== 1 F0 T0 MS c O0\r\na\r\n", "ms IA== 1 F0 T0 MS b c O1\r\nb\r\n", "mn\r\n" ]

    -- Error replies carry no opaque, so they must be read as errors before
    -- the reply is matched by its opaque.
    it "reports a server error in a batch as its status" $
      withServerAndClientOpts oneAttempt [MR "SERVER_ERROR out of memory storing object\r\n"] $ \_ client ->
        Client.setMany client [("key", "v", 0, 0)] `shouldThrow` (== OpError ErrOutOfMemory)

    it "stores a repeated key once per occurrence, in order" $
      withServerAndClient [MR "HD c1 O0\r\n", MR "HD c2 O1\r\n", MR "MN\r\n"] $ \server client -> do
        Client.setMany client [("key", "old", 0, 0), ("key", "new", 0, 0)]
          `shouldReturn` [("key", 1), ("key", 2)]
        mockRequests server `shouldReturn`
          [ "version\r\n"
          , "ms key 3 F0 T0 MS c O0\r\nold\r\n", "ms key 3 F0 T0 MS c O1\r\nnew\r\n", "mn\r\n" ]

    it "returns the versions in the order given, across servers" $
      withTwoServerClient
        [MR "HD c1 O0\r\n", MR "HD c2 O2\r\n", MR "MN\r\n"]
        [MR "HD c3 O1\r\n", MR "MN\r\n"] $ \a b client -> do
          Client.setMany client [("a1", "x", 0, 0), ("b1", "y", 0, 0), ("a2", "z", 0, 0)]
            `shouldReturn` [("a1", 1), ("b1", 3), ("a2", 2)]
          mockRequests a `shouldReturn`
            [ "version\r\n"
            , "ms a1 1 F0 T0 MS c O0\r\nx\r\n", "ms a2 1 F0 T0 MS c O2\r\nz\r\n", "mn\r\n" ]
          mockRequests b `shouldReturn` ["version\r\n", "ms b1 1 F0 T0 MS c O1\r\ny\r\n", "mn\r\n"]

    -- As for getMany, two servers with the same sid each get their own pairs.
    it "sends each server its own pairs when their sids are equal" $
      withSameSidClient [MR "HD c1 O0\r\n", MR "MN\r\n"] [MR "HD c2 O1\r\n", MR "MN\r\n"] $ \a b client -> do
        result <- tryIO (Client.setMany client [("a1", "x", 0, 0), ("b1", "y", 0, 0)])
        mockRequests a `shouldReturn` ["version\r\n", "ms a1 1 F0 T0 MS c O0\r\nx\r\n", "mn\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "ms b1 1 F0 T0 MS c O1\r\ny\r\n", "mn\r\n"]
        result `shouldBe` Right [("a1", 1), ("b1", 2)]

    it "checks every key before sending anything" $
      withServerAndClient [MR "HD c1 O0\r\n", MR "MN\r\n"] $ \server client -> do
        Client.setMany client [("key", "v", 0, 0), (C.replicate 251 'a', "v", 0, 0)]
          `shouldThrow` isInvalidKey
        Client.setMany client [("key", "v", 0, 0), ("", "v", 0, 0)] `shouldThrow` isInvalidKey
        mockRequests server `shouldReturn` []

    it "sends nothing for an empty list" $
      withServerAndClient [] $ \server client -> do
        Client.setMany client [] `shouldReturn` []
        mockRequests server `shouldReturn` []

    it "closes a batch once its requests reach 1 MiB" $ do
      let value n = C.replicate n 'x'
      withServerAndClient
        [ MR "HD c1 O0\r\n", MR "HD c2 O1\r\n", MR "MN\r\n"
        , MR "HD c3 O2\r\n", MR "MN\r\n", MR "HD c4 O3\r\n", MR "MN\r\n" ] $ \server client -> do
          -- one and two fit in 1 MiB; three is over 1 MiB, so it goes alone,
          -- and four would take its batch past 1 MiB.
          Client.setMany client
            [ ("one", value 400000, 0, 0), ("two", value 400000, 0, 0)
            , ("three", value 1100000, 0, 0), ("four", "v", 0, 0) ]
            `shouldReturn` [("one", 1), ("two", 2), ("three", 3), ("four", 4)]
          (version, requests) <- splitAt 1 <$> mockRequests server
          version `shouldBe` ["version\r\n"]
          map (== "mn\r\n") requests `shouldBe` [False, False, True, False, True, False, True]

    -- As for getMany, a batch holds at most 256 requests, and the opaques
    -- count on from one batch to the next.
    it "closes a batch once it holds 256 requests" $ do
      let stored i = MR ("HD c" <> asDecimal (i + 1) <> " O" <> asDecimal i <> "\r\n")
      withServerAndClient
        (map stored [0 .. 255 :: Int] ++ [MR "MN\r\n"] ++ map stored [256 .. 299 :: Int] ++ [MR "MN\r\n"]) $
        \server client -> do
          Client.setMany client [(key, "v", 0, 0) | key <- batchKeys] `shouldReturn` zip batchKeys [1 ..]
          (version, requests) <- splitAt 1 <$> mockRequests server
          version `shouldBe` ["version\r\n"]
          batchEnds requests `shouldBe` [256, 301]

    it "throws a reply other than stored, after reading the whole batch" $
      withMockServer
        (authExchange ++ [supported, MR "HD c1 O0\r\n", MR "NS O1\r\n", MR "MN\r\n", MR "VA 1 f0 c1\r\nv\r\n"]) $ \server -> do
        client <- Client.newClient [withCredentials server] Client.def
        Client.setMany client [("one", "v", 0, 0), ("two", "v", 0, 0)]
          `shouldThrow` (== OpError ErrItemNotStored)
        -- The same connection serves the next request; a new one would
        -- authenticate and ask for the version again.
        Client.get client "one" `shouldReturn` Just ("v", 0, 1)

    it "returns the versions from a retried batch" $
      withServerAndClientOpts fastFailover
        [MR "HD c1 O0\r\n", CloseConnection, MR "HD c3 O0\r\n", MR "HD c4 O1\r\n", MR "MN\r\n"] $ \_ client ->
          Client.setMany client [("one", "v", 0, 0), ("two", "v", 0, 0)]
            `shouldReturn` [("one", 3), ("two", 4)]

    it "reads a malformed CAS as zero rather than wrapping it" $
      withClient [MR "HD c-1 O0\r\n", MR "HD c18446744073709551621 O1\r\n", MR "MN\r\n"] $ \client ->
        Client.setMany client [("one", "v", 0, 0), ("two", "v", 0, 0)] `shouldReturn` [("one", 0), ("two", 0)]

  describe "deleteMany" $ do
    it "deletes present, missing and repeated keys alike" $
      withServerAndClient [MR "HD O0\r\n", MR "NF O1\r\n", MR "NF O2\r\n", MR "MN\r\n"] $ \server client -> do
        Client.deleteMany client ["one", "two", "one"] `shouldReturn` ()
        mockRequests server `shouldReturn`
          ["version\r\n", "md one O0\r\n", "md two O1\r\n", "md one O2\r\n", "mn\r\n"]

    it "deletes keys on every server" $
      withTwoServerClient [MR "HD O0\r\n", MR "MN\r\n"] [MR "NF O1\r\n", MR "MN\r\n"] $ \a b client -> do
        Client.deleteMany client ["a1", "b1"] `shouldReturn` ()
        mockRequests a `shouldReturn` ["version\r\n", "md a1 O0\r\n", "mn\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "md b1 O1\r\n", "mn\r\n"]

    -- As for getMany, two servers with the same sid each get their own keys.
    it "sends each server its own keys when their sids are equal" $
      withSameSidClient [MR "HD O0\r\n", MR "MN\r\n"] [MR "HD O1\r\n", MR "MN\r\n"] $ \a b client -> do
        result <- tryIO (Client.deleteMany client ["a1", "b1"])
        mockRequests a `shouldReturn` ["version\r\n", "md a1 O0\r\n", "mn\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "md b1 O1\r\n", "mn\r\n"]
        result `shouldBe` Right ()

    -- As for getMany, a batch holds at most 256 requests.
    it "closes a batch once it holds 256 requests" $ do
      let deleted i = MR ("HD O" <> asDecimal i <> "\r\n")
      withServerAndClient
        (map deleted [0 .. 255 :: Int] ++ [MR "MN\r\n"] ++ map deleted [256 .. 299 :: Int] ++ [MR "MN\r\n"]) $
        \server client -> do
          Client.deleteMany client batchKeys `shouldReturn` ()
          (version, requests) <- splitAt 1 <$> mockRequests server
          version `shouldBe` ["version\r\n"]
          batchEnds requests `shouldBe` [256, 301]

    it "checks every key before sending anything" $
      withServerAndClient [MR "HD O0\r\n", MR "MN\r\n"] $ \server client -> do
        Client.deleteMany client ["key", C.replicate 251 'a'] `shouldThrow` isInvalidKey
        Client.deleteMany client ["key", ""] `shouldThrow` isInvalidKey
        mockRequests server `shouldReturn` []

    it "sends nothing for an empty list" $
      withServerAndClient [] $ \server client -> do
        Client.deleteMany client [] `shouldReturn` ()
        mockRequests server `shouldReturn` []

    it "throws a reply other than deleted or not found" $
      withClient [MR "EX O0\r\n", MR "MN\r\n"] $ \client ->
        Client.deleteMany client ["key"] `shouldThrow` (== OpError ErrKeyExists)

    it "succeeds when a retried batch finds keys already deleted" $
      withServerAndClientOpts fastFailover
        [MR "HD O0\r\n", CloseConnection, MR "NF O0\r\n", MR "HD O1\r\n", MR "MN\r\n"] $ \server client -> do
          Client.deleteMany client ["one", "two"] `shouldReturn` ()
          mockRequests server `shouldReturn`
            [ "version\r\n", "md one O0\r\n", "md two O1\r\n"
            , "version\r\n", "md one O0\r\n", "md two O1\r\n", "mn\r\n" ]

  describe "client operations" $ do
    it "gets a hit" $
      withServerAndClient [MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server client -> do
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        mockRequests server `shouldReturn` ["version\r\n", "mg key v f c\r\n"]

    it "returns Nothing for a miss" $
      withClient [MR "EN\r\n"] $ \client ->
        Client.get client "key" `shouldReturn` Nothing

    it "rejects a reply meant for a different command" $
      withClient [MR "HD\r\n"] $ \client ->
        Client.get client "key" `shouldThrow` isUnexpectedResponse

    it "rejects an unknown reply" $
      withClient [MR "XX\r\n"] $ \client ->
        Client.get client "key" `shouldThrow` isUnknownStatus

    it "reads a malformed CAS or flags as zero rather than wrapping them" $
      withClient [MR "VA 3 f2 c-1\r\nfoo\r\n", MR "VA 3 f4294967298 c7\r\nfoo\r\n"] $ \client -> do
        Client.get client "key" `shouldReturn` Just ("foo", 2, 0)
        Client.get client "key" `shouldReturn` Just ("foo", 0, 7)

    it "rejects a reply with a malformed value length" $
      -- Sent twice, as a protocol error is retried once on a new connection.
      withClient [MR "VA (3) f2 c7\r\nfoo\r\n", MR "VA (3) f2 c7\r\nfoo\r\n"] $ \client ->
        Client.get client "key" `shouldThrow` isBadLength

    -- memcached started with -I over 128m stores such a value. The client
    -- used to refuse to read one, and to mark the server dead for it. One
    -- attempt, of 10 s, as reading the value can take longer than the
    -- default 750 ms on a busy machine.
    it "gets a value over 128 MiB without marking the server dead" $ do
      let value = C.replicate (128 * 1024 * 1024 + 1) 'v'
      withServerAndClientOpts patient { Client.optsServerRetries = 0 }
        [MR ("VA " <> asDecimal (B.length value) <> " f2 c7\r\n" <> value <> "\r\n")] $ \_ client -> do
          Client.get client "key" `shouldReturn` Just (value, 2, 7)
          Cluster.getServers client >>= mapM_ (\s -> readIORef (Server.failed s) `shouldReturn` 0)

    it "gets and touches a value" $
      withServerAndClient [MR "VA 3 f2 c7\r\nfoo\r\n", MR "EN\r\n"] $ \server client -> do
        Client.gat client "key" 60 `shouldReturn` Just ("foo", 2, 7)
        Client.gat client "key" 60 `shouldReturn` Nothing
        mockRequests server `shouldReturn`
          ["version\r\n", "mg key v f c T60\r\n", "mg key v f c T60\r\n"]

    it "touches a value" $
      withClient [MR "HD c3\r\n", MR "EN\r\n"] $ \client -> do
        Client.touch client "key" 60 `shouldReturn` Just 3
        Client.touch client "key" 60 `shouldReturn` Nothing

    it "stores and returns the server CAS" $
      withServerAndClient [MR "HD c9\r\n"] $ \server client -> do
        Client.set client "key" "foo" 2 30 `shouldReturn` 9
        mockRequests server `shouldReturn` ["version\r\n", "ms key 3 F2 T30 MS c\r\nfoo\r\n"]

    it "reports a set the server did not store" $
      withClient [MR "NS\r\n"] $ \client ->
        Client.set client "key" "foo" 0 0 `shouldThrow` (== OpError ErrItemNotStored)

    it "adds only when the key is new" $
      withClient [MR "HD c5\r\n", MR "NS\r\n"] $ \client -> do
        Client.add client "key" "v" 0 0 `shouldReturn` Just 5
        Client.add client "key" "v" 0 0 `shouldReturn` Nothing

    it "replaces only when the key exists and the CAS matches" $
      withClient [MR "HD c8\r\n", MR "NS\r\n", MR "NF\r\n", MR "EX\r\n"] $ \client -> do
        Client.replace client "key" "v" 0 0 Nothing `shouldReturn` Just 8
        Client.replace client "key" "v" 0 0 Nothing `shouldReturn` Nothing
        Client.replace client "key" "v" 0 0 (Just 4) `shouldReturn` Nothing
        Client.replace client "key" "v" 0 0 (Just 4) `shouldReturn` Nothing

    it "compares and swaps" $
      withServerAndClient [MR "HD c3\r\n", MR "EX\r\n", MR "NF\r\n"] $ \server client -> do
        Client.cas client "key" "v" 0 0 2 `shouldReturn` Just 3
        Client.cas client "key" "v" 0 0 2 `shouldReturn` Nothing
        Client.cas client "key" "v" 0 0 2 `shouldReturn` Nothing
        mockRequests server `shouldReturn`
          "version\r\n" : replicate 3 "ms key 1 F0 T0 C2 MS c\r\nv\r\n"

    it "deletes a present key" $
      withClient [MR "HD\r\n"] $ \client ->
        Client.delete client "key" Nothing `shouldReturn` True

    it "reports a delete of a missing key or with a stale CAS" $
      withClient [MR "NF\r\n", MR "EX\r\n"] $ \client -> do
        Client.delete client "key" Nothing `shouldReturn` False
        Client.delete client "key" (Just 5) `shouldReturn` False

    -- Every version is 0 on a memcached started with -C, so a version of 0
    -- is sent as it is, not taken to mean no check: a cas with it mustn't
    -- become a set.
    it "sends a version of 0 rather than skipping the check" $
      withServerAndClient
        [ MR "EX c0\r\n", MR "EX c0\r\n", MR "HD c5\r\n", MR "HD c6\r\n", MR "EX\r\n"
        , MR "VA 1 c7\r\n1\r\n", MR "VA 1 c8\r\n0\r\n" ] $ \server client -> do
          Client.cas client "key" "v" 0 0 0 `shouldReturn` Nothing
          Client.replace client "key" "v" 0 0 (Just 0) `shouldReturn` Nothing
          Client.append client "key" "v" (Just 0) `shouldReturn` Just 5
          Client.prepend client "key" "v" (Just 0) `shouldReturn` Just 6
          Client.delete client "key" (Just 0) `shouldReturn` False
          Client.increment client "key" 1 Nothing (Just 0) `shouldReturn` Just (1, 7)
          Client.decrement client "key" 1 Nothing (Just 0) `shouldReturn` Just (0, 8)
          mockRequests server `shouldReturn`
            [ "version\r\n", "ms key 1 F0 T0 C0 MS c\r\nv\r\n", "ms key 1 F0 T0 C0 MR c\r\nv\r\n"
            , "ms key 1 MA C0 c\r\nv\r\n", "ms key 1 MP C0 c\r\nv\r\n", "md key C0\r\n"
            , "ma key D1 C0 MI v c\r\n", "ma key D1 C0 MD v c\r\n" ]

    it "does not retry a command the server rejected" $
      withClient [MR "CLIENT_ERROR bad\r\n", MR "VA 3 f2 c7\r\nfoo\r\n"] $ \client ->
        Client.get client "key" `shouldThrow` isBadCommand

    it "reads version" $
      withClient [supported] $ \client ->
        Client.version client `shouldReturn` supportedVersion

    it "collects stats until END, keeping values that contain spaces" $
      withClient [MR "STAT curr_items 2\r\nSTAT rusage_user 0.1 0.2\r\nEND\r\n"] $ \client -> do
        result <- Client.stats client Nothing
        result `shouldSatisfy` allStats

    it "allows stats arguments containing spaces" $
      withServerAndClient [MR "END\r\n"] $ \server client -> do
        result <- Client.stats client (Just "cachedump 1 100")
        map snd result `shouldBe` [[]]
        mockRequests server `shouldReturn` ["version\r\n", "stats cachedump 1 100\r\n"]

    it "keeps byte 0xa0 in stats lines" $
      withClient [MR "ITEM voil\xc3\xa0 [2 b; 0 s]\r\nEND\r\n"] $ \client -> do
        result <- Client.stats client (Just "cachedump 1 1")
        map snd result `shouldBe` [[("ITEM", "voil\xc3\xa0 [2 b; 0 s]")]]

    it "keeps non-STAT stats lines" $
      withClient [MR "ITEM key [3 b; 0 s]\r\nEND\r\n"] $ \client -> do
        result <- Client.stats client (Just "cachedump 1 1")
        map snd result `shouldBe` [[("ITEM", "key [3 b; 0 s]")]]

    -- memcached lists some keys in cachedump as they are stored, and a key
    -- can hold a line break, here followed by END and a forged reply. The
    -- reply as stats reads it ends at that END, so stats must close the
    -- connection rather than leave the rest to be read as the next reply.
    it "closes its connection, so a dump cut short by a key can't answer a later request" $
      withServerAndClient
        [MR "ITEM k\nEND\r\nVA 4 f0 c0\r\nevil\r\n [1 b; 0 s]\r\nEND\r\n", MR "EN\r\n"] $ \server client -> do
          map snd <$> Client.stats client (Just "cachedump 1 0") `shouldReturn` [[("ITEM", "k")]]
          Client.get client "victim" `shouldReturn` Nothing
          -- The get went over a new connection, which checked the version.
          mockRequests server `shouldReturn`
            ["version\r\n", "stats cachedump 1 0\r\n", "version\r\n", "mg victim v f c\r\n"]
          mockClosed server `shouldReturn` 1

    -- A cachedump key's bytes read as a line of their own after the key's line
    -- break, so a key holding "k\nITEM forged [9 b; 0 s]" splits into two
    -- entries, the second one the server never sent as an entry.
    it "reads the bytes after a key's line break as further entries" $
      withServerAndClient [MR "ITEM k\nITEM forged [9 b; 0 s] [1 b; 0 s]\r\nEND\r\n"] $ \_ client ->
        map snd <$> Client.stats client (Just "cachedump 1 0")
          `shouldReturn` [[("ITEM", "k"), ("ITEM", "forged [9 b; 0 s] [1 b; 0 s]")]]

    -- A cachedump key whose bytes hold an empty line (here "k\n\ny") makes
    -- stats read an empty line after the first entry. That can only be a key's
    -- bytes, not a reply, so stats throws its error without sending the
    -- request again or marking the server dead, and a later request still
    -- reaches the server. The connection is closed all the same.
    it "throws a cachedump key's empty line without a retry or a dead mark" $
      withServerAndClient [MR "ITEM k\n\ny [1 b; 0 s]\r\nEND\r\n", MR "EN\r\n"] $ \server client -> do
        Client.stats client (Just "cachedump 1 0") `shouldThrow` isUnknownPkt
        Client.get client "victim" `shouldReturn` Nothing
        mockRequests server `shouldReturn`
          ["version\r\n", "stats cachedump 1 0\r\n", "version\r\n", "mg victim v f c\r\n"]
        mockClosed server `shouldReturn` 1

    -- The same for a key whose bytes hold a SERVER_ERROR line: memcached never
    -- sends one in the middle of a stats reply, so after the first entry it
    -- can only be a key's bytes, thrown without failing the server over.
    it "throws a cachedump key's SERVER_ERROR line without a retry or a dead mark" $
      withServerAndClient [MR "ITEM k\nSERVER_ERROR x [1 b; 0 s]\r\nEND\r\n", MR "EN\r\n"] $ \server client -> do
        Client.stats client (Just "cachedump 1 0") `shouldThrow` isServerError
        Client.get client "victim" `shouldReturn` Nothing
        mockRequests server `shouldReturn`
          ["version\r\n", "stats cachedump 1 0\r\n", "version\r\n", "mg victim v f c\r\n"]
        mockClosed server `shouldReturn` 1

    -- stats throws a key's error only once every server has answered. Here
    -- both servers list a key holding an empty line, and would list it again
    -- for a resend, so whichever server stats asks first, the other must
    -- still be asked. Neither is sent the request twice, and neither is
    -- marked dead.
    it "asks every server before throwing a cachedump key's error" $ do
      let dump = MR "ITEM k\n\ny [1 b; 0 s]\r\nEND\r\n"
      withTwoServerClient [dump, dump] [dump, dump] $ \a b client -> do
        Client.stats client (Just "cachedump 1 0") `shouldThrow` isUnknownPkt
        mockRequests a `shouldReturn` ["version\r\n", "stats cachedump 1 0\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "stats cachedump 1 0\r\n"]
        Cluster.getServers client >>= mapM_ (\s -> readIORef (Server.failed s) `shouldReturn` 0)

    -- A SERVER_ERROR on the reply's first line is the server's own reply, and
    -- one that names no status, as here, is a server failure: out of retries
    -- it marks the server dead, and a later request to it finds no server
    -- ready.
    it "fails the server over a SERVER_ERROR on the stats reply's first line" $
      withServerAndClientOpts
        Client.def { Client.optsServerRetries = 0, Client.optsDeadTimeout = 60 }
        [MR "SERVER_ERROR x\r\n"] $ \_ client -> do
        Client.stats client Nothing `shouldThrow` isServerError
        Client.get client "key" `shouldThrow` (== ClientError NoServersReady)

    -- The entries that keys' line breaks add count towards the limit of
    -- 262,144 entries like any others, so a dump they take over it fails the
    -- server over, as any reply that is too long does. Here 2,900 keys of 181
    -- bytes each hold 90 line breaks, so 2,900 items give 263,900 entries.
    it "fails the server over a dump that keys' line breaks take over the entry limit" $ do
      let item = "ITEM k" <> B.concat (replicate 90 "\nx") <> " [1 b; 0 s]\r\n"
      withServerAndClientOpts
        (slowStats Client.def { Client.optsServerRetries = 0, Client.optsDeadTimeout = 60 })
        [MR (B.concat (replicate 2900 item) <> "END\r\n")] $ \_ client -> do
        Client.stats client (Just "cachedump 1 0") `shouldThrow` isBadLength
        Client.get client "key" `shouldThrow` (== ClientError NoServersReady)

    -- stats reads its reply a line at a time: a line that starts with VA is
    -- an entry like any other, and each line is split as other replies are.
    it "splits each stats line as other replies are, even one that starts with VA" $
      withServerAndClientOpts oneAttempt
        [MR "STAT  a\tb   c\v \r\nVA 1\r\nz\r\nEND\r\n", MR "STAT a 1\r\n\r\nEND\r\n"] $ \_ client -> do
        map snd <$> Client.stats client Nothing `shouldReturn` [[("a\tb", "c\v"), ("VA", "1"), ("z", "")]]
        Client.stats client Nothing `shouldThrow` isUnknownPkt

    -- At 15 MiB, the first reply also checks that the byte limit leaves room
    -- for the longest lines stats conns sends.
    it "accepts a stats conns reply of 262,144 entries, but no entry more" $
      withServerAndClientOpts (slowStats oneAttempt)
        [ MR (B.concat (replicate 65536 connStats) <> "END\r\n")
        , MR (B.concat (replicate 65536 connStats) <> "STAT pid 1\r\nEND\r\n") ] $ \_ client -> do
        result <- Client.stats client (Just "conns")
        map (length . snd) result `shouldBe` [262144]
        Client.stats client (Just "conns") `shouldThrow` isBadLength

    it "rejects an endless stats reply, then uses a new connection" $
      withServerAndClientOpts (slowStats oneAttempt)
        [Repeat (B.concat (replicate 100 "STAT pid 1\r\n")), MR "STAT pid 2\r\nEND\r\n"] $ \_ client -> do
        Client.stats client Nothing `shouldThrow` isBadLength
        map snd <$> Client.stats client Nothing `shouldReturn` [[("pid", "2")]]

    -- Each line counts as sent, wherever its bytes are. 2,100 of these lines
    -- come to just over 16 MiB.
    forM_ [ ("long names", "STAT " <> C.replicate 8000 'x' <> " 1\r\n")
          , ("long values", "STAT big " <> C.replicate 8000 'x' <> "\r\n")
          , ("padding between tokens", "STAT a" <> C.replicate 8100 ' ' <> "b\r\n")
          , ("long keys in ITEM lines", "ITEM " <> C.replicate 8000 'x' <> " [1 b; 0 s]\r\n")
          ] $ \(shape, line) ->
      it ("rejects a stats reply of more than 16 MiB of lines with " <> shape) $
        withServerAndClientOpts (slowStats oneAttempt)
          [MR (B.concat (replicate 2100 line) <> "END\r\n")] $ \_ client ->
          Client.stats client Nothing `shouldThrow` isBadLength

    it "returns Nothing when arithmetic cannot create the item" $
      withClient [MR "NS\r\n"] $ \client ->
        Client.increment client "counter" 1 (Just (0, 30)) Nothing `shouldReturn` Nothing

    it "returns Nothing for arithmetic on a missing key it may not create, or with a stale CAS" $
      withServerAndClient [MR "NF\r\n", MR "EX\r\n"] $ \server client -> do
        Client.increment client "counter" 1 Nothing Nothing `shouldReturn` Nothing
        Client.decrement client "counter" 1 (Just (0, 0)) (Just 5) `shouldReturn` Nothing
        mockRequests server `shouldReturn`
          ["version\r\n", "ma counter D1 MI v c\r\n", "ma counter D1 C5 MD v c N0 J0\r\n"]

    it "returns the new counter value and CAS" $
      withServerAndClient [MR "VA 1 c2\r\n0\r\n"] $ \server client -> do
        Client.decrement client "counter" 1 (Just (10, 60)) Nothing `shouldReturn` Just (0, 2)
        mockRequests server `shouldReturn` ["version\r\n", "ma counter D1 MD v c N60 J10\r\n"]

    it "reads a malformed counter value as zero" $
      withClient [MR "VA 4 c3\r\n(42)\r\n"] $ \client ->
        Client.increment client "counter" 1 (Just (0, 0)) Nothing `shouldReturn` Just (0, 3)

    it "reports arithmetic on a non-numeric value" $
      withClient [MR "CLIENT_ERROR cannot increment or decrement non-numeric value\r\n"] $ \client ->
        Client.increment client "key" 1 (Just (0, 0)) Nothing `shouldThrow` (== OpError ErrValueNonNumeric)

    it "returns Nothing appending to a missing key" $
      withClient [MR "NS\r\n"] $ \client ->
        Client.append client "key" "more" Nothing `shouldReturn` Nothing

    it "prepends to an existing key" $
      withServerAndClient [MR "HD c4\r\n"] $ \server client -> do
        Client.prepend client "key" "pre" Nothing `shouldReturn` Just 4
        mockRequests server `shouldReturn` ["version\r\n", "ms key 3 MP c\r\npre\r\n"]

    it "appends only when the key exists and the CAS matches" $
      withServerAndClient [MR "HD c6\r\n", MR "EX c0\r\n", MR "NS c0\r\n"] $ \server client -> do
        Client.append client "key" "more" (Just 5) `shouldReturn` Just 6
        Client.append client "key" "more" (Just 5) `shouldReturn` Nothing
        Client.append client "key" "more" (Just 5) `shouldReturn` Nothing
        mockRequests server `shouldReturn` "version\r\n" : replicate 3 "ms key 4 MA C5 c\r\nmore\r\n"

    it "prepends only when the key exists and the CAS matches" $
      withServerAndClient [MR "HD c6\r\n", MR "EX c0\r\n", MR "NS c0\r\n"] $ \server client -> do
        Client.prepend client "key" "pre" (Just 5) `shouldReturn` Just 6
        Client.prepend client "key" "pre" (Just 5) `shouldReturn` Nothing
        Client.prepend client "key" "pre" (Just 5) `shouldReturn` Nothing
        mockRequests server `shouldReturn` "version\r\n" : replicate 3 "ms key 3 MP C5 c\r\npre\r\n"

    it "flushes" $
      withServerAndClient [MR "OK\r\n"] $ \server client -> do
        Client.flush client (Just 10) `shouldReturn` ()
        mockRequests server `shouldReturn` ["version\r\n", "flush_all 10\r\n"]

    it "reports an oversized value as a status, not a protocol failure" $
      withClient [MR "SERVER_ERROR object too large for cache\r\n"] $ \client ->
        Client.set client "key" "foo" 0 0 `shouldThrow` (== OpError ErrValueTooLarge)

    it "reports a server out of memory as a status" $
      withClient [MR "SERVER_ERROR out of memory storing object\r\n"] $ \client ->
        Client.set client "key" "foo" 0 0 `shouldThrow` (== OpError ErrOutOfMemory)

    -- memcached capitalises its out-of-memory errors for a large value it
    -- can't get memory for while reading it, and for a counter it can't
    -- create. They are statuses like the lowercase ones. Retried, a set
    -- would upload its value a second time, and the failures would mark a
    -- full but healthy server dead.
    it "reports a large value the server ran out of memory reading as a status, sending it once" $
      withServerAndClient [MR "SERVER_ERROR Out of memory during read\r\n", MR "VA 3 f2 c7\r\nfoo\r\n"] $
        \server client -> do
          Client.set client "key" "foo" 0 0 `shouldThrow` (== OpError ErrOutOfMemory)
          Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
          -- The error closed the connection, so the get opened a new one.
          mockRequests server `shouldReturn`
            ["version\r\n", "ms key 3 F0 T0 MS c\r\nfoo\r\n", "version\r\n", "mg key v f c\r\n"]

    it "reports a counter the server ran out of memory creating as a status, sending it once" $
      withServerAndClient [MR "SERVER_ERROR Out of memory allocating new item\r\n", MR "VA 3 f2 c7\r\nfoo\r\n"] $
        \server client -> do
          Client.increment client "counter" 1 (Just (0, 0)) Nothing `shouldThrow` (== OpError ErrOutOfMemory)
          Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
          mockRequests server `shouldReturn`
            ["version\r\n", "ma counter D1 MI v c N0 J0\r\n", "version\r\n", "mg key v f c\r\n"]

    it "returns no stats on a reset reply" $
      withClient [MR "RESET\r\n"] $ \client -> do
        result <- Client.stats client Nothing
        map snd result `shouldBe` [[]]

  -- Each test gets the value of 1 GiB + 1 byte from overLimitValue. hspec's
  -- beforeAll allocates it when the first of these tests runs, so a run that
  -- leaves them all out never allocates it. Every connection attempt to the
  -- client's server is refused, so an operation that tried to send the value
  -- would throw "Connection refused" instead.
  describe "oversized values" $ beforeAll overLimitValue $ do
    forM_
      [ ("set", \c v -> void (Client.set c "key" v 0 0))
      , ("add", \c v -> void (Client.add c "key" v 0 0))
      , ("replace", \c v -> void (Client.replace c "key" v 0 0 Nothing))
      , ("cas", \c v -> void (Client.cas c "key" v 0 0 1))
      , ("append", \c v -> void (Client.append c "key" v Nothing))
      , ("prepend", \c v -> void (Client.prepend c "key" v Nothing)) ] $ \(operation, run) ->
      it ("rejects an over-limit value from " <> operation <> " without sending anything") $ \over ->
        withRefusingClient Client.def $ \client ->
          run client over `shouldThrow` (== OpError ErrValueTooLarge)

    it "rejects an over-limit value in setMany without sending anything" $ \over ->
      withRefusingClient Client.def $ \client ->
        Client.setMany client [("key", over, 0, 0)] `shouldThrow` (== OpError ErrValueTooLarge)

    it "sends nothing when only one of setMany's values is over the limit" $ \over ->
      withRefusingClient Client.def $ \client ->
        Client.setMany client [("one", "v", 0, 0), ("two", over, 0, 0), ("three", "v", 0, 0)]
          `shouldThrow` (== OpError ErrValueTooLarge)

    -- No key has a server, so a value the client lets through fails with
    -- NoServersReady, before anything is sent.
    it "does not reject a value of exactly the limit" $ \over -> do
      let noServer = Client.def { Client.optsGetServerForKey = \_ _ -> return Nothing }
      withRefusingClient noServer $ \client -> do
        Client.set client "key" over 0 0 `shouldThrow` (== OpError ErrValueTooLarge)
        Client.set client "key" (B.take valueLimit over) 0 0
          `shouldThrow` (== ClientError NoServersReady)

  -- Every connection attempt is refused, as for oversized values, so an
  -- operation that sent its request would throw "Connection refused" instead.
  describe "oversized expirations" $ do
    forM_
      [ ("set", \c e -> void (Client.set c "key" "v" 0 e))
      , ("setMany", \c e -> void (Client.setMany c [("one", "v", 0, 0), ("two", "v", 0, e)]))
      , ("add", \c e -> void (Client.add c "key" "v" 0 e))
      , ("replace", \c e -> void (Client.replace c "key" "v" 0 e Nothing))
      , ("cas", \c e -> void (Client.cas c "key" "v" 0 e 1))
      , ("touch", \c e -> void (Client.touch c "key" e))
      , ("gat", \c e -> void (Client.gat c "key" e))
      , ("increment", \c e -> void (Client.increment c "key" 1 (Just (0, e)) Nothing))
      , ("decrement", \c e -> void (Client.decrement c "key" 1 (Just (0, e)) Nothing))
      , ("flush", \c e -> Client.flush c (Just e)) ] $ \(operation, run) ->
      it ("rejects an expiration over 2147483647 from " <> operation <> " without sending anything") $
        withRefusingClient Client.def $ \client ->
          forM_ [2147483648, maxBound] $ \e ->
            run client e `shouldThrow` (== ClientError (InvalidArgument "expiration exceeds 2147483647"))

    it "sends an expiration of 2147483647" $
      withServerAndClient [MR "HD c1\r\n", MR "OK\r\n"] $ \server client -> do
        Client.set client "key" "v" 0 2147483647 `shouldReturn` 1
        Client.flush client (Just 2147483647)
        mockRequests server `shouldReturn`
          ["version\r\n", "ms key 1 F0 T2147483647 MS c\r\nv\r\n", "flush_all 2147483647\r\n"]

  -- A reply the request cannot get is likely an earlier request's, so the
  -- connection must be closed. Kept, it would answer the next request with
  -- the stale reply scripted after it, such as "VA 3 f9 c9\r\nold\r\n".
  describe "replies out of step" $ do
    it "closes the connection after an unknown reply, so the next request gets its own reply" $
      withServerAndClient [MR "XX\r\nVA 3 f9 c9\r\nold\r\n", MR "EN\r\n"] $ \server client -> do
        Client.get client "a" `shouldThrow` (== ProtocolError (UnknownStatus "XX"))
        Client.get client "b" `shouldReturn` Nothing
        mockRequests server `shouldReturn` ["version\r\n", "mg a v f c\r\n", "version\r\n", "mg b v f c\r\n"]

    forM_
      [ ("a get", "GET", "HD c1\r\n", \c -> void (Client.get c "key"))
      , ("a get", "GET", "NF\r\n", \c -> void (Client.get c "key"))
      , ("a get-and-touch", "GAT", "HD c1\r\n", \c -> void (Client.gat c "key" 0))
      , ("a touch", "TOUCH", "VA 1 f0 c1\r\nx\r\n", \c -> void (Client.touch c "key" 0))
      , ("a touch", "TOUCH", "OK\r\n", \c -> void (Client.touch c "key" 0))
      , ("a set", "SET", "VA 1 f0 c1\r\nx\r\n", \c -> void (Client.set c "key" "v" 0 0))
      , ("an add", "ADD", "VA 1 f0 c1\r\nx\r\n", \c -> void (Client.add c "key" "v" 0 0))
      , ("a replace", "REPLACE", "VA 1 f0 c1\r\nx\r\n", \c -> void (Client.replace c "key" "v" 0 0 Nothing))
      , ("a cas", "SET", "VA 1 f0 c1\r\nx\r\n", \c -> void (Client.cas c "key" "v" 0 0 1))
      , ("an append", "APPEND", "VA 1 f0 c1\r\nx\r\n", \c -> void (Client.append c "key" "v" Nothing))
      , ("a prepend", "PREPEND", "VA 1 f0 c1\r\nx\r\n", \c -> void (Client.prepend c "key" "v" Nothing))
      , ("an increment", "INCREMENT", "HD c1\r\n", \c -> void (Client.increment c "key" 1 (Just (0, 0)) Nothing))
      , ("a decrement", "DECREMENT", "HD c1\r\n", \c -> void (Client.decrement c "key" 1 (Just (0, 0)) Nothing))
      , ("a delete", "DELETE", "VA 1 f0 c1\r\nx\r\n", \c -> void (Client.delete c "key" Nothing))
      , ("a delete", "DELETE", "EN\r\n", \c -> void (Client.delete c "key" Nothing))
      , ("a flush", "FLUSH", "HD\r\n", (`Client.flush` Nothing))
      , ("a version", "VERSION", "OK\r\n", void . Client.version) ] $
      \(request, operation, reply, run) -> do
        let code = C.takeWhile (\b -> b /= ' ' && b /= '\r') reply
        it ("closes the connection when " <> request <> " is answered with " <> C.unpack code) $
          withServerAndClient [MR (reply <> "VA 3 f9 c9\r\nold\r\n"), MR "VA 3 f2 c7\r\nfoo\r\n"] $
            \_ client -> do
              run client `shouldThrow` (== ProtocolError (UnexpectedResponse
                ("Expected " <> operation <> ", got: " <> show code)))
              Client.get client "next" `shouldReturn` Just ("foo", 2, 7)

    -- The reproduction from the review: the reply to a get from the classic
    -- text protocol, which leaves "foo" and "END" unread.
    it "answers each later request with its own reply" $
      withServerAndClient
        [MR "VALUE key 0 3\r\nfoo\r\nEND\r\n", MR "HD c9\r\n", MR "NF\r\n", MR "EN\r\n"] $ \server client -> do
          Client.get client "a" `shouldThrow` (== ProtocolError (UnknownStatus "VALUE"))
          Client.set client "b" "v" 0 0 `shouldReturn` 9
          Client.delete client "c" Nothing `shouldReturn` False
          Client.get client "d" `shouldReturn` Nothing
          mockRequests server `shouldReturn`
            [ "version\r\n", "mg a v f c\r\n"
            , "version\r\n", "ms b 1 F0 T0 MS c\r\nv\r\n", "md c\r\n", "mg d v f c\r\n" ]

    -- memcached 1.6.13 to 1.6.17, run with -o meta_response_old, sends OK
    -- in place of HD.
    it "takes OK as success for stores and deletes" $
      withClient [MR "OK c5\r\n", MR "OK\r\n"] $ \client -> do
        Client.set client "key" "v" 0 0 `shouldReturn` 5
        Client.delete client "key" Nothing `shouldReturn` True

    -- These take any command, such as the classic delete, which gets DELETED.
    it "returns any reply but an error from keyedOp, anyOp and allOp" $
      withServerAndClient (replicate 3 (MR "DELETED\r\n")) $ \server client -> do
        keyed <- Cluster.keyedOp client "key" (const "delete key\r\n")
        anyReply <- Cluster.anyOp client "delete key\r\n"
        allReplies <- Cluster.allOp client "delete key\r\n"
        map responseCode (keyed : anyReply : map snd allReplies) `shouldBe` replicate 3 "DELETED"
        mockRequests server `shouldReturn` "version\r\n" : replicate 3 "delete key\r\n"

  describe "retries and failover" $ do
    let fast = Client.def
          { Client.optsTimeout = 0.3
          , Client.optsRetryDelay = 0.01
          , Client.optsDeadTimeout = 0.3
          }
        -- A server marked dead stays dead for the rest of the test.
        fastStaysDead = fast { Client.optsDeadTimeout = 60 }
        -- Options for the attempts helper below. Each attempt fails as soon
        -- as the mock drops its connection; its 5 s are only so that a slow
        -- machine can't turn the drop into a timeout.
        dropping = fastStaysDead { Client.optsTimeout = 5 }
        withRetries n = dropping { Client.optsServerRetries = n }
        -- Up to three connections to the server.
        threeConnections opts = opts
          { Client.optsServerOptions = Client.defaultServerOptions { Client.soNumResources = 3 } }
        -- Leave three connections idle in the pool, each closed by the mock,
        -- as a restart of the server or memcached's idle_timeout leaves them.
        -- The mock reads a request on each, then closes it without replying.
        -- If a second request was sent, the mock closes the connection with
        -- it unread, so Linux resets the connection, as a firewall may.
        -- Reading each connection must then fail as the given selector
        -- expects. The mock answers each connection's version check at once,
        -- but serves its scripted responses one connection at a time, so
        -- every request is sent before any connection is read. The server from getServers
        -- has no time limit, so this gives up after 5 s, which fails the test
        -- rather than hanging it.
        leaveThreeClosed s requests failure = do
          finished <- timeout 5000000 $
            Server.withSocket s $ \a -> Server.withSocket s $ \b -> Server.withSocket s $ \c -> do
              mapM_ (`sendRaw` requests) [a, b, c]
              mapM_ ((`shouldThrow` failure) . recvResponse) [a, b, c]
          finished `shouldBe` Just ()
        -- An operation for allOp' that sends mn, reads the reply, then runs
        -- the given action. Against a mock that drops the first connection
        -- and answers the second with MN, its first attempt fails as a
        -- server failure, and only the retry runs the action.
        onRetry action s = Server.withSocket s $ \c -> sendRaw c "mn\r\n" >> recvResponse c >> action
        -- Work that never blocks, as reading a reply doesn't while a server
        -- sends it faster than it is read. While asynchronous exceptions are
        -- masked, nothing can interrupt it: yield lets other threads run,
        -- but isn't interruptible. It ends by itself after 5 s, so work that
        -- nothing interrupts fails the test rather than hanging it.
        neverBlocks = do
          start <- getMonotonicTime
          let loop = do
                yield
                now <- getMonotonicTime
                when (now - start < 5) loop
          loop

    it "retries after the server drops the connection" $
      withServerAndClientOpts fast [CloseConnection, MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server client -> do
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        -- The retry's new connection checks the version again.
        mockRequests server `shouldReturn`
          ["version\r\n", "mg key v f c\r\n", "version\r\n", "mg key v f c\r\n"]

    it "retries after a server error" $
      withServerAndClientOpts fast [MR "SERVER_ERROR busy\r\n", MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server client -> do
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        mockRequests server `shouldReturn`
          ["version\r\n", "mg key v f c\r\n", "version\r\n", "mg key v f c\r\n"]

    -- A SERVER_ERROR whose text names no status counts against the server
    -- for a request that can be repeated too: once every attempt has got
    -- one, it is thrown and the server is marked dead. Behind memcached's
    -- proxy, a get for a key on a failed backend marks the whole proxy dead
    -- this way.
    it "marks the server dead once every attempt gets a server error" $
      withServerAndClientOpts fastFailover
        [MR "SERVER_ERROR backend failure\r\n", MR "SERVER_ERROR backend failure\r\n"] $ \server client -> do
          Client.get client "key" `shouldThrow` (== ProtocolError (E.ServerError "backend failure"))
          mockRequests server `shouldReturn`
            ["version\r\n", "mg key v f c\r\n", "version\r\n", "mg key v f c\r\n"]
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    it "retries after an operation times out" $
      withServerAndClientOpts fast [DelayMS 350 Noop, MR "VA 3 f2 c7\r\nfoo\r\n"] $ \_ client ->
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

    -- Counting the retries down from minBound must not wrap round to
    -- maxBound.
    it "tries an operation once when retries are zero or negative" $
      mapM (\n -> (n,) <$> attempts (withRetries n)) [0, -1, minBound]
        `shouldReturn` [(0, 1), (-1, 1), (minBound, 1)]

    it "tries an operation twice with one retry" $
      attempts (withRetries 1) `shouldReturn` 2

    it "tries an operation three times with two retries" $
      attempts (withRetries 2) `shouldReturn` 3

    it "retries an operation once by default, so tries it twice" $ do
      Client.optsServerRetries Client.def `shouldBe` 1
      attempts dropping `shouldReturn` 2

    it "marks a server dead once its retries run out, then revives it" $
      withServerAndClientOpts fast [CloseConnection, CloseConnection, MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server client -> do
        -- The default of one retry means two attempts in total.
        Client.get client "key" `shouldThrow` isUnexpectedEOF
        mockRequests server `shouldReturn`
          ["version\r\n", "mg key v f c\r\n", "version\r\n", "mg key v f c\r\n"]
        Client.get client "key" `shouldThrow` (== ClientError NoServersReady)
        threadDelay 400000
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

    -- A retry must be as interruptible as the first attempt: its timeout
    -- must interrupt it wherever it is, not only once it blocks. Here the
    -- retry gets its reply, then works without blocking. Its 300 ms must
    -- still run out, as a server failure that marks the server dead.
    it "times out a retry that never blocks" $
      withServerAndClientOpts fastStaysDead [CloseConnection, MR "MN\r\n"] $ \server client -> do
        [s] <- toList <$> Cluster.getServers client
        Cluster.allOp' client (onRetry neverBlocks) `shouldThrow` (== ClientError Timeout)
        mockRequests server `shouldReturn` ["version\r\n", "mn\r\n", "version\r\n", "mn\r\n"]
        readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- So can the caller's own asynchronous exceptions, such as a cancel.
    -- The retry has 5 s, so only the caller can interrupt it in time. An
    -- interrupted operation doesn't count against the server.
    it "lets the caller interrupt a retry that never blocks" $
      withServerAndClientOpts dropping [CloseConnection, MR "MN\r\n"] $ \server client -> do
        [s] <- toList <$> Cluster.getServers client
        retrying <- newEmptyMVar
        running <- async $ Cluster.allOp' client (onRetry (putMVar retrying () >> neverBlocks))
        timeout 5000000 (takeMVar retrying) `shouldReturn` Just ()
        start <- getMonotonicTime
        cancel running
        end <- getMonotonicTime
        (end - start) `shouldSatisfy` (< 2)
        mockRequests server `shouldReturn` ["version\r\n", "mn\r\n", "version\r\n", "mn\r\n"]
        readIORef (Server.failed s) `shouldReturn` 0

    -- One thread watches a client's requests, for as long as there are any.
    -- Here three that get no reply overlap, and three more follow once that
    -- thread has ended, so that the first of them must start another.
    it "times out each request at its own time, whichever others are running" $
      withSilentListener $ \port _ _ -> do
        client <- Client.newClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth]
          fast { Client.optsServerRetries = 0, Client.optsDeadTimeout = 0 }
        replicateM_ 2 $ do
          times <- timeout 5000000 $ forConcurrently [0, 50, 290] $ \ms -> do
            threadDelay (ms * 1000)
            start <- getMonotonicTime
            Client.get client "key" `shouldThrow` (== ClientError Timeout)
            subtract start <$> getMonotonicTime
          times `shouldSatisfy` maybe False (all (\time -> time >= 0.3 && time < 0.5))
          threadDelay 100000

    -- Some of these start while that thread goes through the ones it knows.
    it "times out every one of many requests" $
      withServerAndClientOpts (oneConnection fast { Client.optsServerRetries = 0, Client.optsTimeout = 0.02 }) [Noop] $
        \_ client -> do
          [s] <- toList <$> Cluster.getServers client
          let request = Client.get client "key" `shouldThrow` (== ClientError Timeout)
          finished <- Server.withSocket s $ \_ ->
            timeout 10000000 $ forConcurrently [1 .. 100 :: Int] $ \_ -> replicateM_ 20 request
          void finished `shouldBe` Just ()

    it "leaves a thread alone once its request has finished" $
      withServerAndClientOpts fast [MR "EN\r\n"] $ \_ client -> do
        Client.get client "key" `shouldReturn` Nothing
        threadDelay 500000

    -- The resolver ignores asynchronous exceptions until let go (after 5 s at
    -- most). Run as connecting runs, masked and holding a slot, the attempt
    -- must still time out on time, as a server failure.
    it "times out an attempt whose host lookup can't be interrupted" $
      withServerAndClientOpts oneAttempt { Client.optsTimeout = 0.3 } [Noop] $ \_ client -> do
        [s] <- toList <$> Cluster.getServers client
        hostLookup <- newLookup
        held <- newEmptyMVar
        finished <- newEmptyMVar
        let resolve _ _ _ = uninterruptibleMask_ (readMVar held) >> putMVar finished () >> return []
            connecting s' = Server.withSocket s' $ \_ -> mask_ (addressesOf hostLookup resolve "memcached.test" "11211")
        release <- forkIO $ threadDelay 5000000 >> void (tryPutMVar held ())
        start <- getMonotonicTime
        Cluster.allOp' client connecting `shouldThrow` (== ClientError Timeout)
        end <- getMonotonicTime
        (end - start) `shouldSatisfy` (< 2)
        readIORef (Server.failed s) >>= (`shouldNotBe` 0)
        void (tryPutMVar held ())
        killThread release
        timeout 1000000 (takeMVar finished) `shouldReturn` Just ()

    -- An attempt that finds a lookup left running by a timeout waits for it.
    it "waits for the host lookup that a timed-out attempt left running" $ do
      hostLookup <- newLookup
      calls <- newIORef (0 :: Int)
      held <- newEmptyMVar
      let resolve _ _ _ = atomicModifyIORef' calls (\n -> (n + 1, ())) >> readMVar held >> return []
          lookUp = addressesOf hostLookup resolve "memcached.test" "11211"
      timeout 100000 lookUp `shouldReturn` Nothing
      waiting <- async lookUp
      timeout 1000000 (waitUntilBlocked waiting) `shouldReturn` Just ()
      putMVar held ()
      timeout 1000000 (wait waiting) `shouldReturn` Just []
      readIORef calls `shouldReturn` 1

    -- A failed lookup's error reaches its waiters and isn't kept.
    it "rethrows the error of a host lookup that fails, then looks it up again" $ do
      hostLookup <- newLookup
      firstCall <- newIORef True
      let resolve _ _ _ = do
            first <- atomicModifyIORef' firstCall (False,)
            if first then ioError (userError "no such host") else return []
          lookUp = addressesOf hostLookup resolve "memcached.test" "11211"
      timeout 1000000 (try lookUp)
        `shouldReturn` Just (Left (userError "no such host") :: Either IOError [N.AddrInfo])
      timeout 1000000 lookUp `shouldReturn` Just []

    -- Each attempt runs with asynchronous exceptions as the caller has them:
    -- a caller that masks them gets every attempt masked, and one that
    -- doesn't, none. The first attempt fails as the mock drops its
    -- connection, and the retry gets MN.
    it "runs every attempt in the caller's masking state" $ do
      let statesOfAttempts withState =
            withServerAndClientOpts dropping [CloseConnection, MR "MN\r\n"] $ \_ client -> do
              states <- newIORef []
              let record = do
                    state <- getMaskingState
                    atomicModifyIORef' states (\earlier -> (earlier ++ [state], ()))
              _ <- withState $ Cluster.allOp' client $ \s -> Server.withSocket s $ \c ->
                record >> sendRaw c "mn\r\n" >> recvResponse c
              readIORef states
      mapM (\(state, withState) -> (state,) <$> statesOfAttempts withState)
        [(Unmasked, id), (MaskedInterruptible, mask_)]
        `shouldReturn`
          [(Unmasked, [Unmasked, Unmasked]), (MaskedInterruptible, [MaskedInterruptible, MaskedInterruptible])]

    -- The first attempt fails on one of the closed connections: it reads
    -- the end of a closed one, and can't send on a reset one. The retry must
    -- open a new connection rather than take another of them.
    forM_
      [ ("closed", \s -> leaveThreeClosed s "mn\r\n" isUnexpectedEOF)
      , ("reset", \s -> leaveThreeClosed s "mn\r\nmn\r\n" anyIOException)
      ] $ \(ended, leaveThree) ->
      it ("retries on a new connection when the server has " <> ended <> " the idle ones") $
        withServerAndClientOpts (threeConnections fast)
          [CloseConnection, CloseConnection, CloseConnection, MR "EN\r\n"] $ \server client -> do
            [s] <- toList <$> Cluster.getServers client
            leaveThree s
            Client.get client "key" `shouldReturn` Nothing
            readIORef (Server.failed s) `shouldReturn` 0
            mockRequests server `shouldReturn`
              replicate 3 "version\r\n" ++ replicate 3 "mn\r\n" ++ ["version\r\n", "mg key v f c\r\n"]

    -- An attempt that times out holding a connection closes the idle ones
    -- too. The mock reads the first connection's requests but never answers
    -- them, and has yet to read the others', so a retry on one of those
    -- would read the reply to its old request, MN. Whichever connection the
    -- first attempt takes, the mock answers a new one with EN.
    it "retries on a new connection when a request times out while others are idle" $
      withServerAndClientOpts (threeConnections fast)
        [Noop, Noop, MR "MN\r\n", MR "MN\r\n", MR "EN\r\n"] $ \_ client -> do
          [s] <- toList <$> Cluster.getServers client
          Server.withSocket s $ \a -> Server.withSocket s $ \b -> Server.withSocket s $ \c ->
            mapM_ (`sendRaw` "mn\r\n") [a, b, c]
          Client.get client "key" `shouldReturn` Nothing
          readIORef (Server.failed s) `shouldReturn` 0

    -- The only attempt fails on one of the closed connections and marks the
    -- server dead, which oneAttempt uses again at once. On Linux, it reads
    -- the end of that connection even once its request has drawn a reset.
    -- The next get must open a new connection rather than take another of
    -- them.
    it "opens a new connection once a server marked dead by a closed connection is back" $
      withServerAndClientOpts (threeConnections oneAttempt)
        [CloseConnection, CloseConnection, CloseConnection, MR "EN\r\n"] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          leaveThreeClosed s "mn\r\n" isUnexpectedEOF
          Client.get client "key" `shouldThrow` isUnexpectedEOF
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)
          Client.get client "key" `shouldReturn` Nothing
          mockRequests server `shouldReturn`
            replicate 3 "version\r\n" ++ replicate 3 "mn\r\n" ++ ["version\r\n", "mg key v f c\r\n"]

    -- A failed request closes only the idle connections. Here the mock drops
    -- the get's connection 300 ms after the request, while another thread
    -- holds the pool's second connection, which must stay open.
    it "leaves open a connection another thread is using when a request fails" $
      withServerAndClientOpts (threeConnections oneAttempt) [DelayMS 300 CloseConnection, Noop] $ \server client -> do
        [s] <- toList <$> Cluster.getServers client
        failing <- async $ Client.get client "key"
        waitForRequests server 2 `shouldReturn` ["version\r\n", "mg key v f c\r\n"]
        held <- newEmptyMVar
        release <- newEmptyMVar
        holder <- async $ Server.withSocket s $ \c -> putMVar held c >> takeMVar release
        inUse <- takeMVar held
        wait failing `shouldThrow` isUnexpectedEOF
        putMVar release ()
        wait holder
        sendRaw inUse "mn\r\n" `shouldReturn` ()

    -- The reply to a request that timed out still comes, on its connection,
    -- so the connection must be closed rather than handed to the thread
    -- waiting for the pool, which would read that reply. The waiting thread
    -- uses Server.withSocket, with no time limit, and returns the reply it
    -- reads. The mock serves one connection at a time: it answers that
    -- thread once it has sent the late reply, 250 ms after the get gives up.
    it "doesn't hand the connection of a request that timed out to a waiting thread" $
      withServerAndClientOpts (oneConnection fastStaysDead { Client.optsServerRetries = 0, Client.optsTimeout = 0.5 })
        [DelayMS 750 (MR "VA 3 f9 c9\r\nold\r\n"), MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          timingOut <- async $ Client.get client "key"
          waitForRequests server 2 `shouldReturn` ["version\r\n", "mg key v f c\r\n"]
          waiting <- async $ Server.withSocket s $ \c -> sendRaw c "mg key v f c\r\n" >> recvResponse c
          waitUntilBlocked waiting
          wait timingOut `shouldThrow` (== ClientError Timeout)
          fmap responseValue <$> timeout 5000000 (wait waiting) `shouldReturn` Just "foo"

    -- The same goes for a request that fails against the server in another
    -- way: a batch's connection may still hold replies it hasn't read, and
    -- one the server dropped can only fail again. retryOp's close s, which
    -- closes the idle connections, can't protect the waiting thread: from
    -- resource-pool 0.3 on, it has the slot as soon as withSocket gives it
    -- back. The mock fails the request 300 ms after it has recorded it.
    forM_
      [ ("a batch whose replies are out of step", \c -> void (Client.getMany c ["one"]),
          [Noop, DelayMS 300 (MR "VA 1 f0 c1 O7\r\nx\r\nVA 3 f9 c9\r\nold\r\nMN\r\n")],
          ["version\r\n", "mg one v f c q O0\r\n", "mn\r\n"], isUnexpectedResponse)
      , ("a batch whose reply has an unknown code", \c -> void (Client.getMany c ["one"]),
          [Noop, DelayMS 300 (MR "XX 2 O0\r\nMN\r\n")],
          ["version\r\n", "mg one v f c q O0\r\n", "mn\r\n"], isUnknownStatus)
      , ("a request the server dropped", \c -> void (Client.get c "key"),
          [DelayMS 300 CloseConnection], ["version\r\n", "mg key v f c\r\n"], isUnexpectedEOF)
      ] $ \(request, run, replies, requests, failure) ->
      it ("doesn't hand the connection of " <> request <> " to a waiting thread") $
        withServerAndClientOpts (oneConnection oneAttempt) (replies ++ [MR "VA 3 f2 c7\r\nfoo\r\n"]) $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          failing <- async $ run client
          waitForRequests server (length requests) `shouldReturn` requests
          waiting <- async $ Server.withSocket s $ \c -> sendRaw c "mg two v f c\r\n" >> recvResponse c
          waitUntilBlocked waiting
          wait failing `shouldThrow` failure
          fmap responseValue <$> timeout 5000000 (wait waiting) `shouldReturn` Just "foo"

    -- Another thread holds the only connection, through Server.withSocket,
    -- until the operation has given up. Both of its attempts wait their whole
    -- timeout for the connection, so it never reaches the server. Single
    -- requests, batches and stats each reach withSocket by their own path.
    -- The holder lets go after 3 s at the latest, so a wait with no limit
    -- fails the test rather than hanging it.
    forM_
      [ ("a request", \c -> void (Client.delete c "key" Nothing), [MR "HD\r\n"], ["md key\r\n"])
      , ("a batch", \c -> void (Client.getMany c ["key"]), [Noop, MR "MN\r\n"], ["mg key v f c q O0\r\n", "mn\r\n"])
      , ("stats", \c -> void (Client.stats c Nothing), [MR "END\r\n"], ["stats\r\n"])
      ] $ \(operation, run, replies, requests) ->
      it ("doesn't mark a server dead when " <> operation <> " times out waiting for its only connection") $
        withServerAndClientOpts (oneConnection fastStaysDead) replies $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          held <- newEmptyMVar
          done <- newEmptyMVar
          holder <- async $ Server.withSocket s $ \_ -> putMVar held () >> timeout 3000000 (takeMVar done)
          takeMVar held
          start <- getMonotonicTime
          run client `shouldThrow` (== ClientError Timeout)
          end <- getMonotonicTime
          putMVar done ()
          _ <- wait holder
          -- It was retried: each attempt waited the whole timeout.
          (end - start) `shouldSatisfy` (>= 0.6)
          readIORef (Server.failed s) `shouldReturn` 0
          run client
          -- The holder opened the connection, and checked the version.
          mockRequests server `shouldReturn` "version\r\n" : requests

    -- An attempt that runs out of time before it holds a slot never reached
    -- the server, so unlike a server failure it closes no idle connection.
    -- With one stripe, an attempt waits only while every slot is taken, so
    -- none is idle then. But with optsTimeout = 0, every attempt runs
    -- out of time before it starts. Here the client with that timeout shares
    -- the server with one that has left a connection idle in the pool. If
    -- optsTimeout = 0 is ever given another meaning, this test needs
    -- another way to reach that path.
    it "doesn't close the idle connections when a request runs out of time before it gets one" $
      withServerAndClientOpts fastStaysDead [Noop] $ \_ client -> do
        servers <- Cluster.getServers client
        [s] <- return (toList servers)
        idle <- Server.withSocket s return
        impatient <- Client.newClient [] fastStaysDead { Client.optsTimeout = 0 }
        Client.get (Cluster.setServers impatient (Right servers)) "key"
          `shouldThrow` (== ClientError Timeout)
        readIORef (Server.failed s) `shouldReturn` 0
        sendRaw idle "mn\r\n" `shouldReturn` ()

    -- A CLIENT_ERROR reply is an answer, not a server failure, so it closes
    -- no idle connection either; a SERVER_ERROR whose text names no status is
    -- a server failure, as a later test checks. The get opens the pool's first
    -- connection, and the mock holds back its reply for 300 ms. Meanwhile a
    -- second connection is opened and given back, so it is idle when the
    -- reply comes.
    it "doesn't close the idle connections when a request gets a CLIENT_ERROR reply" $
      withServerAndClientOpts (threeConnections oneAttempt)
        [DelayMS 300 (MR "CLIENT_ERROR bad\r\n"), Noop] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          failing <- async $ Client.get client "key"
          waitForRequests server 2 `shouldReturn` ["version\r\n", "mg key v f c\r\n"]
          idle <- Server.withSocket s return
          wait failing `shouldThrow` isBadCommand
          readIORef (Server.failed s) `shouldReturn` 0
          sendRaw idle "mn\r\n" `shouldReturn` ()

    -- Nor does the error that stats throws for a listed key's bytes, here an
    -- empty line after a cachedump reply's first entry: stats closes only the
    -- connection the reply came on. As above, the mock holds back the reply
    -- for 300 ms while a second connection is opened and given back.
    it "doesn't close the idle connections when a stats key's bytes hold an empty line" $
      withServerAndClientOpts (threeConnections oneAttempt)
        [DelayMS 300 (MR "ITEM k\n\ny [1 b; 0 s]\r\nEND\r\n"), Noop] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          failing <- async $ Client.stats client (Just "cachedump 1 0")
          waitForRequests server 2 `shouldReturn` ["version\r\n", "stats cachedump 1 0\r\n"]
          idle <- Server.withSocket s return
          wait failing `shouldThrow` isUnknownPkt
          readIORef (Server.failed s) `shouldReturn` 0
          sendRaw idle "mn\r\n" `shouldReturn` ()

    -- A request opens its connection, authenticates and checks the version
    -- only once it holds a slot in the pool, so the server is to blame when
    -- any of these never ends, as it is when a request never gets its reply.
    -- The extra Noop keeps the mock reading, so the last attempt times out
    -- rather than reading the end of the connection. The cap turns an
    -- attempt that has lost its time limit into a failure rather than a
    -- hang. An attempt must also open its connection and send within its
    -- 300 ms to reach that stage, and one that runs out of time first counts
    -- against the server all the same, so the requests of one of the two
    -- attempts may be missing. The mocks of the later stages report a
    -- version, which answers each connection's version check without a
    -- scripted response.
    forM_
      [ ("authentication", Auth.Auth "user" "pass", withMockServer, \c -> void (Client.get c "key"), [], ["version\r\n"])
      , ("the version check", Auth.NoAuth, withMockServer, \c -> void (Client.get c "key"), [], ["version\r\n"])
      , ("a request", Auth.NoAuth, withMockMemcached supportedVersion, \c -> void (Client.get c "key"), ["version\r\n"], ["mg key v f c\r\n"])
      , ("a batch", Auth.NoAuth, withMockMemcached supportedVersion, \c -> void (Client.getMany c ["key"]), ["version\r\n"], ["mg key v f c q O0\r\n", "mn\r\n"])
      , ("stats", Auth.NoAuth, withMockMemcached supportedVersion, \c -> void (Client.stats c Nothing), ["version\r\n"], ["stats\r\n"])
      ] $ \(stage, credentials, withMock, run, greeted, requests) ->
      it ("marks a server dead once every attempt times out in " <> stage) $
        withMock (replicate (2 * length requests + 1) Noop) $ \server -> do
          let spec = (mockServerSpec server) { ssAuth = credentials }
              attempt = greeted ++ requests
          client <- Client.newClient [spec] fastStaysDead
          timeout 5000000 (run client) `shouldThrow` (== ClientError Timeout)
          waitForRequests server (2 * length attempt)
            >>= (`shouldSatisfy` (`elem` [attempt, attempt ++ attempt]))
          run client `shouldThrow` (== ClientError NoServersReady)

    -- The delete waits for the only connection, which another thread holds,
    -- and gets it once it is waiting. Its time runs out while the mock holds
    -- back the reply, and as it holds the connection then, that counts
    -- against the server although it waited first: its only attempt marks
    -- the server dead.
    it "marks a server dead when a request that waited for its connection times out using it" $
      withServerAndClientOpts (oneConnection fastStaysDead { Client.optsServerRetries = 0 }) [Noop, Noop] $ \server client -> do
        [s] <- toList <$> Cluster.getServers client
        held <- newEmptyMVar
        release <- newEmptyMVar
        holder <- async $ Server.withSocket s $ \_ -> putMVar held () >> takeMVar release
        takeMVar held
        deleting <- async $ Client.delete client "key" Nothing
        waitUntilBlocked deleting
        putMVar release ()
        wait holder
        wait deleting `shouldThrow` (== ClientError Timeout)
        waitForRequests server 2 `shouldReturn` ["version\r\n", "md key\r\n"]
        readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- An attempt has one timeout, for the wait and the request together.
    -- Here the delete waits 500 ms for the only connection, and the mock
    -- takes 800 ms over the reply, so the delete runs out of its 1 s using
    -- the connection, and its only attempt marks the server dead. With a new
    -- 1 s once it had the connection, it would get the reply.
    it "counts the wait for the connection towards the attempt's timeout" $
      withServerAndClientOpts (oneConnection fastStaysDead { Client.optsServerRetries = 0, Client.optsTimeout = 1 })
        [DelayMS 800 (MR "HD\r\n")] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          held <- newEmptyMVar
          release <- newEmptyMVar
          holder <- async $ Server.withSocket s $ \_ -> putMVar held () >> takeMVar release
          takeMVar held
          deleting <- async $ Client.delete client "key" Nothing
          waitUntilBlocked deleting
          threadDelay 500000
          putMVar release ()
          wait holder
          wait deleting `shouldThrow` (== ClientError Timeout)
          waitForRequests server 2 `shouldReturn` ["version\r\n", "md key\r\n"]
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- A batch's first reply's timeout covers the wait for the connection too,
    -- as a single request's does. As above, the getMany waits 500 ms for the
    -- only connection, and the mock takes 800 ms over the first reply, so the
    -- getMany runs out of its 1 s using the connection, and its only attempt
    -- marks the server dead. The mock may read the batch's mn once that
    -- reply is sent.
    it "counts the wait for the connection towards the timeout of a batch's first reply" $
      withServerAndClientOpts (oneConnection fastStaysDead { Client.optsServerRetries = 0, Client.optsTimeout = 1 })
        [DelayMS 800 (MR "VA 1 c1 O0\r\na\r\n"), MR "MN\r\n"] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          held <- newEmptyMVar
          release <- newEmptyMVar
          holder <- async $ Server.withSocket s $ \_ -> putMVar held () >> takeMVar release
          takeMVar held
          getting <- async $ Client.getMany client ["one"]
          waitUntilBlocked getting
          threadDelay 500000
          putMVar release ()
          wait holder
          wait getting `shouldThrow` (== ClientError Timeout)
          take 2 <$> waitForRequests server 2 `shouldReturn` ["version\r\n", "mg one v f c q O0\r\n"]
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- In a batch, each reply has a timeout of its own, as the single
    -- requests the batch stands for would. Here the mock takes 200 ms over
    -- each of the four replies to a batch of three requests and its mn: each
    -- comes well within its 500 ms, though the batch takes 800 ms. Its only
    -- attempt must succeed, having sent the batch once.
    forM_
      [ ("getMany",
          \c -> Client.getMany c ["one", "two", "three"]
            `shouldReturn` [("one", ("a", 0, 1)), ("two", ("b", 0, 2)), ("three", ("c", 0, 3))],
          ["VA 1 c1 O0\r\na\r\n", "VA 1 c2 O1\r\nb\r\n", "VA 1 c3 O2\r\nc\r\n"],
          ["mg one v f c q O0\r\n", "mg two v f c q O1\r\n", "mg three v f c q O2\r\n"])
      , ("setMany",
          \c -> Client.setMany c [("one", "a", 0, 0), ("two", "b", 0, 0), ("three", "c", 0, 0)]
            `shouldReturn` [("one", 1), ("two", 2), ("three", 3)],
          ["HD c1 O0\r\n", "HD c2 O1\r\n", "HD c3 O2\r\n"],
          ["ms one 1 F0 T0 MS c O0\r\na\r\n", "ms two 1 F0 T0 MS c O1\r\nb\r\n", "ms three 1 F0 T0 MS c O2\r\nc\r\n"])
      , ("deleteMany",
          \c -> Client.deleteMany c ["one", "two", "three"],
          ["HD O0\r\n", "NF O1\r\n", "HD O2\r\n"],
          ["md one O0\r\n", "md two O1\r\n", "md three O2\r\n"])
      ] $ \(operation, run, replies, requests) ->
      it ("gives each reply to a " <> operation <> " batch a timeout of its own") $
        withServerAndClientOpts fastStaysDead { Client.optsServerRetries = 0, Client.optsTimeout = 0.5 }
          (map (DelayMS 200 . MR) (replies ++ ["MN\r\n"])) $ \server client -> do
            [s] <- toList <$> Cluster.getServers client
            run client
            mockRequests server `shouldReturn` "version\r\n" : requests ++ ["mn\r\n"]
            readIORef (Server.failed s) `shouldReturn` 0

    -- A reply that never comes still times out, a timeout after the reply
    -- before it was read. Here the mock answers the first request after
    -- 200 ms and never answers the second, so the only attempt runs out of
    -- time 700 ms in at the earliest, where one timeout for the whole batch
    -- ran out after 500 ms, and marks the server dead. The extra Noop keeps
    -- the mock reading, so the attempt times out rather than reading the end
    -- of the connection.
    it "times out a batch whose next reply never comes, a timeout after the reply before it" $
      withServerAndClientOpts fastStaysDead { Client.optsServerRetries = 0, Client.optsTimeout = 0.5 }
        [DelayMS 200 (MR "VA 1 c1 O0\r\na\r\n"), Noop, Noop, Noop] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          start <- getMonotonicTime
          timeout 5000000 (Client.getMany client ["one", "two"]) `shouldThrow` (== ClientError Timeout)
          end <- getMonotonicTime
          (end - start) `shouldSatisfy` (>= 0.65)
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)
          mockRequests server `shouldReturn`
            ["version\r\n", "mg one v f c q O0\r\n", "mg two v f c q O1\r\n", "mn\r\n"]

    -- A reply's timeout doesn't start again while the reply comes in
    -- pieces. Here the first reply's line comes at once, but its value comes
    -- a byte at a time, 250 ms apart, as the mock reads each of the batch's
    -- later requests: it would take 1 s, twice the reply's 500 ms.
    it "times out a batch reply that trickles in for longer than its timeout" $
      withServerAndClientOpts fastStaysDead { Client.optsServerRetries = 0, Client.optsTimeout = 0.5 }
        (MR "VA 4 c1 O0\r\n" : replicate 3 (DelayMS 250 (MR "x")) ++ [DelayMS 250 (MR "x\r\nMN\r\n")]) $
        \_ client ->
          timeout 5000000 (Client.getMany client ["one", "two", "three", "four"])
            `shouldThrow` (== ClientError Timeout)

    -- The last attempt decides whether the server is marked dead. Here the
    -- first attempt times out waiting for the connection, which another
    -- thread holds for 800 ms. The second attempt starts 1 s later, gets the
    -- connection, and the mock drops it.
    it "marks a server dead when a wait timeout is followed by a server failure" $
      withServerAndClientOpts (oneConnection fastStaysDead { Client.optsRetryDelay = 1 })
        [CloseConnection] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          held <- newEmptyMVar
          holder <- async $ Server.withSocket s $ \_ -> putMVar held () >> threadDelay 800000
          takeMVar held
          Client.delete client "key" Nothing `shouldThrow` isUnexpectedEOF
          wait holder
          mockRequests server `shouldReturn` ["version\r\n", "md key\r\n"]
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)
          Client.delete client "key" Nothing `shouldThrow` (== ClientError NoServersReady)

    -- The first attempt fails after 300 ms, as the mock drops its connection
    -- or its time runs out: a server failure either way. Another thread,
    -- queued for the connection by then, gets it and holds it until the
    -- touch has given up. The second attempt starts 300 ms later and times
    -- out waiting. A touch can be sent again; a delete would not be.
    it "doesn't mark a server dead when a server failure is followed by a wait timeout" $
      withServerAndClientOpts (oneConnection fastStaysDead { Client.optsRetryDelay = 0.3 })
        [DelayMS 300 CloseConnection, MR "HD\r\n"] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          touching <- async $ Client.touch client "key" 0
          waitForRequests server 2 `shouldReturn` ["version\r\n", "mg key T0 c\r\n"]
          held <- newEmptyMVar
          done <- newEmptyMVar
          holder <- async $ Server.withSocket s $ \_ -> putMVar held () >> timeout 3000000 (takeMVar done)
          takeMVar held
          wait touching `shouldThrow` (== ClientError Timeout)
          putMVar done ()
          _ <- wait holder
          readIORef (Server.failed s) `shouldReturn` 0
          Client.touch client "key" 0 `shouldReturn` Just 0
          -- The holder opened the second connection.
          mockRequests server `shouldReturn` ["version\r\n", "mg key T0 c\r\n", "version\r\n", "mg key T0 c\r\n"]

    -- The pool holds one connection and the mock takes 90 ms over each
    -- reply, so only about six of 8 touches sent at once get theirs within
    -- the 600 ms timeout. The rest run out of time, the first of them using
    -- the connection and any others waiting for it, and are retried. Their
    -- retries need about 300 ms of their 600, so every touch succeeds and
    -- the server isn't marked dead. A touch can be sent again; a delete
    -- would not be.
    it "doesn't mark a server dead when retries clear a burst queued for its only connection" $
      withServerAndClientOpts (oneConnection fastStaysDead { Client.optsTimeout = 0.6 })
        (repeat (DelayMS 90 (MR "HD\r\n"))) $ \_ client -> do
          results <- mapConcurrently
            (\i -> try @MemcacheError (Client.touch client (C.pack (show i)) 0)) [1 .. 8 :: Int]
          results `shouldBe` replicate 8 (Right (Just 0))
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) `shouldReturn` 0
          Client.touch client "next" 0 `shouldReturn` Just 0

    -- With resource-pool 0.3.0.0 to 0.5.0.0, a connection that failed while
    -- the pool opened it left a request queued for the pool blocked until
    -- its own time ran out. Here the mock drops the first connection 300 ms
    -- into authentication, and the get queued behind it must then open its
    -- own connection.
    it "doesn't leave a request queued for the only connection blocked when opening it fails" $
      withMockServer
        ([DelayMS 300 CloseConnection] ++ authExchange ++ [supported, MR "VA 3 f0 c1\r\nfoo\r\n"]) $ \server -> do
          let spec = (mockServerSpec server) { ssAuth = Auth.Auth "user" "pass" }
          client <- Client.newClient [spec]
            (oneConnection Client.def { Client.optsServerRetries = 0, Client.optsTimeout = 3 })
          first <- async $ Client.get client "key"
          waitForRequests server 1 `shouldReturn` ["version\r\n"]
          second <- async $ Client.get client "key"
          waitUntilBlocked second
          wait first `shouldThrow` isUnexpectedEOF
          wait second `shouldReturn` Just ("foo", 0, 1)

    -- The same goes for opening a connection that is interrupted, as it is
    -- when the request's time runs out. Here the mock never answers
    -- authentication on the first connection, and the get opening it is
    -- cancelled once the second get is queued behind it. The cap turns a
    -- connect that can't be interrupted into a failure rather than a hang.
    it "doesn't leave a request queued for the only connection blocked when opening it is interrupted" $
      withMockServer
        ([Noop] ++ authExchange ++ [supported, MR "VA 3 f0 c1\r\nfoo\r\n"]) $ \server -> do
          let spec = (mockServerSpec server) { ssAuth = Auth.Auth "user" "pass" }
          client <- Client.newClient [spec]
            (oneConnection Client.def { Client.optsServerRetries = 0, Client.optsTimeout = 3 })
          first <- async $ Client.get client "key"
          waitForRequests server 1 `shouldReturn` ["version\r\n"]
          second <- async $ Client.get client "key"
          waitUntilBlocked second
          timeout 5000000 (cancel first) `shouldReturn` Just ()
          wait second `shouldReturn` Just ("foo", 0, 1)

    -- With two connections, a request queued behind one that failed to open
    -- stayed blocked even once the other was back in the pool, idle. Here
    -- another thread holds the first connection while the mock drops the
    -- second 300 ms into authentication, and the thread then gives the first
    -- connection back. The get queued behind them must get a connection
    -- rather than run out of time: a new one, or with resource-pool 0.2.3.2
    -- possibly the one given back. It must queue within those 300 ms, as the
    -- drop fails the only attempt of the get opening the second connection
    -- and so marks the server dead. This mock serves both connections at the
    -- same time, as the first stays open throughout.
    it "doesn't leave a request queued for two connections blocked when opening one fails" $
      withConcurrentMockServer
        [ authExchange ++ [supported, MR "VA 3 f0 c1\r\nfoo\r\n"]
        , [DelayMS 300 CloseConnection]
        , authExchange ++ [supported, MR "VA 3 f0 c1\r\nfoo\r\n"] ] $ \server -> do
          let spec = (mockServerSpec server) { ssAuth = Auth.Auth "user" "pass" }
          client <- Client.newClient [spec] Client.def
            { Client.optsServerRetries = 0, Client.optsTimeout = 3
            , Client.optsServerOptions = Client.defaultServerOptions { Client.soNumResources = 2 } }
          [s] <- toList <$> Cluster.getServers client
          held <- newEmptyMVar
          release <- newEmptyMVar
          holder <- async $ Server.withSocket s $ \_ -> putMVar held () >> takeMVar release
          takeMVar held
          first <- async $ Client.get client "key"
          waitForRequests server 4 `shouldReturn` authRequests ++ ["version\r\n", "version\r\n"]
          second <- async $ Client.get client "key"
          waitUntilBlocked second
          wait first `shouldThrow` isUnexpectedEOF
          putMVar release ()
          wait holder
          wait second `shouldReturn` Just ("foo", 0, 1)

    -- Rejected credentials are an answer, not a server failure. Here the mock
    -- rejects them on the first connection 300 ms into authentication, and
    -- the get queued behind it must get the same answer on a connection of
    -- its own rather than run out of time. Neither answer marks the server
    -- dead.
    it "reports rejected credentials to a request queued for the only connection" $
      withMockServer
        [ DelayMS 300 (MR "CLIENT_ERROR unauthenticated\r\n"), MR "CLIENT_ERROR authentication failure\r\n"
        , MR "CLIENT_ERROR unauthenticated\r\n", MR "CLIENT_ERROR authentication failure\r\n" ] $ \server -> do
          let spec = (mockServerSpec server) { ssAuth = Auth.Auth "user" "pass" }
          client <- Client.newClient [spec]
            (oneConnection Client.def { Client.optsServerRetries = 0, Client.optsTimeout = 3 })
          first <- async $ Client.get client "key"
          waitForRequests server 1 `shouldReturn` ["version\r\n"]
          second <- async $ Client.get client "key"
          waitUntilBlocked second
          wait first `shouldThrow` (== OpError TextAuthFail)
          wait second `shouldThrow` (== OpError TextAuthFail)
          mockRequests server `shouldReturn`
            [ "version\r\n", "set auth 0 0 9\r\nuser pass\r\n"
            , "version\r\n", "set auth 0 0 9\r\nuser pass\r\n" ]
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) `shouldReturn` 0

    -- A request that mustn't be sent twice isn't sent again once the server
    -- may have it: neither after its reply runs out of time, nor after the
    -- server drops its connection, nor after a SERVER_ERROR reply whose text
    -- names no status, which is a server failure too. The mock would answer a
    -- retry on a new connection. The operation throws the failure, with its
    -- retry unused, and the server is marked dead, as when the last attempt
    -- fails. A retry would have been sent before the operation returned, after
    -- its new connection's version check.
    forM_ sentOnce $ \(name, reply, run) -> do
      it ("doesn't send " <> name <> " again after its reply times out") $
        withServerAndClientOpts fastStaysDead [Noop, MR reply] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          run client `shouldThrow` (== ClientError Timeout)
          map (== "version\r\n") <$> mockRequests server `shouldReturn` [True, False]
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

      it ("doesn't send " <> name <> " again after the server drops its connection") $
        withServerAndClientOpts fastStaysDead [CloseConnection, MR reply] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          run client `shouldThrow` isUnexpectedEOF
          map (== "version\r\n") <$> mockRequests server `shouldReturn` [True, False]
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

      it ("doesn't send " <> name <> " again after a server error") $
        withServerAndClientOpts fastStaysDead [MR "SERVER_ERROR backend failure\r\n", MR reply] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          run client `shouldThrow` (== ProtocolError (E.ServerError "backend failure"))
          map (== "version\r\n") <$> mockRequests server `shouldReturn` [True, False]
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- Sent again, an append with a version that the first one carried out
    -- would find the version changed, and return Nothing as if it hadn't
    -- matched. Sent once, it throws the failure instead.
    it "doesn't report an append with a version that may have been carried out as a mismatch" $
      withServerAndClientOpts fastStaysDead [Noop, MR "EX c0\r\n"] $ \server client -> do
        Client.append client "key" "v" (Just 9) `shouldThrow` (== ClientError Timeout)
        mockRequests server `shouldReturn` ["version\r\n", "ms key 1 MA C9 c\r\nv\r\n"]

    -- A reply that can't be read, such as one whose value length is
    -- malformed, is a failure after sending too, so the request isn't sent
    -- again either. A get with such a reply is.
    forM_ [("an increment", Client.increment), ("a decrement", Client.decrement)] $ \(name, arith) ->
      it ("doesn't send " <> name <> " again after a reply with a malformed value length") $
        withServerAndClientOpts fastStaysDead [MR "VA (1) c5\r\n6\r\n", MR "VA 1 c5\r\n6\r\n"] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          arith client "key" 1 (Just (0, 0)) Nothing `shouldThrow` isBadLength
          map (== "version\r\n") <$> mockRequests server `shouldReturn` [True, False]
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- A request counts as sent from when its writing starts, as the server
    -- may have all of it before the write returns. Here a timeout lands while
    -- the request is being written: the listener takes connections and
    -- answers their version check, but never reads from them again, so a
    -- request far larger than the socket buffers can't all be written. A
    -- retry would open a second connection.
    it "doesn't send an append again that times out while it is being written" $
      bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \listener -> do
        N.bind listener loopbackAddress
        N.listen listener 10
        port <- N.socketPort listener
        accepted <- newIORef []
        let takeAll = forever $ do
              (connection, _) <- N.accept listener
              atomicModifyIORef' accepted (\earlier -> (connection : earlier, ()))
              answerVersion connection
            -- Read the version request, one byte at a time so as to read
            -- nothing past it, and report a version the client accepts.
            answerVersion connection = do
              let readLine = do
                    byte <- N.recv connection 1
                    unless (byte == "\n" || B.null byte) readLine
              readLine
              N.sendAll connection ("VERSION " <> supportedVersion <> "\r\n")
        bracket (forkIO takeAll) killThread $ \_ -> flip finally (readIORef accepted >>= mapM_ N.close) $ do
          client <- Client.newClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth] fastStaysDead
          Client.append client "key" (C.replicate (32 * 1024 * 1024) 'x') Nothing
            `shouldThrow` (== ClientError Timeout)
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)
          length <$> readIORef accepted `shouldReturn` 1

    -- Every other request is sent again on a new connection, and the server
    -- isn't marked dead. The mock gets each connection's version check and
    -- the request on it.
    forM_ sentAgain $ \(name, reply, run) ->
      it ("sends " <> name <> " again after the server drops its connection") $
        withServerAndClientOpts fastStaysDead [CloseConnection, MR reply] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          run client
          length <$> mockRequests server `shouldReturn` 4
          readIORef (Server.failed s) `shouldReturn` 0

    -- A failure before any of the request is sent is retried for every
    -- request, and the retry's success leaves the server alive.
    forM_ [("a get", getOnce), ("an increment", incrementOnce)] $ \(name, (run, reply)) -> do
      -- Nothing listens at first, so the first attempt's connection is
      -- refused at once. The mock listens long before the retry, 500 ms
      -- later. Started later, the first attempt would reach the mock and
      -- succeed, so a slow run can only weaken the test, not fail it.
      it ("retries " <> name <> " whose connection was refused") $
        withBoundSocketReuseAddr loopbackAddress $ \port -> do
          let spec = ServerSpec "127.0.0.1" (show port) Auth.NoAuth
          client <- Client.newClient [spec] fastStaysDead { Client.optsRetryDelay = 0.5 }
          running <- async $ run client
          threadDelay 100000
          withMockMemcachedAt supportedVersion (atPort port loopbackAddress) [MR reply] $ \server -> do
            wait running
            map (== "version\r\n") <$> mockRequests server `shouldReturn` [True, False]
            [s] <- toList <$> Cluster.getServers client
            readIORef (Server.failed s) `shouldReturn` 0

      -- Another thread holds the only connection for 450 ms, so the first
      -- attempt runs out of its 300 ms waiting for it, and the retry, 10 ms
      -- later, gets it.
      it ("retries " <> name <> " that ran out of time waiting for its connection") $
        withServerAndClientOpts (oneConnection fastStaysDead) [MR reply] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          held <- newEmptyMVar
          holder <- async $ Server.withSocket s $ \_ -> putMVar held () >> threadDelay 450000
          takeMVar held
          run client
          wait holder
          map (== "version\r\n") <$> mockRequests server `shouldReturn` [True, False]
          readIORef (Server.failed s) `shouldReturn` 0

      -- The mock drops the first connection during authentication, before
      -- the request is sent. The second authenticates, and then checks the
      -- version.
      it ("retries " <> name <> " whose connection failed while authenticating") $
        withMockServer
          [ CloseConnection, MR "CLIENT_ERROR unauthenticated\r\n", MR "STORED\r\n", supported, MR reply ] $ \server -> do
            let spec = (mockServerSpec server) { ssAuth = Auth.Auth "user" "pass" }
            client <- Client.newClient [spec] fastStaysDead
            run client
            requests <- mockRequests server
            take 4 requests `shouldBe`
              ["version\r\n", "version\r\n", "set auth 0 0 9\r\nuser pass\r\n", "version\r\n"]
            length requests `shouldBe` 5
            [s] <- toList <$> Cluster.getServers client
            readIORef (Server.failed s) `shouldReturn` 0

      -- The mock drops the first connection during its version check, which
      -- is also before the request is sent.
      it ("retries " <> name <> " whose connection failed while checking the version") $
        withMockServer [CloseConnection, supported, MR reply] $ \server -> do
          client <- Client.newClient [mockServerSpec server] fastStaysDead
          run client
          map (== "version\r\n") <$> mockRequests server `shouldReturn` [True, True, False]
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) `shouldReturn` 0

    -- Before sending a request that mustn't be sent twice, the connection is
    -- checked. One that the server has closed or reset, as a restart or
    -- memcached's idle_timeout leaves them, is closed instead, and that
    -- failure, before sending, is retried: the request is sent once, on a new
    -- connection, and the server isn't marked dead. Sent on the old one, it
    -- would fail after it may have reached the server. leaveThreeClosed reads
    -- each connection, and a read that reports a reset leaves the connection
    -- reading as closed, so here the check finds all three closed. The test
    -- after this one leaves a reset that nothing has read.
    forM_
      [ ("closed the idle ones", \s -> leaveThreeClosed s "mn\r\n" isUnexpectedEOF)
      , ("reset the idle ones and the client has read the resets"
        , \s -> leaveThreeClosed s "mn\r\nmn\r\n" anyIOException)
      ] $ \(ended, leaveThree) ->
      it ("sends an increment once, on a new connection, when the server has " <> ended) $
        withServerAndClientOpts (threeConnections fast)
          [CloseConnection, CloseConnection, CloseConnection, MR "VA 1 c5\r\n6\r\n"] $ \server client -> do
            [s] <- toList <$> Cluster.getServers client
            leaveThree s
            Client.increment client "key" 1 (Just (0, 0)) Nothing `shouldReturn` Just (6, 5)
            readIORef (Server.failed s) `shouldReturn` 0
            mockRequests server `shouldReturn`
              replicate 3 "version\r\n" ++ replicate 3 "mn\r\n" ++ ["version\r\n", "ma key D1 MI v c N0 J0\r\n"]

    -- Here the mock answers an mn on the connection and then resets it, as a
    -- firewall or a load balancer may reset an idle connection, and the
    -- connection goes back to the pool with the reset unread. Sent on it, the
    -- increment would fail once it counts as sent, so it would be thrown and
    -- the server marked dead. The increment must start only once the mock has
    -- reset the connection, or it could be sent before the reset.
    it "sends an increment once, on a new connection, when an unread reset is waiting on the idle one" $ do
      reset <- newEmptyMVar
      withServerAndClientOpts fast [ReplyThenReset "MN\r\n" reset, MR "VA 1 c5\r\n6\r\n"] $ \server client -> do
        [s] <- toList <$> Cluster.getServers client
        Server.withSocket s $ \c -> sendRaw c "mn\r\n" >> void (recvResponse c)
        timeout 5000000 (takeMVar reset) `shouldReturn` Just ()
        Client.increment client "key" 1 (Just (0, 0)) Nothing `shouldReturn` Just (6, 5)
        readIORef (Server.failed s) `shouldReturn` 0
        mockRequests server `shouldReturn`
          ["version\r\n", "mn\r\n", "version\r\n", "ma key D1 MI v c N0 J0\r\n"]

    -- Bytes waiting on an idle connection would be read as the reply to the
    -- next request, so that connection is closed too, before the request is
    -- sent. Here a request is sent on the connection and given back without
    -- its reply being read. The mock answers the increment on a new one,
    -- whose version check leaves nothing waiting.
    it "sends an increment once, on a new connection, when a reply is waiting on the idle one" $
      withServerAndClientOpts fast [MR "MN\r\n", MR "VA 1 c5\r\n6\r\n"] $ \server client -> do
        [s] <- toList <$> Cluster.getServers client
        Server.withSocket s (`sendRaw` "mn\r\n")
        waitForRequests server 2 `shouldReturn` ["version\r\n", "mn\r\n"]
        -- The mock sends MN once it has recorded the request.
        threadDelay 100000
        Client.increment client "key" 1 (Just (0, 0)) Nothing `shouldReturn` Just (6, 5)
        readIORef (Server.failed s) `shouldReturn` 0
        mockRequests server `shouldReturn`
          ["version\r\n", "mn\r\n", "version\r\n", "ma key D1 MI v c N0 J0\r\n"]

    -- Bytes can also wait in the connection's own buffer, where the socket
    -- doesn't show them: an earlier read took them with the reply before
    -- them. Here the mock answers one mn with two MNs, which the client reads
    -- at once, and takes one as the reply. The mock sees the connection
    -- closed before the increment reaches it, on a new one.
    it "sends an increment once, on a new connection, when a reply is waiting in the idle one's buffer" $
      withServerAndClientOpts fast [MR "MN\r\nMN\r\n", MR "VA 1 c5\r\n6\r\n"] $ \server client -> do
        [s] <- toList <$> Cluster.getServers client
        Server.withSocket s $ \c -> sendRaw c "mn\r\n" >> void (recvResponse c)
        Client.increment client "key" 1 (Just (0, 0)) Nothing `shouldReturn` Just (6, 5)
        readIORef (Server.failed s) `shouldReturn` 0
        mockClosed server `shouldReturn` 1
        mockRequests server `shouldReturn`
          ["version\r\n", "mn\r\n", "version\r\n", "ma key D1 MI v c N0 J0\r\n"]

    -- A failure after sending that ends the operation still closes the
    -- server's idle connections, as any server failure does. The increment
    -- opens the pool's first connection, and the mock drops it 300 ms after
    -- its request. Meanwhile a second connection is opened and given back.
    it "closes the idle connections when a request sent once fails" $
      withServerAndClientOpts (threeConnections dropping)
        [DelayMS 300 CloseConnection, Noop] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          failing <- async $ Client.increment client "key" 1 (Just (0, 0)) Nothing
          waitForRequests server 2 `shouldReturn` ["version\r\n", "ma key D1 MI v c N0 J0\r\n"]
          idle <- Server.withSocket s return
          wait failing `shouldThrow` isUnexpectedEOF
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)
          sendRaw idle "mn\r\n" `shouldThrow` anyIOException

    -- So does a SERVER_ERROR reply whose text names no status, as memcached's
    -- proxy sends when a backend fails, although the server answered. Here
    -- the mock sends it 300 ms after the increment's request, while a second
    -- connection is idle. The increment has a retry left, and doesn't use it.
    it "closes the idle connections and marks the server dead when a request sent once gets a server error" $
      withServerAndClientOpts (threeConnections dropping)
        [DelayMS 300 (MR "SERVER_ERROR backend failure\r\n"), Noop] $ \server client -> do
          [s] <- toList <$> Cluster.getServers client
          failing <- async $ Client.increment client "key" 1 (Just (0, 0)) Nothing
          waitForRequests server 2 `shouldReturn` ["version\r\n", "ma key D1 MI v c N0 J0\r\n"]
          idle <- Server.withSocket s return
          wait failing `shouldThrow` (== ProtocolError (E.ServerError "backend failure"))
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)
          sendRaw idle "mn\r\n" `shouldThrow` anyIOException
          -- The second version request is the idle connection's.
          mockRequests server `shouldReturn`
            ["version\r\n", "ma key D1 MI v c N0 J0\r\n", "version\r\n"]

  -- The mock answers each connection's version check at once, but serves
  -- the rest of its responses one connection at a time, so it only answers a
  -- second client's request once the first client's connection has closed.
  describe "closing connections" $ do
    it "quit closes the client's connections without sending anything" $
      withServerAndClient [MR "VA 3 f2 c7\r\nfoo\r\n", MR "VA 3 f2 c7\r\nbar\r\n"] $ \server client -> do
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        Client.quit client
        getFromNewClient server `shouldReturn` Just ("bar", 2, 7)
        mockRequests server `shouldReturn`
          ["version\r\n", "mg key v f c\r\n", "version\r\n", "mg key v f c\r\n"]

    it "quit closes connections to a server marked dead" $
      withServerAndClient [MR "VA 3 f2 c7\r\nfoo\r\n", MR "VA 3 f2 c7\r\nbar\r\n"] $ \server client -> do
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        -- A failure time in the future keeps the server marked dead.
        Cluster.getServers client >>= mapM_ (\s -> writeIORef (Server.failed s) 1e10)
        Client.get client "key" `shouldThrow` (== ClientError NoServersReady)
        Client.quit client
        getFromNewClient server `shouldReturn` Just ("bar", 2, 7)

    it "quit sends nothing to a server it has no connection to" $
      withServerAndClient [MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server client -> do
        Client.quit client
        getFromNewClient server `shouldReturn` Just ("foo", 2, 7)
        mockRequests server `shouldReturn` ["version\r\n", "mg key v f c\r\n"]

    it "quit closes a connection in use once its request finishes" $
      withServerAndClient [DelayMS 300 (MR "VA 3 f2 c7\r\nfoo\r\n"), MR "VA 3 f2 c7\r\nbar\r\n"] $ \server client -> do
        inFlight <- async $ Client.get client "key"
        waitForRequests server 2 `shouldReturn` ["version\r\n", "mg key v f c\r\n"]
        Client.quit client
        -- The operation isn't interrupted: it gets its reply.
        wait inFlight `shouldReturn` Just ("foo", 2, 7)
        -- The connection was closed rather than returned to the pool, so the
        -- mock, which serves one connection at a time, can answer a new client.
        getFromNewClient server `shouldReturn` Just ("bar", 2, 7)

    it "closeAll closes a connection in use instead of handing it to a waiting thread" $
      withMockMemcached supportedVersion [Noop, Noop] $ \server -> do
        s <- Server.newServerDefault (Client.optsServerOptions (oneConnection Client.def)) (mockServerSpec server)
        held <- newEmptyMVar
        release <- newEmptyMVar
        first <- async $ Server.withSocket s $ \c -> putMVar held c >> takeMVar release
        c1 <- takeMVar held
        Server.closeAll s
        -- The pool holds one connection, so this waits for the first one.
        second <- async $ Server.withSocket s return
        waitUntilBlocked second
        putMVar release ()
        wait first
        c2 <- wait second
        -- The connection in use was closed, not handed to the waiting thread.
        sendRaw c1 "x\r\n" `shouldThrow` anyException
        sendRaw c2 "x\r\n" `shouldReturn` ()

    -- The mock answers the first request of authentication after 500 ms, so
    -- closeAll runs while the connection is being opened. The function
    -- returns the requests the mock had received when it ran: each
    -- connection authenticated and then checked the version.
    it "closeAll closes a connection being opened instead of handing it to the function" $
      withMockServer
        [ DelayMS 500 (MR "CLIENT_ERROR unauthenticated\r\n"), MR "STORED\r\n", supported
        , MR "CLIENT_ERROR unauthenticated\r\n", MR "STORED\r\n", supported ] $ \server -> do
          let spec = (mockServerSpec server) { ssAuth = Auth.Auth "user" "pass" }
          s <- Server.newServerDefault Server.defaultServerOptions spec
          opening <- async $ Server.withSocket s $ \_ -> mockRequests server
          waitForRequests server 1 `shouldReturn` ["version\r\n"]
          Server.closeAll s
          -- It ran on a second connection, opened after closeAll. The mock
          -- serves one connection at a time, so it answers the second only
          -- once the first is closed.
          timeout 2000000 (wait opening) `shouldReturn` Just
            (authRequests ++ ["version\r\n"] ++ authRequests ++ ["version\r\n"])

    -- The caller cancels the get while it waits for its reply, which the
    -- mock sends later on the same connection. So that connection must be
    -- closed, or the next get would read that reply.
    it "closes a connection whose request the caller interrupts" $
      withServerAndClient [DelayMS 300 (MR "VA 3 f9 c9\r\nold\r\n"), MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server client -> do
        interrupted <- async $ Client.get client "key"
        waitForRequests server 2 `shouldReturn` ["version\r\n", "mg key v f c\r\n"]
        cancel interrupted
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

    -- soKeepAlive is in seconds: the pool closes a connection once it has
    -- been idle that long, up to a second later.
    it "closes a connection that has been idle for soKeepAlive" $
      withSilentListener $ \port idleClosed firstClosed -> do
        let opts = Client.def
              { Client.optsServerOptions = Client.defaultServerOptions { Client.soKeepAlive = 0.5 } }
        client <- Client.newClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth] opts
        [s] <- toList <$> Cluster.getServers client
        start <- getMonotonicTime
        Server.withSocket s (const (return ()))
        timeout 5000000 (takeMVar firstClosed) `shouldReturn` Just ()
        end <- getMonotonicTime
        (end - start) `shouldSatisfy` (>= 0.5)
        idleClosed `shouldReturn` 1
        keepReachable client

    -- A failed attempt closes the server's idle connections. A cancel that
    -- arrives meanwhile must end the operation, not be lost so that it
    -- retries, and must not leave any of them open. Here a listener takes
    -- connections and answers their version check, but nothing else, 500 of
    -- them are idle in the pool, and the get is cancelled as soon as the
    -- first idle one is closed. Without the mask in 'Server.close', this fails
    -- with resource-pool 0.2, which closes them unmasked, and with 0.3, which
    -- has a stripe for each capability and lets an exception in between two of
    -- them. It fails reliably only on more than one capability, which the
    -- suite's +RTS -N gives on a multi-core machine. On one, the get's thread
    -- nearly always keeps the capability until it has closed them all, so the
    -- cancel lands only then, whatever the version. On several, it still lands
    -- that late now and then, so the test runs three times.
    it "lets the caller interrupt a failed request while it closes the idle connections" $
      withOpenFiles 1100 $ replicateM_ 3 $ withSilentListener $ \port idleClosed firstClosed -> do
        let idle = 500
            opts = Client.def
              { Client.optsTimeout = 0.2
              , Client.optsRetryDelay = 3
              , Client.optsServerOptions = Client.defaultServerOptions { Client.soNumResources = idle + 1 } }
        client <- Client.newClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth] opts
        [s] <- toList <$> Cluster.getServers client
        fillPool s (idle + 1)
        running <- async $ Client.get client "key"
        timeout 5000000 (takeMVar firstClosed) `shouldReturn` Just ()
        start <- getMonotonicTime
        cancel running
        end <- getMonotonicTime
        -- A lost cancel would let the get retry, 3 s later.
        (end - start) `shouldSatisfy` (< 1)
        wait running `shouldThrow` (== AsyncCancelled)
        -- Each close reaches the listener within moments, whereas a
        -- connection left open would be closed only by a later garbage
        -- collection.
        timeout 1000000 (waitFor idle idleClosed) `shouldReturn` Just idle
        keepReachable client

    -- closeAll closes the idle connections the same way, and a cancel that
    -- arrives meanwhile mustn't be lost or leave any of them open either.
    -- The thread waits after closeAll, so that a cancel that lands once
    -- closeAll has returned still ends it at once, as one that closeAll lost
    -- wouldn't. Without the mask in 'Server.closeAll', this fails with
    -- resource-pool 0.2 and 0.3, but, like the get's test, reliably only on
    -- more than one capability.
    it "lets the caller interrupt closeAll while it closes the idle connections" $
      withOpenFiles 1100 $ replicateM_ 3 $ withSilentListener $ \port idleClosed firstClosed -> do
        let idle = 500
            opts = Client.def
              { Client.optsServerOptions = Client.defaultServerOptions { Client.soNumResources = idle } }
        client <- Client.newClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth] opts
        [s] <- toList <$> Cluster.getServers client
        fillPool s idle
        running <- async $ Server.closeAll s >> threadDelay 3000000
        timeout 5000000 (takeMVar firstClosed) `shouldReturn` Just ()
        start <- getMonotonicTime
        cancel running
        end <- getMonotonicTime
        (end - start) `shouldSatisfy` (< 1)
        wait running `shouldThrow` (== AsyncCancelled)
        timeout 1000000 (waitFor idle idleClosed) `shouldReturn` Just idle
        keepReachable client

    -- quit closes each server's idle connections in turn, and a cancel that
    -- arrives meanwhile must wait until every server's are closed. Here 450
    -- connections to one listener and 50 to another are idle, and quit is
    -- cancelled as soon as the first one to the first server is closed: most
    -- are to that one, so that the cancel lands while quit closes those. As
    -- in closeAll's test, the thread waits after quit. Without the mask in
    -- 'Client.quit', the cancel ended quit before it got to the second
    -- server, with any resource-pool version. Like the get's test, this one
    -- catches that reliably only on more than one capability.
    it "lets the caller interrupt quit while it closes every server's idle connections" $
      withOpenFiles 1100 $ replicateM_ 3 $
        withSilentListener $ \port1 idleClosed1 firstClosed ->
        withSilentListener $ \port2 idleClosed2 _ -> do
          let spec port = ServerSpec "127.0.0.1" (show port) Auth.NoAuth
              opts = Client.def
                { Client.optsServerOptions = Client.defaultServerOptions { Client.soNumResources = 450 } }
          client <- Client.newClient [spec port1, spec port2] opts
          [s1, s2] <- toList <$> Cluster.getServers client
          fillPool s1 450
          fillPool s2 50
          running <- async $ Client.quit client >> threadDelay 3000000
          timeout 5000000 (takeMVar firstClosed) `shouldReturn` Just ()
          start <- getMonotonicTime
          cancel running
          end <- getMonotonicTime
          (end - start) `shouldSatisfy` (< 1)
          wait running `shouldThrow` (== AsyncCancelled)
          timeout 1000000 (waitFor (450, 50) ((,) <$> idleClosed1 <*> idleClosed2))
            `shouldReturn` Just (450, 50)
          keepReachable client

    it "withClient returns the action's result and closes the connection" $
      withMockMemcached supportedVersion [MR "VA 3 f2 c7\r\nfoo\r\n", MR "VA 3 f2 c7\r\nbar\r\n"] $ \server -> do
        (client, result) <- Client.withClient [mockServerSpec server] Client.def $ \client ->
          (,) client <$> Client.get client "key"
        result `shouldBe` Just ("foo", 2, 7)
        getFromNewClient server `shouldReturn` Just ("bar", 2, 7)
        keepReachable client

    it "withClient rethrows the action's exception and closes the connection" $
      withMockMemcached supportedVersion [MR "VA 3 f2 c7\r\nfoo\r\n", MR "VA 3 f2 c7\r\nbar\r\n"] $ \server -> do
        saved <- newEmptyMVar
        Client.withClient [mockServerSpec server] Client.def (\client -> do
          putMVar saved client
          Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
          ioError (userError "boom"))
          `shouldThrow` (== userError "boom")
        getFromNewClient server `shouldReturn` Just ("bar", 2, 7)
        takeMVar saved >>= keepReachable

    it "withClient returns normally when every server has been marked dead" $
      withMockMemcached supportedVersion [CloseConnection, CloseConnection] $ \server ->
        Client.withClient [mockServerSpec server] fastFailover (\client ->
          Client.get client "key" `shouldThrow` isUnexpectedEOF)
          `shouldReturn` ()

  describe "authenticate" $ do
    it "accepts credentials once the server confirms auth-file mode" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
        connection <- newConnection left
        _ <- forkIO $ N.sendAll right "CLIENT_ERROR unauthenticated\r\nSTORED\r\n"
        Auth.authenticate connection (Auth.Auth "user" "pass") `shouldReturn` ()
        recvExactly right (B.length expectedAuthRequests) `shouldReturn` expectedAuthRequests

    it "reports rejected credentials" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
        connection <- newConnection left
        _ <- forkIO $ N.sendAll right "CLIENT_ERROR unauthenticated\r\nCLIENT_ERROR authentication failure\r\n"
        Auth.authenticate connection (Auth.Auth "user" "pass") `shouldThrow` (== OpError TextAuthFail)

    it "refuses to send credentials when the server is not auth-gated" $
      bracket
      (N.socketPair N.AF_UNIX N.Stream 0)
      (\(left, right) -> N.close left >> N.close right) $ \(left, right) -> do
        connection <- newConnection left
        _ <- forkIO $ N.sendAll right "VERSION 1.6\r\n"
        Auth.authenticate connection (Auth.Auth "user" "pass") `shouldThrow` isInvalidAuthentication

    -- Only VERSION shows that the server isn't in auth-file mode. memcached
    -- at its connection limit answers the probe with its ERROR line, and that
    -- must stay a server failure. An error reply throws as it would for any
    -- request, and any other reply, even with a code that responseStatus
    -- doesn't know, throws UnknownOp quoting it, as in the version check.
    -- None sends the credentials.
    forM_
      [ ("ERROR Too many open connections", ProtocolError (E.ServerError "Too many open connections"))
      , ("ERROR", ProtocolError (UnknownOp "ERROR"))
      , ("SERVER_ERROR backend failure", ProtocolError (E.ServerError "backend failure"))
      , ("HD", ProtocolError (UnknownOp "Expected VERSION or CLIENT_ERROR, got: \"HD\""))
      , ("XX 1", ProtocolError (UnknownOp "Expected VERSION or CLIENT_ERROR, got: \"XX 1\"")) ] $
      \(reply, err) ->
        it ("throws for the probe's reply " <> show reply <> ", without sending the credentials") $
          bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, right) -> do
            connection <- newConnection left
            _ <- forkIO $ N.sendAll right (reply <> "\r\n")
            Auth.authenticate connection (Auth.Auth "user" "pass") `shouldThrow` (== err)
            N.shutdown left N.ShutdownSend
            recvExactly right 1024 `shouldReturn` "version\r\n"

    it "rejects credentials containing delimiters before contacting the server" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, _) -> do
        connection <- newConnection left
        Auth.authenticate connection (Auth.Auth "us er" "pass") `shouldThrow` isInvalidAuthentication

    it "does nothing without credentials" $
      bracket (N.socketPair N.AF_UNIX N.Stream 0) closePair $ \(left, _) -> do
        connection <- newConnection left
        Auth.authenticate connection Auth.NoAuth `shouldReturn` ()

    it "validates credential delimiters" $ do
      validateCredentials "user" "pass" `shouldBe` Right ()
      -- memcached's auth file splits each line at its first ':'.
      validateCredentials "user" "pa:ss" `shouldBe` Right ()
      -- memcached splits the credentials it is sent at spaces only, and its
      -- auth file ends a password only at CR, LF or NUL, so a tab is part of
      -- either.
      validateCredentials "us\ter" "pass" `shouldBe` Right ()
      validateCredentials "user" "pa\tss" `shouldBe` Right ()
      mapM_ (\c -> validateCredentials ("us" <> c <> "er") "pass" `shouldSatisfy` isLeft)
        [" ", "\r", "\n", "\0", ":"]
      mapM_ (\c -> validateCredentials "user" ("pa" <> c <> "ss") `shouldSatisfy` isLeft)
        [" ", "\r", "\n", "\0"]

    it "authenticates each new client connection" $
      withMockServer (authExchange ++ [supported, MR "VA 3 f2 c7\r\nfoo\r\n"]) $ \server -> do
        client <- Client.newClient [withCredentials server] Client.def
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        mockRequests server `shouldReturn` authRequests ++ ["version\r\n", "mg key v f c\r\n"]

    -- memcached reports success with STORED alone. Kept, the connection
    -- would answer the get with the stale reply scripted after HD.
    it "does not use a connection whose authentication got another reply" $
      withMockServer
        [ MR "CLIENT_ERROR unauthenticated\r\n", MR "HD\r\nVA 3 f9 c9\r\nold\r\n"
        , MR "CLIENT_ERROR unauthenticated\r\n", MR "STORED\r\n", supported, MR "VA 3 f2 c7\r\nfoo\r\n" ] $ \server -> do
        let spec = (mockServerSpec server) { ssAuth = Auth.Auth "user" "pass" }
        client <- Client.newClient [spec] oneAttempt
        Client.get client "key"
          `shouldThrow` (== ProtocolError (UnexpectedResponse "Expected AUTH, got: \"HD\""))
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        mockRequests server `shouldReturn`
          authRequests ++ authRequests ++ ["version\r\n", "mg key v f c\r\n"]

    -- memcached at its connection limit answers every new connection with
    -- its ERROR line, and closes it, so with credentials the probe gets the
    -- line. That is a server failure, not a server outside auth-file mode:
    -- the get is retried on a new connection, which authenticates as usual.
    it "retries when memcached at its connection limit answers the probe" $
      withMockServer ([atLimit] ++ authExchange ++ [supported, MR "VA 3 f2 c7\r\nfoo\r\n"]) $ \server -> do
        client <- Client.newClient [withCredentials server] fastFailover
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        mockRequests server `shouldReturn` ["version\r\n"] ++ authRequests ++ ["version\r\n", "mg key v f c\r\n"]
        [s] <- toList <$> Cluster.getServers client
        readIORef (Server.failed s) `shouldReturn` 0

    -- The reply left over is for credentials that must never be sent.
    it "marks the server dead once memcached at its connection limit answers every probe" $
      withMockServer [atLimit, atLimit, MR "STORED\r\n"] $ \server -> do
        client <- Client.newClient [withCredentials server] fastFailover
        Client.get client "key" `shouldThrow` (== ProtocolError (E.ServerError "Too many open connections"))
        mockRequests server `shouldReturn` ["version\r\n", "version\r\n"]
        [s] <- toList <$> Cluster.getServers client
        readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- A server that doesn't know version would refuse it once authenticated,
    -- too: a rejected command, not a server failure.
    it "throws an ERROR reply to the probe as it would for any request" $
      withMockServer [MR "ERROR\r\n", MR "STORED\r\n"] $ \server -> do
        client <- Client.newClient [withCredentials server] fastFailover
        Client.get client "key" `shouldThrow` (== ProtocolError (UnknownOp "ERROR"))
        mockRequests server `shouldReturn` ["version\r\n"]
        [s] <- toList <$> Cluster.getServers client
        readIORef (Server.failed s) `shouldReturn` 0

    -- Without credentials, the version check refuses the same reply, and
    -- neither retries nor marks the server dead: a retry would get it again.
    it "refuses a server that answers the probe with neither an error nor VERSION, as the version check does" $
      withMockServer [MR "HD\r\n", MR "STORED\r\n"] $ \server -> do
        client <- Client.newClient [withCredentials server] fastFailover
        Client.get client "key"
          `shouldThrow` (== ProtocolError (UnknownOp "Expected VERSION or CLIENT_ERROR, got: \"HD\""))
        mockRequests server `shouldReturn` ["version\r\n"]
        [s] <- toList <$> Cluster.getServers client
        readIORef (Server.failed s) `shouldReturn` 0

  -- Older servers don't read the data block of the meta set this client
  -- sends, so they run the value's bytes as commands. The client must not
  -- send them anything but its version check (and, with credentials, the
  -- authentication exchange before it). Each mock has a reply left over for
  -- a request that should never come, so that one would be recorded.
  describe "server version check" $ do
    forM_ oldVersions $ \v ->
      it ("refuses memcached " <> C.unpack v <> ", sending it nothing but version") $
        withMockServer [MR ("VERSION " <> v <> "\r\n"), MR "HD c1\r\n"] $ \server -> do
          client <- Client.newClient [mockServerSpec server] Client.def
          Client.set client "key" "value" 0 0 `shouldThrow` versionRefused ("VERSION " <> v)
          mockRequests server `shouldReturn` ["version\r\n"]

    -- Every operation that sends a value, not only set, must be refused
    -- before the value reaches the server.
    forM_ valueOps $ \(name, op) ->
      it ("refuses memcached 1.6.9 for " <> name <> ", sending it nothing but version") $
        withMockServer [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"] $ \server -> do
          client <- Client.newClient [mockServerSpec server] Client.def
          op client `shouldThrow` versionRefused "VERSION 1.6.9"
          mockRequests server `shouldReturn` ["version\r\n"]

    -- The batch operations open their connections as the others do. Each of
    -- their requests is a line of its own, so the mock has a reply left over
    -- for each line of a batch.
    forM_ batchOps $ \(name, op) ->
      it ("refuses memcached 1.6.9 for " <> name <> ", sending it nothing but version") $
        withMockServer [MR "VERSION 1.6.9\r\n", Noop, Noop, Noop] $ \server -> do
          client <- Client.newClient [mockServerSpec server] Client.def
          op client `shouldThrow` versionRefused "VERSION 1.6.9"
          mockRequests server `shouldReturn` ["version\r\n"]

    forM_ newVersions $ \v ->
      it ("accepts memcached " <> C.unpack v) $
        withMockServer [MR ("VERSION " <> v <> "\r\n"), MR "HD c9\r\n"] $ \server -> do
          client <- Client.newClient [mockServerSpec server] Client.def
          Client.set client "key" "value" 0 0 `shouldReturn` 9
          mockRequests server `shouldReturn` ["version\r\n", "ms key 5 F0 T0 MS c\r\nvalue\r\n"]

    forM_ unreadableReplies $ \reply ->
      it ("refuses a server that answers version with " <> show reply) $
        withMockServer [MR (reply <> "\r\n"), MR "HD c1\r\n"] $ \server -> do
          client <- Client.newClient [mockServerSpec server] Client.def
          Client.set client "key" "value" 0 0 `shouldThrow` versionRefused reply
          mockRequests server `shouldReturn` ["version\r\n"]

    -- Such as a server in auth-file mode, when the client has no credentials.
    it "throws a CLIENT_ERROR reply to version as it would for any request" $
      withMockServer [MR "CLIENT_ERROR unauthenticated\r\n", MR "HD c1\r\n"] $ \server -> do
        client <- Client.newClient [mockServerSpec server] Client.def
        Client.set client "key" "value" 0 0
          `shouldThrow` (== ProtocolError (E.BadCommand "unauthenticated"))
        mockRequests server `shouldReturn` ["version\r\n"]

    it "throws an ERROR reply to version as it would for any request" $
      withMockServer [MR "ERROR\r\n", MR "HD c1\r\n"] $ \server -> do
        client <- Client.newClient [mockServerSpec server] Client.def
        Client.set client "key" "value" 0 0 `shouldThrow` (== ProtocolError (UnknownOp "ERROR"))
        mockRequests server `shouldReturn` ["version\r\n"]

    it "keeps the text of an ERROR reply to version, and neither retries it nor marks the server dead" $
      withMockServer [MR "ERROR unknown command\r\n", MR "HD c1\r\n"] $ \server -> do
        client <- Client.newClient [mockServerSpec server] Client.def
        Client.set client "key" "value" 0 0
          `shouldThrow` (== ProtocolError (UnknownOp "ERROR unknown command"))
        mockRequests server `shouldReturn` ["version\r\n"]
        [s] <- toList <$> Cluster.getServers client
        readIORef (Server.failed s) `shouldReturn` 0

    -- A SERVER_ERROR whose text names no status is a server failure, as for
    -- any request: the operation is retried, on a new connection that asks
    -- for the version again, and once every attempt has failed, the server
    -- is marked dead.
    it "counts a SERVER_ERROR reply to version against the server, as it would for any request" $
      withMockServer
        [MR "SERVER_ERROR backend failure\r\n", MR "SERVER_ERROR backend failure\r\n", MR "HD c1\r\n"] $ \server -> do
          client <- Client.newClient [mockServerSpec server] fastFailover
          Client.set client "key" "value" 0 0
            `shouldThrow` (== ProtocolError (E.ServerError "backend failure"))
          mockRequests server `shouldReturn` ["version\r\n", "version\r\n"]
          [s] <- toList <$> Cluster.getServers client
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- memcached at its connection limit answers a new connection with its
    -- ERROR line and closes it. That is a server failure, as a refused
    -- connection is, and nothing has been sent yet, so the operation is
    -- retried, even an increment, which is sent once.
    forM_ [("a get", getOnce, "mg key v f c\r\n"), ("an increment", incrementOnce, "ma key D1 MI v c N0 J0\r\n")] $
      \(name, (run, reply), request) ->
        it ("retries " <> name <> " when memcached at its connection limit answers version") $
          withMockServer [atLimit, supported, MR reply] $ \server -> do
            client <- Client.newClient [mockServerSpec server] fastFailover
            run client
            mockRequests server `shouldReturn` ["version\r\n", "version\r\n", request]
            [s] <- toList <$> Cluster.getServers client
            readIORef (Server.failed s) `shouldReturn` 0

    it "marks the server dead once memcached at its connection limit answers every attempt" $
      withMockServer [atLimit, atLimit, MR "HD c1\r\n"] $ \server -> do
        client <- Client.newClient [mockServerSpec server] fastFailover
        Client.set client "key" "value" 0 0
          `shouldThrow` (== ProtocolError (E.ServerError "Too many open connections"))
        mockRequests server `shouldReturn` ["version\r\n", "version\r\n"]
        [s] <- toList <$> Cluster.getServers client
        readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- stats closes the connection it reads a reply from, so each stats opens
    -- a new connection, which checks the version like any other. Here the
    -- server reports 1.6.9 to the second.
    it "checks the version on the new connection each stats opens" $
      withMockServer
        [supported, MR "STAT pid 1\r\nEND\r\n", MR "VERSION 1.6.9\r\n", MR "STAT pid 2\r\nEND\r\n"] $ \server -> do
          client <- Client.newClient [mockServerSpec server] Client.def
          map snd <$> Client.stats client Nothing `shouldReturn` [[("pid", "1")]]
          Client.stats client Nothing `shouldThrow` versionRefused "VERSION 1.6.9"
          mockRequests server `shouldReturn` ["version\r\n", "stats\r\n", "version\r\n"]

    it "describes a refused version in plain words" $
      withMockServer [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"] $ \server -> do
        client <- Client.newClient [mockServerSpec server] Client.def
        Client.set client "key" "value" 0 0 `shouldThrow` \err -> displayException (err :: MemcacheError) ==
          "memcached protocol error: command not recognized by server: memcached 1.6.10 or later \
          \is required, but the server answered version with \"VERSION 1.6.9\""

    -- The server's version won't change on a retry: a refusal is a client
    -- fault, so the operation fails at once and the server stays alive.
    it "neither retries a refused server nor marks it dead" $
      withMockServer [MR "VERSION 1.6.9\r\n", MR "VERSION 1.6.9\r\n", MR "HD c1\r\n", MR "HD c1\r\n"] $ \server -> do
        client <- Client.newClient [mockServerSpec server] Client.def
        Client.set client "key" "value" 0 0 `shouldThrow` versionRefused "VERSION 1.6.9"
        mockRequests server `shouldReturn` ["version\r\n"]
        [s] <- toList <$> Cluster.getServers client
        readIORef (Server.failed s) `shouldReturn` 0
        -- A server marked dead would fail with NoServersReady without being
        -- asked again.
        Client.get client "key" `shouldThrow` versionRefused "VERSION 1.6.9"
        mockRequests server `shouldReturn` ["version\r\n", "version\r\n"]

    it "checks the version again on the connection a retry opens" $
      withMockServer [supported, CloseConnection, MR "VERSION 1.6.9\r\n", MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server -> do
        client <- Client.newClient [mockServerSpec server] fastFailover
        Client.get client "key" `shouldThrow` versionRefused "VERSION 1.6.9"
        mockRequests server `shouldReturn` ["version\r\n", "mg key v f c\r\n", "version\r\n"]

    -- quit never connects, so a refused server gets nothing more from it.
    it "withClient rethrows a refused version, and its quit sends nothing" $
      withMockServer [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"] $ \server -> do
        Client.withClient [mockServerSpec server] Client.def (\client ->
          Client.set client "key" injection 0 0) `shouldThrow` versionRefused "VERSION 1.6.9"
        mockRequests server `shouldReturn` ["version\r\n"]

    describe "with credentials" $ do
      forM_ oldVersions $ \v ->
        it ("asks again after authenticating, and refuses memcached " <> C.unpack v) $
          withMockServer (authExchange ++ [MR ("VERSION " <> v <> "\r\n"), MR "HD c1\r\n"]) $ \server -> do
            client <- Client.newClient [withCredentials server] Client.def
            Client.set client "key" "value" 0 0 `shouldThrow` versionRefused ("VERSION " <> v)
            mockRequests server `shouldReturn` authRequests ++ ["version\r\n"]

      forM_ valueOps $ \(name, op) ->
        it ("refuses memcached 1.6.9 for " <> name <> " after authenticating") $
          withMockServer (authExchange ++ [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"]) $ \server -> do
            client <- Client.newClient [withCredentials server] Client.def
            op client `shouldThrow` versionRefused "VERSION 1.6.9"
            mockRequests server `shouldReturn` authRequests ++ ["version\r\n"]

      forM_ batchOps $ \(name, op) ->
        it ("refuses memcached 1.6.9 for " <> name <> " after authenticating") $
          withMockServer (authExchange ++ [MR "VERSION 1.6.9\r\n", Noop, Noop, Noop]) $ \server -> do
            client <- Client.newClient [withCredentials server] Client.def
            op client `shouldThrow` versionRefused "VERSION 1.6.9"
            mockRequests server `shouldReturn` authRequests ++ ["version\r\n"]

      forM_ newVersions $ \v ->
        it ("asks again after authenticating, and accepts memcached " <> C.unpack v) $
          withMockServer (authExchange ++ [MR ("VERSION " <> v <> "\r\n"), MR "HD c9\r\n"]) $ \server -> do
            client <- Client.newClient [withCredentials server] Client.def
            Client.set client "key" "value" 0 0 `shouldReturn` 9
            mockRequests server `shouldReturn`
              authRequests ++ ["version\r\n", "ms key 5 F0 T0 MS c\r\nvalue\r\n"]

      forM_ unreadableReplies $ \reply ->
        it ("refuses a server that answers version with " <> show reply <> " after authenticating") $
          withMockServer (authExchange ++ [MR (reply <> "\r\n"), MR "HD c1\r\n"]) $ \server -> do
            client <- Client.newClient [withCredentials server] Client.def
            Client.set client "key" "value" 0 0 `shouldThrow` versionRefused reply
            mockRequests server `shouldReturn` authRequests ++ ["version\r\n"]

  describe "credentials in output" $ do
    it "shows credentials without the password" $ do
      let auth = Auth.Auth "user" "secret"
      show auth `shouldBe` "Auth \"user\" <redacted>"
      showsPrec 11 auth "" `shouldBe` "(Auth \"user\" <redacted>)"
      showsPrec 11 Auth.NoAuth "" `shouldBe` "NoAuth"
      show (Just (ServerSpec "cache.example" "1234" auth)) `shouldBe`
        "Just (ServerSpec {ssHost = \"cache.example\", ssPort = \"1234\", \
        \ssAuth = Auth \"user\" <redacted>})"

    prop "never shows the password" $
      forAll ((,) <$> keyGen <*> keyGen) $ \(user, pass) ->
        let render p =
              let auth = Auth.Auth user p
                  spec = ServerSpec "cache.example" "1234" auth
              in map C.pack [show auth, showsPrec 11 auth "", show spec, show (Just spec)]
            -- The password as raw bytes, and as escaped inside a string literal.
            leaks = any (\out -> any (`B.isInfixOf` out) [pass, C.pack (init (drop 1 (show pass)))])
        in not (leaks (render B.empty)) ==>
             counterexample (unlines (map C.unpack (render pass))) (not (leaks (render pass)))

    it "does not quote an invalid URI in the error" $ do
      parseServerSpec "memcached://user:pa ss@cache.example:1234" `shouldBe` Left "Not a valid URI"
      parseServerSpec "memcached://user:secret" `shouldBe` Left "Not a valid URI"
      case EC.parseConfigurationEndpoint "memcached://user:pa ss@c.cfg.example" of
        Left message -> message `shouldBe` "Not a valid URI"
        Right _ -> expectationFailure "parsed an invalid URI"

    -- ElastiCache node addresses come from the server and hold no
    -- credentials, so errors still quote them.
    it "names a malformed ElastiCache node in the error" $ do
      let body = "1\nbad{host|127.0.0.1|11211\n"
          config = "CONFIG cluster 0 " <> C.pack (show (B.length body)) <> "\r\n"
            <> body <> "\r\nEND\r\n"
      withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR config, Noop] $ \cfg ->
        EC.newClient Client.def (endpoint cfg) hour `shouldThrow`
          (== DiscoveryError "Not a valid URI: memcached://bad{host:11211")

    prop "never echoes the password of an invalid URI" $
      forAll keyGen $ \pass ->
        -- The space makes the URI invalid whatever the password is.
        let message p = either C.pack (const B.empty)
              (parseServerSpec ("memcached://user:" <> C.unpack p <> " @cache.example"))
        in not (pass `B.isInfixOf` message B.empty) ==>
             counterexample (C.unpack (message pass)) (not (pass `B.isInfixOf` message pass))

  describe "server URIs" $ do
    let parses (uri, host, port, auth) =
          it ("parses " <> uri) $
            fmap specFields (parseServerSpec uri) `shouldBe` Right (specFields (ServerSpec host port auth))
        rejects (uri, message) =
          it ("rejects " <> uri) $ fmap specFields (parseServerSpec uri) `shouldBe` Left message
        rawAtMessage =
          "Unix socket path contains @; credentials go right after memcached://, as in "
            <> "memcached://user:password@host, and an @ in a socket path is written %40"

    mapM_ parses
      [ ("memcached://cache.example:1234", "cache.example", "1234", Auth.NoAuth)
      , ("memcached://cache.example", "cache.example", "11211", Auth.NoAuth)
      , ("memcached://", "127.0.0.1", "11211", Auth.NoAuth)
      , ("memcached://user:secret@cache.example:1234", "cache.example", "1234", Auth.Auth "user" "secret")
      -- Credentials need both a username and a password.
      , ("memcached://user@cache.example", "cache.example", "11211", Auth.NoAuth)
      , ("memcached://user:@cache.example", "cache.example", "11211", Auth.NoAuth)
      , ("memcached://:secret@cache.example", "cache.example", "11211", Auth.NoAuth)
      -- Credentials are percent-decoded to bytes, which needn't be UTF-8.
      , ("memcached://us%65r:p%40ss@cache.example", "cache.example", "11211", Auth.Auth "user" "p@ss")
      , ("memcached://user:%e2%82%ac%FF@cache.example", "cache.example", "11211", Auth.Auth "user" "\xe2\x82\xac\xff")
      -- A password may contain ':', escaped or not.
      , ("memcached://user:pa:ss@cache.example", "cache.example", "11211", Auth.Auth "user" "pa:ss")
      , ("memcached://user:pa%3Ass@cache.example", "cache.example", "11211", Auth.Auth "user" "pa:ss")
      -- IPv6 addresses lose their brackets.
      , ("memcached://[::1]:1234", "::1", "1234", Auth.NoAuth)
      , ("memcached://[2001:db8::1]", "2001:db8::1", "11211", Auth.NoAuth)
      , ("memcached://user:secret@[::1]:1234", "::1", "1234", Auth.Auth "user" "secret")
      , ("memcached://[fe80::1%25eth0]:1234", "fe80::1%eth0", "1234", Auth.NoAuth)
      -- A path after an empty host is a Unix socket.
      , ("memcached:///run/memcached.sock", "/run/memcached.sock", "11211", Auth.NoAuth)
      , ("memcached://user:secret@/run/mc%20d.sock", "/run/mc d.sock", "11211", Auth.Auth "user" "secret")
      , ("memcached://cache.example/ignored", "cache.example", "11211", Auth.NoAuth)
      -- Its path is percent-decoded to bytes, one Char each, as SockAddrUnix
      -- writes them.
      , ("memcached:///run/caf%C3%A9.sock", "/run/caf\xc3\xa9.sock", "11211", Auth.NoAuth)
      , ("memcached:///run/a%40b.sock", "/run/a@b.sock", "11211", Auth.NoAuth)
      -- A path of only slashes is no socket: the root directory isn't one.
      , ("memcached:///", "127.0.0.1", "11211", Auth.NoAuth)
      , ("memcached://:11211/", "127.0.0.1", "11211", Auth.NoAuth)
      , ("memcached:////", "127.0.0.1", "11211", Auth.NoAuth)
      , ("memcached:///%2F", "127.0.0.1", "11211", Auth.NoAuth)
      , ("memcached://:11211//", "127.0.0.1", "11211", Auth.NoAuth)
      ]

    mapM_ rejects
      [ ("http://cache.example", "Must begin memcached://")
      -- Without the "//", a URI has no authority, and so no host, port or
      -- credentials. Each of these used to give the default server, so the
      -- last two lost their credentials.
      , ("memcached:", "Must begin memcached://")
      , ("memcached:cache.example:11211", "Must begin memcached://")
      , ("memcached:/host", "Must begin memcached://")
      , ("memcached:/run/memcached.sock", "Must begin memcached://")
      , ("memcached:user:pass@host", "Must begin memcached://")
      , ("memcached:/user:secret@cache.example", "Must begin memcached://")
      , ("not a uri", "Not a valid URI")
      -- The URI parser rejects malformed escapes.
      , ("memcached://user:p%zzss@cache.example", "Not a valid URI")
      -- Decoded credentials must pass validateCredentials, whose message
      -- doesn't quote the URI.
      , ("memcached://us%3Aer:secret@cache.example", "username contains a forbidden delimiter")
      , ("memcached://user:pa%20ss@cache.example", "password contains a forbidden delimiter")
      , ("memcached://user:pa%0Ass@cache.example", "password contains a forbidden delimiter")
      , ("memcached://user:pa%0Dss@cache.example", "password contains a forbidden delimiter")
      , ("memcached://us%00er:secret@cache.example", "username contains a forbidden delimiter")
      , ("memcached://user:pa%00ss@cache.example", "password contains a forbidden delimiter")
      -- A Unix socket takes no port, and its path no NUL, which would end it.
      , ("memcached://:1234/run/memcached.sock", "A Unix socket path takes no port")
      , ("memcached:///run/mc%00d.sock", "Unix socket path contains NUL")
      -- Nor a raw @, as a URI with one slash too many has: as a socket path,
      -- its password would be in ssHost, which show prints. The message says
      -- where credentials go before it says that an @ in a socket path, as in
      -- the last URI, is written %40: in the first three, a %40 would put the
      -- password in ssHost after all.
      , ("memcached:///user:secret@cache.example", rawAtMessage)
      , ("memcached:///user:secret@/run/memcached.sock", rawAtMessage)
      , ("memcached:////user:secret@cache.example", rawAtMessage)
      , ("memcached:///run/a@b.sock", rawAtMessage)
      ]

    -- Whatever follows "memcached:", a URI without "//" has no host, not even
    -- an empty one, so its path is no Unix socket either: were it one, the
    -- password of "memcached:/user:secret@cache.example", which is missing a
    -- slash, would be in ssHost, which show prints. The errors don't quote
    -- the URI.
    prop "rejects any URI without //" $
      forAll (listOf (elements "ab1.-_~:@/?#!$&'()*+,;=") `suchThat` (not . isPrefixOf "//")) $ \rest ->
        let result = parseServerSpec ("memcached:" <> rest)
        in counterexample (show (fmap specFields result)) $
             result `elem` map Left ["Must begin memcached://", "Not a valid URI"]

    it "gives getAddrInfo an IPv6 address it accepts" $ do
      spec <- either fail return $ parseServerSpec "memcached://[::1]:11211"
      let hints = N.defaultHints { N.addrFlags = [N.AI_NUMERICHOST] }
      addrs <- N.getAddrInfo (Just hints) (Just (ssHost spec)) (Just (ssPort spec))
      map N.addrFamily addrs `shouldContain` [N.AF_INET6]

    prop "percent-decodes any credentials validateCredentials accepts" $
      forAll ((,) <$> credentialGen ":" <*> credentialGen "") $ \(user, pass) ->
        let uri = "memcached://" <> percentEncode user <> ":" <> percentEncode pass <> "@cache.example"
        in fmap specFields (parseServerSpec uri) === Right ("cache.example", "11211", Just (user, pass))

  describe "Database.Memcache.Client alone" $ do
    -- Every name is qualified by Client, so this stops compiling if the module
    -- stops exporting a type its own signatures use.
    it "names the types its signatures use" $
      withMockMemcached supportedVersion [MR "HD c9\r\n", MR "VA 1 c10\r\n3\r\n", MR "STAT pid 1\r\nEND\r\n"] $ \server -> do
        spec <- either fail return $
          Client.parseServerSpec ("memcached://127.0.0.1:" <> show (mockPort server))
        let serverOpts = Client.def { Client.soNumResources = 2 } :: Client.ServerOptions
        client <- Client.newClient [spec] Client.def
          { Client.optsServerRetries = 1 :: Client.Retries
          , Client.optsServerOptions = serverOpts
          }
        cas <- Client.set client ("count" :: Client.Key) ("2" :: Client.Value)
          (0 :: Client.Flags) (60 :: Client.Expiration)
        cas `shouldBe` (9 :: Client.Version)
        Client.increment client "count" (1 :: Client.Delta) (Just (0 :: Client.Initial, 60)) (Just cas)
          `shouldReturn` Just (3, 10)
        results <- Client.stats client Nothing
        map snd (results :: [(Client.Server, Client.StatResults)]) `shouldBe` [[("pid", "1")]]

    -- A custom router, with every name qualified by Client too: keys that
    -- begin "local:" go to a live server on 127.0.0.1, and the rest as the
    -- default router sends them.
    it "has what a custom router needs" $
      withMockMemcached supportedVersion [MR "SERVER_ERROR down\r\n"] $ \server -> do
        let local :: Client.Client -> Client.Key -> IO (Maybe Client.Server)
            local c key
              | "local:" `B.isPrefixOf` key = do
                  live <- filterM (Client.isAlive c) . toList =<< Client.getServers c
                  return $ find ((== "127.0.0.1") . Client.serverHost) live
              | otherwise = Client.ketamaServerForKey c key
        client <- Client.newClient
          [Client.ServerSpec "cache.example" "11211" Client.NoAuth, mockServerSpec server]
          Client.def
            { Client.optsGetServerForKey = local
            , Client.optsServerRetries = 0
            , Client.optsDeadTimeout = 3600
            }
        fmap Client.serverPort <$> local client "local:key"
          `shouldReturn` Just (show (mockPort server))
        -- The failure marks the mock's server failed, so the router skips it,
        -- as ketamaServerForKey does for other keys.
        Client.get client "local:key"
          `shouldThrow` (== Client.ProtocolError (Client.ServerError "down"))
        Client.get client "local:key" `shouldThrow` (== Client.ClientError Client.NoServersReady)
        fmap Client.serverHost <$> local client "key" `shouldReturn` Just "cache.example"

  describe "named defaults" $ do
    -- Options and ServerOptions have no Eq instance (Options holds functions),
    -- so these compare the fields that can be compared.
    let serverFields so = (Client.soNumResources so, Client.soNumStripes so, Client.soKeepAlive so)
        optionFields o =
          ( Client.optsServerRetries o, Client.optsRetryDelay o
          , Client.optsDeadTimeout o, Client.optsTimeout o
          , serverFields (Client.optsServerOptions o) )

    it "have the documented values" $ do
      Client.defaultServerSpec `shouldBe` Client.ServerSpec "127.0.0.1" "11211" Client.NoAuth
      serverFields Client.defaultServerOptions `shouldBe` (16, 1, 300)
      optionFields Client.defaultOptions `shouldBe` (1, 0.2, 1.5, 0.75, (16, 1, 300))

    it "are the values def gives" $ do
      Client.defaultServerSpec `shouldBe` Client.def
      serverFields Client.defaultServerOptions `shouldBe` serverFields Client.def
      optionFields Client.defaultOptions `shouldBe` optionFields Client.def

    it "let a client use 16 connections to a server at once" $
      withServerAndClient [Noop] $ \server client -> do
        [s] <- toList <$> Cluster.getServers client
        fillPool s 16
        -- Each connection checked the version as it opened.
        mockRequests server `shouldReturn` replicate 16 "version\r\n"

  describe "clusters" $ do
    -- A server's sid hashes its host and port, so two servers can have the
    -- same sid, as a record update gives them here. They are still different
    -- servers, ordered by host and then port.
    it "tells servers apart by host and port when their sids are equal" $ do
      let server host port = Server.newServerDefault Server.defaultServerOptions (ServerSpec host port Auth.NoAuth)
          withSid n s = s { Server.sid = n }
      a <- withSid 2 <$> server "cache1.example" "11211"
      b <- withSid 2 <$> server "cache2.example" "11211"
      c <- withSid 2 <$> server "cache1.example" "11212"
      d <- withSid 1 <$> server "cache9.example" "11211"
      [a == b, a == c, b == c] `shouldBe` [False, False, False]
      [compare a b, compare a c, compare c b] `shouldBe` [LT, LT, LT]
      -- A lower sid still comes first, whatever the host, and another sid
      -- makes another server, even with the same host and port.
      compare d a `shouldBe` LT
      (withSid 1 a == a, compare (withSid 1 a) a) `shouldBe` (False, LT)
      -- Servers made for the same host and port are equal.
      e <- server "cache1.example" "11211"
      e' <- server "cache1.example" "11211"
      (e == e', compare e e') `shouldBe` (True, EQ)

    it "fails over to another server once one is marked dead" $
      withMockMemcached supportedVersion [MR "VA 1 f0 c1\r\nA\r\n", CloseConnection, CloseConnection] $ \a ->
      withMockMemcached supportedVersion [MR "VA 1 f0 c1\r\nB\r\n", CloseConnection, CloseConnection] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b] fastFailover
        first <- Client.get client "key"
        -- The server that answered now drops two connections in a row, which
        -- uses up its retries and marks it dead...
        Client.get client "key" `shouldThrow` isUnexpectedEOF
        -- ...so the same key is now served by the other server.
        second <- Client.get client "key"
        map (fmap fst3) [first, second] `shouldSatisfy` (`elem` [[Just "A", Just "B"], [Just "B", Just "A"]])

    -- Each server serves one get, then answers new connections as memcached
    -- does once it is at its connection limit.
    it "fails over from a server at its connection limit" $
      withMockServer [supported, MR "VA 1 f0 c1\r\nA\r\n", atLimit, atLimit] $ \a ->
      withMockServer [supported, MR "VA 1 f0 c1\r\nB\r\n", atLimit, atLimit] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b] fastFailover
        first <- Client.get client "key"
        -- Close the connection the get left in the pool, so that the next
        -- get to that server opens a new one.
        Client.quit client
        Client.get client "key" `shouldThrow` (== ProtocolError (E.ServerError "Too many open connections"))
        second <- Client.get client "key"
        map (fmap fst3) [first, second] `shouldSatisfy` (`elem` [[Just "A", Just "B"], [Just "B", Just "A"]])

    it "throws NoServersReady once every server is dead" $
      withMockMemcached supportedVersion [CloseConnection, CloseConnection] $ \a -> do
        client <- Client.newClient [mockServerSpec a] fastFailover
        Client.get client "key" `shouldThrow` isUnexpectedEOF
        Client.get client "key" `shouldThrow` (== ClientError NoServersReady)
        Client.version client `shouldThrow` (== ClientError NoServersReady)

    -- flush goes to servers marked dead too, so it throws NoServersReady only
    -- when there are no servers at all.
    it "throws NoServersReady from flush when there are no servers" $ do
      client <- Client.newClient [] Client.def
      Client.flush (Cluster.setServers client (Right mempty)) Nothing
        `shouldThrow` (== ClientError NoServersReady)

    it "flushes every server" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b] Client.def
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n"]

    -- Skipped, a server marked dead would keep its values, and serve them once
    -- it is used again. Answering the flush doesn't clear its mark.
    it "flushes a server marked dead, which stays marked dead" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b] Client.def
        [dead, _] <- toList <$> Cluster.getServers client
        -- A failure time in the future keeps the server marked dead.
        writeIORef (Server.failed dead) 1e10
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n"]
        readIORef (Server.failed dead) `shouldReturn` 1e10

    -- A server marked dead gets the usual retries, and if they all fail, it
    -- is marked dead again from the new failure: neither 0 nor its old mark.
    it "retries flushing a server marked dead, and marks it again if it fails" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [CloseConnection, CloseConnection] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b] fastFailover
        [_, dead] <- toList <$> Cluster.getServers client
        writeIORef (Server.failed dead) 1e10
        Client.flush client Nothing `shouldThrow` isUnexpectedEOF
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` concat (replicate 2 ["version\r\n", "flush_all\r\n"])
        readIORef (Server.failed dead) >>= (`shouldSatisfy` (\t -> t /= 0 && t < 1e10))

    -- b drops both of its connections, so both its attempts fail, and it is
    -- marked dead. c is flushed all the same, and only then is b's failure
    -- thrown.
    it "flushes the servers after one that fails, then throws its failure" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [CloseConnection, CloseConnection] $ \b ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \c -> do
        client <- Client.newClient (map mockServerSpec [a, b, c]) fastFailover
        Client.flush client Nothing `shouldThrow` isUnexpectedEOF
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` concat (replicate 2 ["version\r\n", "flush_all\r\n"])
        mockRequests c `shouldReturn` ["version\r\n", "flush_all\r\n"]
        servers <- toList <$> Cluster.getServers client
        map (/= 0) <$> mapM (readIORef . Server.failed) servers `shouldReturn` [False, True, False]

    -- a's reply is rejected, and c's is an error reply. b and c are flushed
    -- all the same, and a's failure, the first, is thrown.
    it "throws the first server's failure once every server has been tried" $
      withMockMemcached supportedVersion [MR "HD\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached supportedVersion [MR "CLIENT_ERROR bad command line format\r\n"] $ \c -> do
        client <- Client.newClient (map mockServerSpec [a, b, c]) Client.def
        Client.flush client Nothing
          `shouldThrow` (== ProtocolError (UnexpectedResponse "Expected FLUSH, got: \"HD\""))
        forM_ [a, b, c] $ \server -> mockRequests server `shouldReturn` ["version\r\n", "flush_all\r\n"]

    -- A cancel isn't kept like a server's failure: it ends the flush at once,
    -- while the flush waits for a's reply, so b is never sent anything.
    it "stops flushing at once when cancelled" $
      withMockMemcached supportedVersion [DelayMS 5000 (MR "OK\r\n")] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b]
          Client.def { Client.optsTimeout = 10 }
        flushing <- async $ Client.flush client Nothing
        waitForRequests a 2 `shouldReturn` ["version\r\n", "flush_all\r\n"]
        cancel flushing
        mockRequests b `shouldReturn` []

    -- flush used allOpExpecting, which still stops at a server whose reply
    -- it rejects.
    it "stops allOpExpecting at a server whose reply is rejected" $
      withMockMemcached supportedVersion [MR "HD\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "HD\r\n"] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b] Client.def
        Cluster.allOpExpecting client "FLUSH" ["OK"] (flushRequest Nothing)
          `shouldThrow` (== ProtocolError (UnexpectedResponse "Expected FLUSH, got: \"HD\""))
        requests <- (++) <$> mockRequests a <*> mockRequests b
        requests `shouldBe` ["version\r\n", "flush_all\r\n"]

    it "collects stats from every server" $
      withMockMemcached supportedVersion [MR "STAT pid 1\r\nEND\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "STAT pid 2\r\nEND\r\n"] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b] Client.def
        results <- Client.stats client Nothing
        concatMap snd results `shouldMatchList` [("pid", "1"), ("pid", "2")]

    it "asks a single server for the version" $
      withMockMemcached supportedVersion [supported] $ \a ->
      withMockMemcached supportedVersion [supported] $ \b -> do
        client <- Client.newClient [mockServerSpec a, mockServerSpec b] Client.def
        Client.version client `shouldReturn` supportedVersion
        -- The connection's own version check, then the operation.
        requests <- sequence [mockRequests a, mockRequests b]
        requests `shouldMatchList` [["version\r\n", "version\r\n"], []]

  -- These are pending unless localhost resolves to more than one address;
  -- see withLocalhostAddresses. Each takes a free port at the first address,
  -- and listens at the same port at the later one.
  describe "connecting" $ do
    -- The socket bound at the first address refuses the connection, and
    -- keeps other processes from listening there.
    it "tries the next address when one refuses the connection" $
      withLocalhostAddresses $ \first later ->
      withBoundSocket first $ \port ->
      withMockMemcachedAt supportedVersion (atPort port later) [MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server -> do
        client <- Client.newClient [localhostSpec server Auth.NoAuth] patient
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

    -- The address the client falls back to is checked like any other: the
    -- mock there reports 1.6.9, and must get nothing but version.
    it "checks the version at the next address once one refuses the connection" $
      withLocalhostAddresses $ \first later ->
      withBoundSocket first $ \port ->
      withMockServerAt (atPort port later) [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"] $ \server -> do
        client <- Client.newClient [localhostSpec server Auth.NoAuth] patient
        Client.set client "key" injection 0 0 `shouldThrow` versionRefused "VERSION 1.6.9"
        mockRequests server `shouldReturn` ["version\r\n"]

    -- Sockets bound at both addresses refuse the connection, so the get fails
    -- with a connection error, as it does where a host has one address. The
    -- socket at the later address sets SO_REUSEADDR, as connections to an
    -- earlier mock at that port can still be in TIME_WAIT there. Once a mock
    -- listens at the later address, a new client's get reaches it.
    it "fails with the connection error when every address refuses the connection" $
      withLocalhostAddresses $ \first later ->
      withBoundSocket first $ \port -> do
        let spec = ServerSpec "localhost" (show port) Auth.NoAuth
        refused <- Client.newClient [spec] oneAttempt { Client.optsTimeout = 10 }
        withBoundSocketReuseAddr (atPort port later) $ \_ ->
          Client.get refused "key" `shouldThrow` isDoesNotExistError
        withMockMemcachedAt supportedVersion (atPort port later) [MR "VA 3 f2 c7\r\nfoo\r\n"] $ \_ -> do
          client <- Client.newClient [spec] patient
          Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

    -- A second mock, at the same port on the later address, records whether
    -- the client tries there too once the credentials are rejected. Once the
    -- first mock's responses have run out, it stops listening, and the next
    -- get moves on to the second mock, which shows that the client can reach
    -- it. A get that connects before then has its connection reset, and its
    -- retry moves on.
    it "does not try the next address once authentication fails" $
      withLocalhostAddresses $ \first later ->
      withMockServerAt first
        [MR "CLIENT_ERROR unauthenticated\r\n", MR "CLIENT_ERROR authentication failure\r\n"] $ \server ->
      withMockServerAt (atPort (mockPort server) later)
        (authExchange ++ [supported, MR "VA 3 f2 c7\r\nfoo\r\n"]) $ \other -> do
        client <- Client.newClient [localhostSpec server (Auth.Auth "user" "pass")] patient
        Client.get client "key" `shouldThrow` (== OpError TextAuthFail)
        mockRequests server `shouldReturn` authRequests
        mockRequests other `shouldReturn` []
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

    -- Nor once the version is refused: the server answered, and another
    -- address would only hide that. The first mock refuses two connections,
    -- each with one reply left over for a request that should never come.
    -- The second answers its version check with "HD c1", which is no version
    -- either. Once its replies have run out, the first mock stops listening,
    -- and the next set moves on to the second mock, which shows that the
    -- client can reach it.
    it "does not try the next address once the version is refused" $
      withLocalhostAddresses $ \first later ->
      withMockServerAt first [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"] $ \server ->
      withMockMemcachedAt supportedVersion (atPort (mockPort server) later) [MR "HD c9\r\n"] $ \other -> do
        client <- Client.newClient [localhostSpec server Auth.NoAuth] patient
        Client.set client "key" injection 0 0 `shouldThrow` versionRefused "VERSION 1.6.9"
        mockRequests other `shouldReturn` []
        Client.set client "key" injection 0 0 `shouldThrow` versionRefused "HD c1"
        mockRequests server `shouldReturn` ["version\r\n", "version\r\n"]
        mockRequests other `shouldReturn` []
        Client.set client "key" "value" 0 0 `shouldReturn` 9
        mockRequests other `shouldReturn` ["version\r\n", "ms key 5 F0 T0 MS c\r\nvalue\r\n"]

    -- Connecting to the first address gets no answer, as its listener's
    -- queue is full, so the only attempt runs out of time there. The mock at
    -- the later address must get nothing. Once the listener has closed, the
    -- first address refuses, and a new client gets the mock's reply, which
    -- shows that the mock could be reached all along.
    it "tries no later address once one that doesn't answer has used up the attempt's time" $
      withLocalhostAddresses $ \first later ->
      withFullListener first $ \port stopListening ->
      withMockMemcachedAt supportedVersion (atPort port later) [MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server -> do
        impatient <- Client.newClient [localhostSpec server Auth.NoAuth]
          oneAttempt { Client.optsTimeout = 0.3 }
        Client.get impatient "key" `shouldThrow` (== ClientError Timeout)
        mockRequests server `shouldReturn` []
        stopListening
        client <- Client.newClient [localhostSpec server Auth.NoAuth] patient
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

  describe "Unix sockets" $ do
    -- A host that begins with / is the path of a Unix socket, which the
    -- client connects to without looking anything up: a lookup with this
    -- port, which names no service, would fail. Nor may it set TCP's
    -- options, as a Unix socket rejects NoDelay.
    it "connects to a host that begins with / through the socket at that path" $
      withUnixSocketPath $ \path ->
      withMockMemcachedAt supportedVersion (N.SockAddrUnix path) [MR "VA 3 f2 c7\r\nfoo\r\n"] $ \server -> do
        client <- Client.newClient [ServerSpec path "no-such-service" Auth.NoAuth] oneAttempt
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        mockRequests server `shouldReturn` ["version\r\n", "mg key v f c\r\n"]

    -- A connection through a Unix socket checks the version like any other.
    it "refuses memcached 1.6.9 over a Unix socket, sending it nothing but version" $
      withUnixSocketPath $ \path ->
      withMockServerAt (N.SockAddrUnix path) [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"] $ \server -> do
        client <- Client.newClient [ServerSpec path "11211" Auth.NoAuth] oneAttempt
        Client.set client "key" injection 0 0 `shouldThrow` versionRefused "VERSION 1.6.9"
        mockRequests server `shouldReturn` ["version\r\n"]

    it "refuses memcached 1.6.9 over a Unix socket after authenticating" $
      withUnixSocketPath $ \path ->
      withMockServerAt (N.SockAddrUnix path) (authExchange ++ [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"]) $ \server -> do
        client <- Client.newClient [ServerSpec path "11211" (Auth.Auth "user" "pass")] oneAttempt
        Client.set client "key" injection 0 0 `shouldThrow` versionRefused "VERSION 1.6.9"
        mockRequests server `shouldReturn` authRequests ++ ["version\r\n"]

    it "authenticates over a Unix socket" $
      withUnixSocketPath $ \path ->
      withMockServerAt (N.SockAddrUnix path) (authExchange ++ [supported, MR "VA 3 f2 c7\r\nfoo\r\n"]) $ \server -> do
        client <- Client.newClient [ServerSpec path "11211" (Auth.Auth "user" "pass")] oneAttempt
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)
        mockRequests server `shouldReturn` authRequests ++ ["version\r\n", "mg key v f c\r\n"]

    -- The path is percent-encoded, but for its slashes, in case the
    -- temporary directory's name has characters a URI can't.
    it "connects through the socket a memcached:/// URI names" $
      withUnixSocketPath $ \path ->
      withMockMemcachedAt supportedVersion (N.SockAddrUnix path) [MR "VA 3 f2 c7\r\nfoo\r\n"] $ \_ -> do
        let escape c = if c == '/' then "/" else percentEncode (C.singleton c)
        spec <- either fail return $ parseServerSpec ("memcached://" <> concatMap escape path)
        ssHost spec `shouldBe` path
        client <- Client.newClient [spec] oneAttempt
        Client.get client "key" `shouldReturn` Just ("foo", 2, 7)

  describe "TLS" $ do
    prop "packs consecutive requests greedily into chunks of at most 16 KiB" $
      forAllShow requestsGen (show . map B.length) $ \requests ->
        let chunks = TLS.packRequests requests
        in counterexample ("chunk lengths: " <> show (map B.length chunks)) $
          case runsOfLengths (map B.length chunks) requests of
            Nothing -> counterexample "a chunk ends inside a request" False
            Just runs -> conjoin
              [ counterexample "the bytes differ" $ B.concat chunks == B.concat requests
              , counterexample "a chunk isn't its run of requests" $
                  map B.concat runs == chunks && not (any null runs)
              , counterexample "a chunk of several requests is over 16 KiB" $
                  and [B.length chunk <= 16384 | (chunk, _ : _ : _) <- zip chunks runs]
              , counterexample "a chunk had room for the next request" $
                  and [B.length chunk + B.length next > 16384 | (chunk, next : _) <- zip chunks (drop 1 runs)]
              ]

    -- The listener never takes the connection, so the handshake's reply
    -- never comes. The handshake runs with exceptions masked, as connecting
    -- does, and the attempt's timeout must still end it, as a server
    -- failure. If it didn't, closing the listener after 5 s resets the
    -- connection, which fails the test rather than hanging it.
    it "times out a handshake that gets no reply, and marks the server dead" $ withSystemCAs $ \servers ->
      bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \listener -> do
        N.bind listener (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
        N.listen listener 1
        port <- N.socketPort listener
        client <- Client.newClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth]
          oneAttempt { Client.optsTimeout = 0.3, Client.optsServerSpecsToServers = servers }
        [s] <- toList <$> Cluster.getServers client
        bracket (forkIO (threadDelay 5000000 >> N.close listener)) killThread $ \_ -> do
          start <- getMonotonicTime
          Client.get client "key" `shouldThrow` (== ClientError Timeout)
          end <- getMonotonicTime
          (end - start) `shouldSatisfy` (< 2)
        readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- memcached at its connection limit writes this line to a new
    -- connection, TLS or not, and closes it: a server failure, as without TLS.
    it "throws memcached's connection-limit line in place of the handshake as a server failure" $
      withSystemCAs $ \servers ->
        withListenerServing (`N.sendAll` "ERROR Too many open connections\r\n") $ \port taken -> do
          client <- Client.newClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth]
            fastFailover { Client.optsServerSpecsToServers = servers }
          [s] <- toList <$> Cluster.getServers client
          Client.get client "key" `shouldThrow` (== ProtocolError (E.ServerError "Too many open connections"))
          taken `shouldReturn` 2
          readIORef (Server.failed s) >>= (`shouldNotBe` 0)

    -- memcached without TLS takes the handshake, which holds line feeds, for
    -- a command it doesn't know, or in auth-file mode for one sent before
    -- authenticating, and keeps the connection open. tls 2.0 to 2.3 read
    -- "CLIENT_ERROR" as the header of a record they can wait for.
    forM_ [ ("ERROR", UnknownOp "ERROR in reply to the TLS handshake; the port isn't serving TLS")
          , ( "CLIENT_ERROR unauthenticated"
            , BadCommand "unauthenticated in reply to the TLS handshake; the port isn't serving TLS" ) ] $
      \(reply, err) ->
        it ("throws a port's " <> C.unpack reply <> " in reply to the handshake, naming TLS, without retrying") $
          withSystemCAs $ \servers -> do
            let answer connection = do
                  request <- N.recv connection 4096
                  if C.elem '\n' request then N.sendAll connection (reply <> "\r\n") >> drain connection
                    else unless (B.null request) (answer connection)
                drain connection = N.recv connection 4096 >>= \rest -> unless (B.null rest) (drain connection)
            withListenerServing answer $ \port taken -> do
              client <- Client.newClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth]
                fastFailover { Client.optsServerSpecsToServers = servers }
              [s] <- toList <$> Cluster.getServers client
              Client.get client "key" `shouldThrow` (== ProtocolError err)
              taken `shouldReturn` 1
              readIORef (Server.failed s) `shouldReturn` 0

    -- memcached never serves TLS on a Unix socket. No pool can hold 0
    -- connections, so making the server for 127.0.0.1 would throw too.
    it "throws an ErrorCall for a Unix socket when the client is made, before making any server" $
      withSystemCAs $ \servers ->
        Client.newClient [ServerSpec "127.0.0.1" "11211" Auth.NoAuth, ServerSpec "/run/memcached.sock" "11211" Auth.NoAuth]
          Client.def { Client.optsServerSpecsToServers = servers
                     , Client.optsServerOptions = Client.defaultServerOptions { Client.soNumResources = 0 } }
          `shouldThrow` errorCall "tlsServers: memcached doesn't serve TLS on the Unix socket /run/memcached.sock"

    it "throws an IOError for a CA file that is missing or has no certificates" $ do
      Client.tlsServers Client.def { Client.tlsCAFile = Just "/nonexistent/ca.pem" } `shouldThrow` isDoesNotExistError
      Client.tlsServers Client.def { Client.tlsCAFile = Just "/dev/null" }
        `shouldThrow` (== userError "no certificates in /dev/null")

    it "throws an IOError for a client key file without a key" $ withSystemCAs $ \_ ->
      Client.tlsServers Client.def { Client.tlsClientCert = Just ("/dev/null", "/dev/null") }
        `shouldThrow` (== userError "/dev/null and /dev/null: no keys found")

  describe "ElastiCache discovery" $ do
    it "rejects an endpoint that is not a configuration endpoint" $
      isLeft (EC.parseConfigurationEndpoint "memcached://cache.example:11211") `shouldBe` True

    -- Without the "//", it used to be the default server, so discovery ran
    -- against whatever listened on 127.0.0.1:11211.
    it "rejects a configuration endpoint without //" $
      either Just (const Nothing) (EC.parseConfigurationEndpoint "memcached:mycluster.cfg.example:11211")
        `shouldBe` Just "Must begin memcached://"

    -- With this time limit, the reply reaches the length limit long before
    -- discovery could run out of time.
    forM_ [ ("whose first line never ends", C.replicate 4096 'x')
          , ("whose END line never comes", "CONFIG cluster 0 9\r\n" <> C.replicate 4096 'x' <> "\r\n")
          ] $ \(problem, bytes) ->
      it ("gives up on a config reply " <> problem) $
        withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", Repeat bytes] $ \cfg ->
          EC.newClient Client.def { Client.optsTimeout = 10 } (endpoint cfg) hour
            `shouldThrow` isBadLength

    it "discovers nodes with the config command" $
      withMockMemcached supportedVersion [MR "VA 3 f0 c1\r\nfoo\r\n"] $ \node -> do
        let config = "CONFIG cluster 0 " <> nodeList "1" [node] <> "END\r\n"
        withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR config] $ \cfg -> do
          client <- EC.newClient Client.def (endpoint cfg) hour
          Client.get client "key" `shouldReturn` Just ("foo", 0, 1)
          -- The connection's own version check, then discovery's.
          waitForRequests cfg 3 `shouldReturn`
            ["version\r\n", "version\r\n", "config get cluster\r\n"]
          -- So was the node's connection.
          mockRequests node `shouldReturn` ["version\r\n", "mg key v f c\r\n"]

    -- Engines before 1.4.14 keep the node list in a key, which discovery
    -- reads with a plain get. Like any server older than memcached 1.6.10,
    -- they are now refused before discovery sends anything. The mock has a
    -- reply left over for a request that should never come.
    it "refuses a configuration endpoint older than memcached 1.6.10" $
      withMockServer [MR "VA 3 f0 c1\r\nfoo\r\n"] $ \node -> do
        let value = "VALUE AmazonElastiCache:cluster 0 " <> nodeList "1" [node] <> "END\r\n"
        withMockServer [MR "VERSION 1.4.5\r\n", MR value, Noop] $ \cfg -> do
          timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour)
            `shouldThrow` versionRefused "VERSION 1.4.5"
          mockRequests cfg `shouldReturn` ["version\r\n"]
          mockRequests node `shouldReturn` []

    -- The client's connections to the nodes it discovers are checked too.
    it "refuses a discovered node older than memcached 1.6.10" $
      withMockServer [MR "VERSION 1.6.9\r\n", MR "HD c1\r\n"] $ \node -> do
        let config = "CONFIG cluster 0 " <> nodeList "1" [node] <> "END\r\n"
        withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR config] $ \cfg -> do
          client <- EC.newClient Client.def (endpoint cfg) hour
          Client.set client "key" injection 0 0 `shouldThrow` versionRefused "VERSION 1.6.9"
          mockRequests node `shouldReturn` ["version\r\n"]

    -- Discovery still reads the cluster key when the endpoint answers its own
    -- version request with a version before 1.4.14. An endpoint that does
    -- has passed the connection's version check, so it reported 1.6.10 or
    -- later then, as these mocks do.
    it "discovers nodes from the cluster key when discovery's version request gets one before 1.4.14" $
      withMockMemcached supportedVersion [MR "VA 3 f0 c1\r\nfoo\r\n"] $ \node -> do
        let value = "VALUE AmazonElastiCache:cluster 0 " <> nodeList "1" [node] <> "END\r\n"
        withMockMemcached supportedVersion [MR "VERSION 1.4.5\r\n", MR value] $ \cfg -> do
          client <- EC.newClient Client.def (endpoint cfg) hour
          Client.get client "key" `shouldReturn` Just ("foo", 0, 1)
          waitForRequests cfg 3 `shouldReturn`
            ["version\r\n", "version\r\n", "get AmazonElastiCache:cluster\r\n"]

    -- The version only chooses the request for the configuration. Tags, as
    -- in a version that git describe makes, don't change the choice. Here
    -- and in the tests of discovery's version reply below, the mock answers
    -- the connection's own version check, so the reply scripted first
    -- answers discovery's version request.
    forM_
      [ ("1.4.13", "get AmazonElastiCache:cluster")
      , ("1.4.14", "config get cluster")
      , ("1.6.24-15-g1a2b3c4", "config get cluster")
      ] $ \(version, request) ->
      it ("asks an endpoint at version " <> version <> " with " <> request) $
        withMockMemcached supportedVersion [MR ("VERSION " <> C.pack version <> "\r\n"), MR "ERROR\r\n", Noop] $ \cfg -> do
          timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow`
            (== DiscoveryError "Configuration endpoint replied: ERROR")
          mockRequests cfg `shouldReturn` ["version\r\n", "version\r\n", C.pack request <> "\r\n"]

    -- The version is read leniently: discovery skips the line's first 8
    -- bytes without checking them, and Data.Version.parseVersion takes a
    -- number of any length.
    forM_
      [ ("version 1.4.13", "get AmazonElastiCache:cluster")
      , ("VERSION 1.6.1234567890", "config get cluster")
      ] $ \(line, request) ->
      it ("reads the version reply " <> show line) $
        withMockMemcached supportedVersion [MR (C.pack line <> "\r\n"), MR "ERROR\r\n", Noop] $ \cfg -> do
          timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow`
            (== DiscoveryError "Configuration endpoint replied: ERROR")
          mockRequests cfg `shouldReturn` ["version\r\n", "version\r\n", C.pack request <> "\r\n"]

    -- A version reply discovery can't read is an error, as another reply it
    -- can't parse is, and discovery asks for nothing more.
    forM_
      ["ERROR", "VERSION 1.6.", "VERSION 1.6.12 extra", "VERSION 1.6.12-"] $ \line ->
      it ("rejects the version reply " <> show line) $
        withMockMemcached supportedVersion [MR (C.pack line <> "\r\n"), Noop] $ \cfg -> do
          timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow`
            (== DiscoveryError ("Unrecognized version reply: " <> line))
          mockRequests cfg `shouldReturn` ["version\r\n", "version\r\n"]

    it "reads a version of up to 64 bytes" $ do
      let versionOf n = "VERSION 1.6.12-" <> C.replicate (n - 7) 'a'
      withMockMemcached supportedVersion [MR (versionOf 64 <> "\r\n"), MR "ERROR\r\n", Noop] $ \cfg -> do
        timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow`
          (== DiscoveryError "Configuration endpoint replied: ERROR")
        mockRequests cfg `shouldReturn` ["version\r\n", "version\r\n", "config get cluster\r\n"]
      withMockMemcached supportedVersion [MR (versionOf 65 <> "\r\n"), Noop] $ \cfg -> do
        timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow`
          (== DiscoveryError ("Unrecognized version reply: " <> C.unpack (versionOf 65)))
        mockRequests cfg `shouldReturn` ["version\r\n", "version\r\n"]

    -- Reading a version of 32,000 numbers took seconds, which the time limit
    -- can't interrupt where asynchronous exceptions are masked, as in a
    -- bracket's acquire: there newClient overran optsTimeout, and with
    -- the configuration sent along with the version, it returned a client.
    -- Now discovery reads no version longer than 64 bytes, so it fails at once.
    forM_
      [ ("", id, MR longVersion)
      , (" inside mask_", mask_, MR longVersion)
      , (" as a bracket's acquire", \make -> bracket make Client.quit pure, MR longVersion)
      , ( " inside mask_ with the configuration sent along", mask_
        , MR (longVersion <> configListing "1" ["127.0.0.1|127.0.0.1|11211"]) )
      ] $ \(how, run, reply) ->
      it ("fails at once on a long version reply" <> how) $
        withMockMemcached supportedVersion [reply, Noop, Noop] $ \cfg -> do
          begin <- getMonotonicTime
          run (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow` \err ->
            "ElastiCache discovery failed: Unrecognized version reply: VERSION 1.1.1."
              `isPrefixOf` displayException (err :: MemcacheError)
          elapsed <- subtract begin <$> getMonotonicTime
          elapsed `shouldSatisfy` (< 2)
          mockRequests cfg `shouldReturn` ["version\r\n", "version\r\n"]

    -- Discovery makes memcached://<host>:<port> of each node line, so hosts
    -- such as these, whose "?" puts the port in the query, would make the
    -- node a Unix socket on this machine, of the endpoint's choosing. The
    -- third gives its URI an empty port, which a socket can't have. The
    -- fourth puts an "@" in the socket's path, and whatever parseServerSpec
    -- makes of that, the error is that the node isn't a plain host and port.
    forM_
      [ ("/var/run/docker.sock?", "Node is not a plain host and port: memcached:///var/run/docker.sock?:11211")
      , ("u:p@/x.sock?", "Node is not a plain host and port: memcached://u:p@/x.sock?:11211")
      , (":/x.sock?", "A Unix socket path takes no port: memcached://:/x.sock?:11211")
      , ("/a@b?", "Node is not a plain host and port: memcached:///a@b?:11211")
      ] $ \(host, expected) ->
      it ("won't take the node " <> C.unpack host <> " for a Unix socket") $ do
        let body = "1\n" <> host <> "|127.0.0.1|11211\n"
            config = "CONFIG cluster 0 " <> C.pack (show (B.length body)) <> "\r\n"
              <> body <> "\r\nEND\r\n"
        withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR config, Noop] $ \cfg ->
          EC.newClient Client.def (endpoint cfg) hour `shouldThrow`
            (== DiscoveryError expected)

    -- Other hosts change the node in other ways. "/" or "?" ends the host,
    -- so the port is lost. The host is what follows "@", and what comes
    -- before it is taken as credentials if it holds a user and a password.
    -- An IPv6 address loses its brackets. An empty host would be 127.0.0.1,
    -- and an empty port would fail only at the first request. A host or port
    -- with an "@" gets this error even where parseServerSpec would turn down
    -- the credentials before the "@", as it does a user or password holding
    -- a space, written %20.
    forM_
      [ ("h/x", "22122"), ("h?x", "22122"), ("u@h", "22122"), ("u:p@h", "22122"), ("[::1]", "22122")
      , ("", "11211"), ("h", ""), ("u%20:p@h", "22122"), ("u", "p%20@h")
      ] $
      \(host, port) -> do
        let node = host <> "|10.0.0.1|" <> port
        it ("won't take the node " <> show node) $
          withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR (configListing "1" [node]), Noop] $ \cfg ->
            EC.newClient Client.def (endpoint cfg) hour `shouldThrow` (== DiscoveryError
              ("Node is not a plain host and port: memcached://" <> C.unpack host <> ":" <> C.unpack port))

    -- An error reply is one line with no END line after it, and memcached
    -- keeps the connection open, as the Noop does: discovery must not wait
    -- for END. Plain memcached answers config get cluster with ERROR, as it
    -- has no config command. The outer timeout turns a hang into a failure.
    forM_ [("1.6.12", "config get cluster"), ("1.4.5", "get AmazonElastiCache:cluster")] $ \(version, request) ->
      forM_ ["ERROR", "CLIENT_ERROR bad command line format", "SERVER_ERROR out of memory"] $ \reply ->
        it ("throws at once when " <> C.unpack request <> " gets " <> reply) $
          withMockMemcached supportedVersion [MR ("VERSION " <> version <> "\r\n"), MR (C.pack reply <> "\r\n"), Noop] $ \cfg -> do
            timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow`
              (== DiscoveryError ("Configuration endpoint replied: " <> reply))
            mockRequests cfg `shouldReturn` ["version\r\n", "version\r\n", request <> "\r\n"]

    -- With no Noop the mock closes the connection after the error line, as
    -- memcached started with -o idle_timeout does to an idle connection. The
    -- error line is reported, not the closed connection.
    it "reports an error reply even when the endpoint then closes the connection" $
      withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR "ERROR\r\n"] $ \cfg ->
        timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow`
          (== DiscoveryError "Configuration endpoint replied: ERROR")

    -- A miss is END alone, so the reply's first line is also its last.
    it "reports a missing cluster key when discovery's version request gets a version before 1.4.14" $
      withMockMemcached supportedVersion [MR "VERSION 1.4.5\r\n", MR "END\r\n", Noop] $ \cfg ->
        timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow`
          (== DiscoveryError "Unrecognized number of lines: 1")

    it "fails when the options make no server for the endpoint" $
      withMockMemcached "1.6.12" [] $ \cfg -> do
        let opts = Client.def { Client.optsServerSpecsToServers = \_ _ -> pure [] }
        EC.newClient opts (endpoint cfg) hour `shouldThrow` (== DiscoveryError "No servers were found")

    -- The endpoint's text goes into these errors escaped, and cut to its
    -- first 200 characters, so that it can't break the lines of a log, and
    -- displayException doesn't escape it again.
    forM_
      [ ("an error reply", MR "SERVER_ERROR x\ESC[2J\nforged log line\r\n",
          "Configuration endpoint replied: SERVER_ERROR x\\ESC[2J\\nforged log line")
      , ("a long error reply", MR ("SERVER_ERROR " <> C.replicate 1000 'x' <> "\r\n"),
          "Configuration endpoint replied: SERVER_ERROR " <> replicate 187 'x' <> "...")
      , ("a malformed node", MR (configListing "1" ["a\ESCb|127.0.0.1|11211"]),
          "Not a valid URI: memcached://a\\ESCb:11211")
      , ("node info it can't split", MR (configListing "1" ["a|\tb"]),
          "Unrecognized components in node info: a|\\tb")
      ] $ \(what, reply, expected) ->
      it ("escapes and shortens the endpoint's text in the error for " <> what) $
        withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", reply, Noop] $ \cfg ->
          timeout 5000000 (EC.newClient Client.def (endpoint cfg) hour) `shouldThrow` \err ->
            err == DiscoveryError expected
              && displayException err == "ElastiCache discovery failed: " <> expected

    -- A config whose node line is empty, or only spaces, lists no nodes. The
    -- error says so, rather than that the line, taken as one empty entry,
    -- isn't a host, an IP address and a port.
    forM_ [("empty", []), ("only spaces", ["  "])] $ \(what, entries) ->
      it ("rejects a config whose node line is " <> what) $
        withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR (configListing "1" entries), Noop] $ \cfg ->
          EC.newClient Client.def (endpoint cfg) hour `shouldThrow`
            (== DiscoveryError "Configuration lists no nodes")

    -- Two spaces between nodes make an empty entry, as the line is split at
    -- each space. The error says that the config lists an empty node, rather
    -- than that the entry isn't a host, an IP address and a port.
    it "rejects a config that lists an empty node" $ do
      let config = configListing "1" ["a|10.0.0.1|1", "", "b|10.0.0.2|2"]
      withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR config, Noop] $ \cfg ->
        EC.newClient Client.def (endpoint cfg) hour `shouldThrow`
          (== DiscoveryError "Configuration lists an empty node")

    -- ElastiCache allows far fewer nodes in a cluster. A config reply of
    -- 300 KB can list 10,000, and discovery would make a server for each,
    -- and then the first request would wait seconds for the ring that routes
    -- keys. Discovery counts the nodes before it makes any server.
    it "takes a config listing 1,000 nodes, but not 1,001" $ do
      withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR (configListing "1" (manyNodes 1000))] $ \cfg ->
        withDiscovery Client.def $ \opts _ made -> do
          client <- EC.newClient opts (endpoint cfg) hour
          length <$> Cluster.getServers client `shouldReturn` 1000
          -- newClient called the server constructor for the endpoint and for
          -- each node. As start is never run, the refresh thread is held at
          -- its first call, for the endpoint. Wait until it gets there, so
          -- that it is killed when the test ends. Otherwise the test could end
          -- first, and the thread, not killed, would be held at that call,
          -- keeping the 1,000 servers, each with a pool whose collector thread
          -- wakes every second, until a major GC ended it, or would fail
          -- withDiscovery's check that it has ended.
          waitFor 1002 (length <$> made) `shouldReturn` 1002
      withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR (configListing "1" (manyNodes 1001)), Noop] $ \cfg ->
        withDiscovery Client.def $ \opts _ made -> do
          EC.newClient opts (endpoint cfg) hour `shouldThrow`
            (== DiscoveryError "Configuration lists 1001 nodes, over the limit of 1000")
          filter (/= [mockServerSpec cfg]) <$> made `shouldReturn` []

    -- Discovery counts the nodes before it parses any of them, so that a
    -- reply listing too many costs no parsing: the first entry here can't
    -- be parsed, and the count fails first.
    it "counts the nodes before parsing any of them" $
      withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR (configListing "1" ("bad" : manyNodes 1000)), Noop] $ \cfg ->
        EC.newClient Client.def (endpoint cfg) hour `shouldThrow`
          (== DiscoveryError "Configuration lists 1001 nodes, over the limit of 1000")

    -- A node listed twice would get a second server, which its keys would
    -- fall back to when the first is marked failed. Nodes are told apart by
    -- host and port, as a refresh does, whatever their IP addresses.
    it "rejects a config that lists a node twice" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b -> do
        let node m ip = "127.0.0.1|" <> ip <> "|" <> C.pack (show (mockPort m))
            config = configListing "1" [node a "127.0.0.1", node b "127.0.0.1", node a "10.0.0.2"]
        withMockMemcached "1.6.12" [MR "VERSION 1.6.12\r\n", MR config, Noop] $ \cfg ->
          withDiscovery Client.def $ \opts _ made -> do
            EC.newClient opts (endpoint cfg) hour `shouldThrow`
              (== DiscoveryError ("Node listed twice: 127.0.0.1:" <> show (mockPort a)))
            filter (/= [mockServerSpec cfg]) <$> made `shouldReturn` []

    -- A configuration's version is the line before its nodes. Discovery
    -- reads it without the ASCII whitespace around it, so that a line ending
    -- in CR LF, where AWS documents LF alone, reads the same, and then as
    -- decimal digits alone, of any number that fits in 64 bits.
    forM_ ["0", "007", " 12 ", "\t12\t", "12\r", "18446744073709551615"] $ \version ->
      it ("reads the configuration version " <> show version) $
        withMockMemcached "1.6.12"
            [MR "VERSION 1.6.12\r\n", MR (configListing version ["127.0.0.1|127.0.0.1|11211"])] $ \cfg -> do
          client <- EC.newClient Client.def (endpoint cfg) hour
          length <$> Cluster.getServers client `shouldReturn` 1

    -- A version with anything else in it, such as a sign, a second number, a
    -- digit outside ASCII or whitespace outside ASCII, here a no-break space
    -- in UTF-8, or one too large for 64 bits, can't be read, and the first
    -- discovery fails, as it does for a reply it can't parse. The error
    -- quotes the line, escaped.
    forM_
      [ ("", "Unrecognized configuration version")
      , ("-1", "Unrecognized configuration version: -1")
      , ("+1", "Unrecognized configuration version: +1")
      , ("1.5", "Unrecognized configuration version: 1.5")
      , ("1 2", "Unrecognized configuration version: 1 2")
      , ("0x1f", "Unrecognized configuration version: 0x1f")
      , ("\217\161", "Unrecognized configuration version: \\1633")
      , ("\194\160\&12", "Unrecognized configuration version: \\160\\&12")
      , ("18446744073709551616", "Unrecognized configuration version: 18446744073709551616")
      ] $ \(version, expected) ->
      it ("rejects the configuration version " <> show version) $
        withMockMemcached "1.6.12"
            [MR "VERSION 1.6.12\r\n", MR (configListing version ["127.0.0.1|127.0.0.1|11211"]), Noop] $ \cfg ->
          EC.newClient Client.def (endpoint cfg) hour `shouldThrow`
            (== DiscoveryError expected)

    -- When a request is never answered, discovery gives up once
    -- optsTimeout has passed. The limit is above the 750 ms default, so
    -- giving up no sooner than 1 s shows that the default was not used. The
    -- extra Noop keeps the mock reading, as an endpoint that has stopped
    -- answering would, rather than closing the connection. The first request
    -- is the connection's own version check, which the last two mocks answer
    -- without a scripted reply.
    forM_ [ ("the connection's version check", withMockServer, [], ["version\r\n"])
          , ("version", withMockMemcached "1.6.12", [], ["version\r\n", "version\r\n"])
          , ("config get cluster", withMockMemcached "1.6.12", [MR "VERSION 1.6.12\r\n"]
            , ["version\r\n", "version\r\n", "config get cluster\r\n"])
          ] $ \(request, withMock, replies, requests) ->
      it ("gives up after optsTimeout when the endpoint never answers " <> request) $
        withMock (replies ++ [Noop, Noop]) $ \cfg -> do
          start <- getMonotonicTime
          timeout 5000000 (EC.newClient Client.def { Client.optsTimeout = 1 } (endpoint cfg) hour)
            `shouldThrow` (== ClientError Timeout)
          elapsed <- subtract start <$> getMonotonicTime
          elapsed `shouldSatisfy` (>= 1)
          -- Nothing answers the last request, so wait for the mock to record it.
          waitForRequests cfg (length requests) `shouldReturn` requests

    -- The interval is in seconds. The refresh thread waits it out once the
    -- test lets it go on, then refreshes on a new connection, whose version
    -- check is the endpoint's fourth request.
    it "waits the interval, in seconds, before refreshing" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ noReplies) $ \cfg ->
      withDiscovery patient $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) 0.5
        begin <- getMonotonicTime
        start
        waitFor True ((>= 4) . length <$> mockRequests cfg) `shouldReturn` True
        elapsed <- subtract begin <$> getMonotonicTime
        elapsed `shouldSatisfy` (>= 0.5)
        take 4 <$> mockRequests cfg `shouldReturn`
          ["version\r\n", "version\r\n", "config get cluster\r\n", "version\r\n"]
        keepReachable client

    -- Each refresh opens its own connection to the endpoint, which is
    -- checked like any other. Here the endpoint reports 1.6.9 to the
    -- connections of the first two refreshes, so those refreshes fail,
    -- sending nothing but version, and the servers stay as they are. The
    -- endpoint then stops answering.
    it "keeps the servers when a refresh's connection is refused" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockServer ([supported] ++ refreshTo "1" [a]
          ++ [MR "VERSION 1.6.9\r\n", MR "VERSION 1.6.9\r\n"]
          ++ noReplies) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        start
        waitFor 6 (length <$> mockRequests cfg) `shouldReturn` 6
        mockRequests cfg `shouldReturn` ["version\r\n", "version\r\n", "config get cluster\r\n"]
          ++ replicate 3 "version\r\n"
        length <$> Cluster.getServers client `shouldReturn` 1
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]

    it "keeps discovering after a refresh fails" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a]
          -- The endpoint drops the connection and replies with garbage
          -- before a refresh succeeds. Then it lists no nodes, at a higher
          -- version, and then it stops answering.
          ++ [CloseConnection]
          ++ [MR "VERSION 1.6.12\r\n", MR "garbage\r\nEND\r\n"]
          ++ refreshTo "2" [a, b]
          ++ refreshTo "3" []
          ++ noReplies) $ \cfg ->
      -- With this time limit no refresh runs out of time on a slow machine,
      -- which would shift the replies.
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        start
        -- The first discovery and each refresh connect to the endpoint
        -- afresh, and each new connection first checks its version.
        waitFor 16 (length <$> mockRequests cfg) `shouldReturn` 16
        mockRequests cfg `shouldReturn`
          ["version\r\n", "version\r\n", "config get cluster\r\n", "version\r\n", "version\r\n"]
          ++ concat (replicate 3 ["version\r\n", "version\r\n", "config get cluster\r\n"])
          ++ ["version\r\n", "version\r\n"]
        -- The refresh after the one listing no nodes has started, so that
        -- one has been handled, and listing no nodes must not drop the
        -- servers.
        length <$> Cluster.getServers client `shouldReturn` 2
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n"]

    -- A refresh that gets an error reply throws, as the first discovery
    -- does. memcached keeps the connection open after one, as the mock does.
    -- The time limit is longer than waitFor waits, so each error reply must
    -- end its refresh at once, rather than leave it to run out of time.
    it "keeps discovering after a refresh gets an error reply" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a]
          ++ [MR "VERSION 1.6.12\r\n", MR "ERROR\r\n"]
          ++ refreshTo "2" [a, b]
          ++ [MR "VERSION 1.6.12\r\n", MR "SERVER_ERROR out of memory\r\n"]
          ++ noReplies) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        start
        -- The first discovery and each refresh connect to the endpoint
        -- afresh, and each new connection first checks its version.
        waitFor 14 (length <$> mockRequests cfg) `shouldReturn` 14
        mockRequests cfg `shouldReturn`
          concat (replicate 4 ["version\r\n", "version\r\n", "config get cluster\r\n"])
          ++ ["version\r\n", "version\r\n"]
        -- The refresh after the second error reply has started, so that one
        -- has been handled, and it may not drop the servers.
        length <$> Cluster.getServers client `shouldReturn` 2
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n"]

    -- Each connection to the endpoint gets its own replies. The first refresh
    -- gets its reply, which lists b alone at a higher version, only after the
    -- limit. Had the client waited for it, it would have dropped a, and the
    -- next refresh, which connects again, would have made a's server again.
    it "abandons a refresh slower than optsTimeout and runs the next one" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withConcurrentMockMemcached "1.6.12"
          ( refreshTo "1" [a]
          : ( MR "VERSION 1.6.12\r\n"
            : DelayMS 2000 (MR ("CONFIG cluster 0 " <> nodeList "2" [b] <> "END\r\n"))
            : noReplies )
          : refreshTo "3" [a, b]
          : repeat noReplies ) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 1 } $ \opts start made -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        begin <- getMonotonicTime
        start
        waitFor 2 (length <$> Cluster.getServers client) `shouldReturn` 2
        -- The limit is above the 750 ms default, so taking at least 1 s shows
        -- that the refresh was given the caller's limit.
        elapsed <- subtract begin <$> getMonotonicTime
        elapsed `shouldSatisfy` (>= 1)
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n"]
        -- Servers were made for a when the client was created and for b at
        -- the second refresh, and never again: a was never dropped.
        filter (/= [mockServerSpec cfg]) <$> made
          `shouldReturn` [[mockServerSpec a], [mockServerSpec b]]

    it "keeps discovering after a refresh gets no reply" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ [Noop] ++ refreshTo "2" [a, b] ++ noReplies) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 0.3 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        start
        waitFor 2 (length <$> Cluster.getServers client) `shouldReturn` 2
        -- The refresh after the one that found b gets no reply either. Once
        -- the refresh after that has sent its first request, its connection's
        -- version check, that one has run out of time, and it may not drop
        -- the servers. Each refresh connects to the endpoint afresh, and each
        -- new connection first checks its version.
        waitFor True ((>= 11) . length <$> mockRequests cfg) `shouldReturn` True
        length <$> Cluster.getServers client `shouldReturn` 2
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n"]

    -- The time limit is longer than waitFor waits, so the reply's length
    -- must end the refresh.
    it "keeps the servers when a refresh gets a config reply that never ends" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached "1.6.12" (refreshTo "1" [a]
          ++ [MR "VERSION 1.6.12\r\n", Repeat ("CONFIG cluster 0 9\r\n" <> C.replicate 4096 'x' <> "\r\n")]
          ++ noReplies) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        start
        -- The refresh after the one whose reply never ends has sent its
        -- request, so that one has ended, and it may not drop the server.
        -- Each new connection to the endpoint first checks its version.
        waitFor 8 (length <$> mockRequests cfg) `shouldReturn` 8
        mockRequests cfg `shouldReturn`
          concat (replicate 2 ["version\r\n", "version\r\n", "config get cluster\r\n"])
          ++ ["version\r\n", "version\r\n"]
        length <$> Cluster.getServers client `shouldReturn` 1
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]

    -- A refresh whose reply lists no nodes fails, rather than dropping every
    -- server, and one whose reply lists too many nodes, an empty node or a
    -- node twice, fails before making a server for any of them. Each keeps
    -- the servers, and the version they were applied at: the failed
    -- refresh's version is higher than the next refresh's, which still
    -- applies.
    forM_
      [ ("no nodes", [])
      , ("more than 1,000 nodes", manyNodes 1001)
      , ("an empty node", ["one.example|10.0.0.1|11211", "", "two.example|10.0.0.2|11211"])
      , ("a node twice", ["dup.example|10.0.0.1|11211", "dup.example|10.0.0.2|11211"])
      ] $ \(problem, nodes) ->
      it ("keeps the servers when a refresh lists " <> problem) $
        withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
        withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
        withMockMemcached "1.6.12" (refreshTo "1" [a]
            ++ [MR "VERSION 1.6.12\r\n", MR (configListing "3" nodes)]
            ++ refreshTo "2" [a, b]
            ++ noReplies) $ \cfg ->
        -- With this time limit no refresh runs out of time on a slow machine,
        -- which would shift the replies.
        withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start made -> do
          client <- EC.newClient opts (endpoint cfg) tenMs
          start
          waitFor 2 (length <$> Cluster.getServers client) `shouldReturn` 2
          -- Servers were made for a when the client was created and for b at
          -- the last refresh, and for no node of the refresh between them.
          filter (/= [mockServerSpec cfg]) <$> made
            `shouldReturn` [[mockServerSpec a], [mockServerSpec b]]

    -- A configuration's version goes up as nodes are added or removed, and a
    -- refresh applies a configuration only if its version is higher than
    -- that of the one applied last, so that a reply with an older version, as
    -- from an endpoint node that hasn't caught up yet, can't roll the servers
    -- back. A refresh whose version can't be read fails, and keeps the
    -- servers too. Here the client starts at version 9 with a and b, and the
    -- refresh lists a alone. 10 is higher than 9, though it sorts before it
    -- as text. Both ways of asking for the configuration get the check. With
    -- a reply left, b's mock waits on its connection until it closes.
    forM_ [("config get cluster", refreshTo), ("get AmazonElastiCache:cluster", keyRefreshTo)] $
      \(request, discoveryTo) ->
      forM_
        [ ("lower", "8", False), ("the same", "9", False), ("unreadable", "10x", False)
        , ("higher", "10", True) ] $ \(what, version, applies) ->
        it ((if applies then "applies a refresh whose configuration version is "
               else "keeps the servers when a refresh's configuration version is ")
             <> what <> ", asking with " <> C.unpack request) $
          withMockMemcached supportedVersion [MR "OK\r\n", MR "OK\r\n"] $ \a ->
          withMockMemcached supportedVersion [MR "OK\r\n", MR "OK\r\n"] $ \b ->
          withMockMemcached supportedVersion (discoveryTo "9" [a, b] ++ discoveryTo version [a] ++ noReplies) $ \cfg ->
          withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start made -> do
            client <- EC.newClient opts (endpoint cfg) tenMs
            Client.flush client Nothing
            start
            -- The refresh after the one that lists a alone has sent its
            -- request, so that one has been handled. Each refresh connects to
            -- the endpoint afresh, and each new connection first checks its
            -- version.
            waitFor 8 (length <$> mockRequests cfg) `shouldReturn` 8
            mockRequests cfg `shouldReturn`
              concat (replicate 2 ["version\r\n", "version\r\n", request <> "\r\n"])
              ++ ["version\r\n", "version\r\n"]
            length <$> Cluster.getServers client `shouldReturn` (if applies then 1 else 2)
            Client.flush client Nothing
            mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n", "flush_all\r\n"]
            if applies
              then waitFor 1 (mockClosed b) `shouldReturn` 1
              -- b's server is kept, with its connection.
              else mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n", "flush_all\r\n"]
            -- The refresh made no server.
            filter (/= [mockServerSpec cfg]) <$> made
              `shouldReturn` [[mockServerSpec a], [mockServerSpec b]]

    -- A refresh compares its version with that of the configuration applied
    -- last, not with that of the last one it got. The client starts at
    -- version 5, and the refreshes at 3 and then 4 are both lower: had the
    -- client kept version 3, it would have applied 4.
    it "compares a refresh's configuration version with that of the one applied last" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "5" [a] ++ refreshTo "3" [a, b] ++ refreshTo "4" [a, b] ++ noReplies) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start made -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        start
        -- The refresh after the one at version 4 has sent its request, so
        -- that one has been handled.
        waitFor 11 (length <$> mockRequests cfg) `shouldReturn` 11
        length <$> Cluster.getServers client `shouldReturn` 1
        filter (/= [mockServerSpec cfg]) <$> made `shouldReturn` [[mockServerSpec a]]

    -- The version applied last can be a refresh's as well as the first
    -- discovery's. The refresh at version 3 applies a and b, so the one at
    -- version 2 after it is older, though newer than the first discovery's:
    -- had the thread kept version 1 after applying 3, it would have rolled
    -- the servers back to a alone.
    it "compares a refresh's configuration version with that of one a refresh applied" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshTo "3" [a, b] ++ refreshTo "2" [a] ++ noReplies) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        start
        -- The refresh after the one at version 2 has sent its request, so
        -- that one has been handled.
        waitFor 11 (length <$> mockRequests cfg) `shouldReturn` 11
        length <$> Cluster.getServers client `shouldReturn` 2

    -- A refresh runs with asynchronous exceptions unmasked even when the
    -- client is made inside mask_, as in a bracket's acquire, so that its
    -- time limit can interrupt it while it computes, not only where it
    -- waits. The refresh thread calls the server constructor when it starts,
    -- for the endpoint, and at the refresh that finds b, and each call
    -- records the masking state it runs in.
    it "refreshes unmasked when the client is made inside mask_" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshTo "2" [a, b] ++ noReplies) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        me <- myThreadId
        states <- newIORef []
        let recording serverOptions specs = do
              thread <- myThreadId
              when (thread /= me) $ do
                state <- getMaskingState
                atomicModifyIORef' states (\earlier -> (state : earlier, ()))
              Client.optsServerSpecsToServers opts serverOptions specs
        client <- mask_ $
          EC.newClient opts { Client.optsServerSpecsToServers = recording } (endpoint cfg) tenMs
        start
        waitFor 2 (length <$> Cluster.getServers client) `shouldReturn` 2
        readIORef states `shouldReturn` [Unmasked, Unmasked]

    -- After the first refresh, the endpoint stops answering, so the second
    -- refresh waits for a reply, for up to 10 s. quit stops the refresh
    -- thread: that refresh is abandoned, closing its connection, and no
    -- refresh follows it.
    it "stops refreshing when the client is quit" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshTo "2" [a] ++ noReplies) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        (recording, refreshThreads) <- recordingThreads opts
        client <- EC.newClient recording (endpoint cfg) tenMs
        start
        -- The second refresh has asked for the version. Each refresh
        -- connects to the endpoint afresh, and each new connection first
        -- checks its version.
        waitFor 8 (length <$> mockRequests cfg) `shouldReturn` 8
        Client.quit client
        [thread] <- refreshThreads
        waitFor True (threadEnded thread) `shouldReturn` True
        -- The first discovery's connection, the first refresh's, and the
        -- waiting refresh's.
        waitFor 3 (mockClosed cfg) `shouldReturn` 3
        -- Ten intervals later, no refresh has followed.
        threadDelay 100000
        length <$> mockRequests cfg `shouldReturn` 8

    -- The first refresh lists b, and making b's server waits until the test
    -- lets it go on, with the refresh's connection to the endpoint back in
    -- its pool. The client is quit meanwhile. The refresh is abandoned,
    -- closing that connection, and the servers stay as they were: no refresh
    -- may replace them once quit has closed their connections.
    it "abandons a refresh in progress when the client is quit" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshTo "2" [a, b] ++ noReplies) $ \cfg -> do
        held <- newEmptyMVar
        kept <- newIORef []
        let holdB serverOptions specs = do
              when (specs == [mockServerSpec b]) $ readMVar held
              servers <- Client.optsServerSpecsToServers Client.def serverOptions specs
              atomicModifyIORef' kept (\earlier -> (servers ++ earlier, ()))
              return servers
            holding = Client.def
              { Client.optsTimeout = 10, Client.optsServerSpecsToServers = holdB }
        withDiscovery holding $ \opts start made -> do
          client <- EC.newClient opts (endpoint cfg) tenMs
          start
          waitFor True (elem [mockServerSpec b] <$> made) `shouldReturn` True
          Client.quit client
          -- The first discovery's connection, and the refresh's.
          waitFor 2 (mockClosed cfg) `shouldReturn` 2
          putMVar held ()
          threadDelay 100000
          length <$> Cluster.getServers client `shouldReturn` 1
          -- Checked last, so that every server made, the refresh thread's
          -- server for the endpoint among them, stays reachable until now,
          -- and the garbage collector can't close the refresh's connection in
          -- place of the client.
          length <$> readIORef kept `shouldReturn` 3

    -- The first refresh lists b, and making b's server waits, catching every
    -- exception, as code that catches SomeException does. So it swallows the
    -- kill that quit sends, and the refresh goes on to the swap. The flag
    -- that quit sets keeps the refresh from replacing the servers, and the
    -- thread ends.
    it "replaces no servers after quit when the server constructor catches the kill" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshTo "2" [a, b] ++ noReplies) $ \cfg -> do
        held <- newEmptyMVar
        let catchB serverOptions specs = do
              when (specs == [mockServerSpec b]) $
                void (try (readMVar held) :: IO (Either SomeException ()))
              Client.optsServerSpecsToServers Client.def serverOptions specs
            catching = Client.def
              { Client.optsTimeout = 10, Client.optsServerSpecsToServers = catchB }
        withDiscovery catching $ \opts start made -> do
          (recording, refreshThreads) <- recordingThreads opts
          client <- EC.newClient recording (endpoint cfg) tenMs
          start
          waitFor True (elem [mockServerSpec b] <$> made) `shouldReturn` True
          [thread] <- refreshThreads
          -- Quit once the refresh waits to make b's server, so that the kill
          -- reaches it there.
          waitUntilThreadBlocked thread
          Client.quit client
          waitFor True (threadEnded thread) `shouldReturn` True
          length <$> Cluster.getServers client `shouldReturn` 1

    -- Making b's server waits with asynchronous exceptions masked
    -- uninterruptibly, so that the refresh thread can't be interrupted, and
    -- the client is quit meanwhile. quit returns at once all the same, and
    -- the kill lands once the wait is over. If the thread that sends the kill
    -- runs late, the refresh reaches the swap first, and the flag stops the
    -- swap. Either way, the refresh replaces no servers, and its connection
    -- is closed.
    it "returns from quit at once while the refresh thread can't be interrupted" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshTo "2" [a, b] ++ noReplies) $ \cfg -> do
        held <- newEmptyMVar
        let holdB serverOptions specs = do
              when (specs == [mockServerSpec b]) $ uninterruptibleMask_ (readMVar held)
              Client.optsServerSpecsToServers Client.def serverOptions specs
            holding = Client.def
              { Client.optsTimeout = 10, Client.optsServerSpecsToServers = holdB }
        withDiscovery holding $ \opts start made -> do
          (recording, refreshThreads) <- recordingThreads opts
          client <- EC.newClient recording (endpoint cfg) tenMs
          start
          waitFor True (elem [mockServerSpec b] <$> made) `shouldReturn` True
          [thread] <- refreshThreads
          waitUntilThreadBlocked thread
          -- A quit that waited for the thread would wait until b's server
          -- could be made: let that happen after 3 s, so that such a quit
          -- fails the test rather than hangs it.
          release <- forkIO $ threadDelay 3000000 >> void (tryPutMVar held ())
          timeout 1000000 (Client.quit client) `shouldReturn` Just ()
          void (tryPutMVar held ())
          killThread release
          waitFor True (threadEnded thread) `shouldReturn` True
          -- The first discovery's connection, and the refresh's.
          waitFor 2 (mockClosed cfg) `shouldReturn` 2
          length <$> Cluster.getServers client `shouldReturn` 1

    -- A cluster made from the client by setServers has servers of its own,
    -- which the refresh thread doesn't replace, so quitting it leaves the
    -- thread refreshing the client's servers.
    it "keeps refreshing when a cluster made from the client by setServers is quit" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached "1.6.12" (concatMap (\n -> refreshTo (C.pack (show n)) [a]) [1 :: Int ..]) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        other <- Cluster.setServers client . Right <$> Cluster.getServers client
        start
        waitFor True ((>= 6) . length <$> mockRequests cfg) `shouldReturn` True
        Client.quit other
        -- Two more refreshes, each with three requests on a connection of its
        -- own.
        requests <- length <$> mockRequests cfg
        waitFor True ((>= requests + 6) . length <$> mockRequests cfg) `shouldReturn` True
        keepReachable client

    -- The refresh thread doesn't keep the client reachable, so it stops once
    -- the client has been garbage collected, leaving no connection to the
    -- endpoint open. Every refresh here works, and the client is used until
    -- the thread has refreshed twice.
    it "stops refreshing once the client is garbage collected" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached "1.6.12" (concatMap (\n -> refreshTo (C.pack (show n)) [a]) [1 :: Int ..]) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        (recording, refreshThreads) <- recordingThreads opts
        client <- EC.newClient recording (endpoint cfg) tenMs
        start
        waitFor True ((>= 9) . length <$> mockRequests cfg) `shouldReturn` True
        keepReachable client
        [thread] <- refreshThreads
        -- A collection while the thread swaps in servers finds the client
        -- reachable, so collect until the thread has ended.
        waitFor True (performMajorGC >> threadDelay 10000 >> threadEnded thread) `shouldReturn` True
        -- Each connection to the endpoint got three requests, and the client
        -- closed every one.
        connections <- (`div` 3) . length <$> mockRequests cfg
        waitFor connections (mockClosed cfg) `shouldReturn` connections

    -- The same when every refresh is ignored, as for a cluster that doesn't
    -- change: after a refresh that applies nothing, the thread still waits
    -- out the interval and checks that the client is reachable before the
    -- next, rather than refreshing again at once.
    it "stops refreshing once the client is garbage collected, when every refresh is ignored" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached "1.6.12" (cycle (refreshTo "1" [a])) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        (recording, refreshThreads) <- recordingThreads opts
        client <- EC.newClient recording (endpoint cfg) tenMs
        start
        waitFor True ((>= 9) . length <$> mockRequests cfg) `shouldReturn` True
        keepReachable client
        [thread] <- refreshThreads
        waitFor True (performMajorGC >> threadDelay 10000 >> threadEnded thread) `shouldReturn` True
        connections <- (`div` 3) . length <$> mockRequests cfg
        waitFor connections (mockClosed cfg) `shouldReturn` connections

    it "keeps the connections of nodes still listed" $
      withMockMemcached supportedVersion [MR "OK\r\n", MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      -- Listing b first checks that servers are matched by host and port.
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshTo "2" [b, a] ++ noReplies) $ \cfg ->
      -- With this time limit no refresh runs out of time on a slow machine,
      -- which would shift the replies.
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        Client.flush client Nothing
        start
        waitFor 2 (length <$> Cluster.getServers client) `shouldReturn` 2
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n"]
        -- a's mock serves one connection at a time, so with the first still
        -- open, both flushes went over it.
        mockClosed a `shouldReturn` 0

    -- ElastiCache lists a node it has replaced with the same host and port
    -- and a new IP address. The node's connections may lead to the node it
    -- replaced, so they must be closed, though the node keeps its server.
    it "closes the connections of a node whose IP address changes" $
      withMockMemcached supportedVersion [MR "OK\r\n", MR "OK\r\n"] $ \a ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshToAt "2" "10.0.0.2" [a] ++ noReplies) $ \cfg ->
      -- With this time limit no refresh runs out of time on a slow machine,
      -- which would shift the replies.
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        [original] <- toList <$> Cluster.getServers client
        Client.flush client Nothing
        start
        waitFor 1 (mockClosed a) `shouldReturn` 1
        [kept] <- toList <$> Cluster.getServers client
        -- The same server, so the same failure state.
        (Server.failed kept == Server.failed original) `shouldBe` True
        Client.flush client Nothing
        -- The second flush went over a new connection, which checked the
        -- version again.
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n", "version\r\n", "flush_all\r\n"]

    -- a answers the flush late, so the refresh that lists a with a new IP
    -- address runs while the flush is still using a's connection. With a
    -- reply left, a's mock then waits on that connection until it closes.
    it "closes a connection in use by a node whose IP address changes once its request finishes" $
      withMockMemcached supportedVersion [DelayMS 300 (MR "OK\r\n"), MR "OK\r\n"] $ \a ->
      withMockMemcached "1.6.12" (refreshTo "1" [a] ++ refreshToAt "2" "10.0.0.2" [a] ++ noReplies) $ \cfg ->
      -- With this time limit no refresh runs out of time on a slow machine,
      -- which would shift the replies.
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        flushing <- async $ Client.flush client Nothing
        waitForRequests a 2 `shouldReturn` ["version\r\n", "flush_all\r\n"]
        start
        -- The refresh after the one that lists the new IP address has sent
        -- its request, so that one has been handled. Each refresh connects
        -- to the endpoint afresh, and each new connection first checks its
        -- version.
        waitFor 8 (length <$> mockRequests cfg) `shouldReturn` 8
        -- The flush isn't interrupted: it gets a's reply.
        wait flushing
        waitFor 1 (mockClosed a) `shouldReturn` 1
        -- The refresh thread stops once the client has been garbage
        -- collected, so keep the client reachable until the refreshes are
        -- done.
        keepReachable client

    -- The endpoint's name leads to one of the nodes, so once ElastiCache
    -- replaces that node, a connection to the endpoint made before then may
    -- get no reply. Each connection to the endpoint gets its own replies: the
    -- first refresh's connection, which gets the same configuration again,
    -- stops answering once that refresh is done, and the next connection
    -- lists a with a new IP address, at a higher version. The time limit is
    -- longer than waitFor waits, so a refresh that took the first refresh's
    -- connection again would close a's connection too late.
    it "connects to the endpoint afresh for each refresh" $
      withMockMemcached supportedVersion [MR "OK\r\n", MR "OK\r\n"] $ \a ->
      withConcurrentMockMemcached "1.6.12"
          ( refreshTo "1" [a]
          : (refreshTo "1" [a] ++ noReplies)
          : (refreshToAt "2" "10.0.0.2" [a] ++ noReplies)
          : repeat noReplies ) $ \cfg ->
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        Client.flush client Nothing
        start
        waitFor 1 (mockClosed a) `shouldReturn` 1
        -- The client closed the connections of both refreshes once they were
        -- done, rather than leave them open.
        waitFor 2 (mockClosed cfg) `shouldReturn` 2
        -- The refresh thread stops once the client has been garbage
        -- collected, so keep the client reachable until the refreshes are
        -- done.
        keepReachable client

    -- Making b's server fails, so the first refresh fails after it has read
    -- the endpoint's reply, with the connection back in the pool. The
    -- refresh must close it all the same. Each connection to the endpoint
    -- gets its own replies, and that one gets no more, so a refresh that
    -- took it again would wait on it for longer than waitFor waits.
    it "closes its connection to the endpoint when a refresh fails to make a server" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withConcurrentMockMemcached "1.6.12"
          ( refreshTo "1" [a]
          : (refreshTo "2" [a, b] ++ noReplies)
          : repeat noReplies ) $ \cfg -> do
        let failForB serverOptions specs
              | specs == [mockServerSpec b] = ioError (userError "no server for b")
              | otherwise = Client.optsServerSpecsToServers Client.def serverOptions specs
            failing = Client.def
              { Client.optsTimeout = 10, Client.optsServerSpecsToServers = failForB }
        withDiscovery failing $ \opts start made -> do
          client <- EC.newClient opts (endpoint cfg) tenMs
          start
          waitFor 1 (mockClosed cfg) `shouldReturn` 1
          -- The refresh failed at b's server, and kept a's.
          filter (/= [mockServerSpec cfg]) <$> made
            `shouldReturn` [[mockServerSpec a], [mockServerSpec b]]
          length <$> Cluster.getServers client `shouldReturn` 1

    -- A configuration that fails to apply, as making b's server fails here
    -- the first time, doesn't count as applied: the version applied last
    -- stays 1, so the next refresh, which gets the same configuration at the
    -- same version, 2, applies it. Each connection to the endpoint gets its
    -- own replies.
    it "tries a configuration again at the same version after making a server fails" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withConcurrentMockMemcached "1.6.12"
          ( refreshTo "1" [a]
          : (refreshTo "2" [a, b] ++ noReplies)
          : (refreshTo "2" [a, b] ++ noReplies)
          : repeat noReplies ) $ \cfg -> do
        failedOnce <- newIORef False
        let failForBOnce serverOptions specs = do
              failNow <- if specs == [mockServerSpec b]
                then atomicModifyIORef' failedOnce (\failed -> (True, not failed))
                else pure False
              if failNow
                then ioError (userError "no server for b")
                else Client.optsServerSpecsToServers Client.def serverOptions specs
            failing = Client.def
              { Client.optsTimeout = 10, Client.optsServerSpecsToServers = failForBOnce }
        withDiscovery failing $ \opts start made -> do
          client <- EC.newClient opts (endpoint cfg) tenMs
          start
          waitFor 2 (length <$> Cluster.getServers client) `shouldReturn` 2
          -- b's server was made at both refreshes, as the first failed.
          filter (/= [mockServerSpec cfg]) <$> made
            `shouldReturn` [[mockServerSpec a], [mockServerSpec b], [mockServerSpec b]]

    -- The order breaks ties on the ketama ring. Discovery used to sort the
    -- servers by sid, so both the first discovery and the refresh list the
    -- node with the higher sid first.
    it "keeps the servers in the order discovery lists them in" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \c -> do
        -- Discovery makes its servers from the same specs, so with these
        -- sids. Each is read from a cluster of its own, which can't sort it.
        let sidOf m = map Server.sid . toList
              <$> (Cluster.getServers =<< Cluster.newCluster [mockServerSpec m] Client.def)
        [sidA] <- sidOf a
        [sidB] <- sidOf b
        let (hi, lo) = if sidA > sidB then (a, b) else (b, a)
        withMockMemcached "1.6.12" (refreshTo "1" [hi, lo] ++ refreshTo "2" [hi, lo, c] ++ noReplies) $ \cfg ->
          -- With this time limit no refresh runs out of time on a slow
          -- machine, which would shift the replies.
          withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
            client <- EC.newClient opts (endpoint cfg) tenMs
            let ports = map Server.serverPort . toList <$> Cluster.getServers client
                portsOf = map (show . mockPort)
            ports `shouldReturn` portsOf [hi, lo]
            start
            waitFor 3 (length <$> ports) `shouldReturn` 3
            ports `shouldReturn` portsOf [hi, lo, c]

    -- The first refresh adds b, the second fails, and the third lists a and b
    -- again, at a higher version, so that it is applied.
    it "reuses the servers of known nodes after a refresh fails" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a]
          ++ refreshTo "2" [a, b]
          ++ [CloseConnection]
          ++ refreshTo "3" [a, b]
          ++ noReplies) $ \cfg ->
      -- With this time limit no refresh runs out of time on a slow machine,
      -- which would shift the replies.
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start made -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        start
        -- The refresh after the third has sent its request, so the third has
        -- been handled. Each refresh connects to the endpoint afresh, and
        -- each new connection first checks its version.
        waitFor 13 (length <$> mockRequests cfg) `shouldReturn` 13
        mockRequests cfg `shouldReturn`
          concat (replicate 2 ["version\r\n", "version\r\n", "config get cluster\r\n"])
          ++ ["version\r\n", "version\r\n", "version\r\n", "version\r\n", "config get cluster\r\n"]
          ++ ["version\r\n", "version\r\n"]
        -- Servers were made for a when the client was created and for b at
        -- the first refresh, and never again: the failed refresh kept the
        -- nodes the thread knew.
        filter (/= [mockServerSpec cfg]) <$> made
          `shouldReturn` [[mockServerSpec a], [mockServerSpec b]]
        length <$> Cluster.getServers client `shouldReturn` 2
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n"]
        mockRequests b `shouldReturn` ["version\r\n", "flush_all\r\n"]

    it "closes the connections of nodes no longer listed" $
      withMockMemcached supportedVersion [MR "OK\r\n", MR "OK\r\n"] $ \a ->
      -- With a reply left, b's mock waits on its connection until it closes.
      withMockMemcached supportedVersion [MR "OK\r\n", MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a, b] ++ refreshTo "2" [a] ++ noReplies) $ \cfg ->
      -- With this time limit no refresh runs out of time on a slow machine,
      -- which would shift the replies.
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start made -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        Client.flush client Nothing
        initial <- Cluster.getServers client
        start
        waitFor 1 (length <$> Cluster.getServers client) `shouldReturn` 1
        waitFor 1 (mockClosed b) `shouldReturn` 1
        Client.flush client Nothing
        mockRequests a `shouldReturn` ["version\r\n", "flush_all\r\n", "flush_all\r\n"]
        mockClosed a `shouldReturn` 0
        -- The client made the servers of the two nodes it found one at a
        -- time, and the refresh made none. The other calls are for the
        -- endpoint.
        filter (/= [mockServerSpec cfg]) <$> made
          `shouldReturn` [[mockServerSpec a], [mockServerSpec b]]
        -- Checked last so that b's old server stays reachable until now, and
        -- the garbage collector cannot close its connection in place of the
        -- client.
        length initial `shouldBe` 2

    -- b answers the flush late, so the refresh that drops b runs while the
    -- flush is still using b's connection. With a reply left, b's mock then
    -- waits on that connection until it closes.
    it "closes a connection in use by a node no longer listed once its request finishes" $
      withMockMemcached supportedVersion [MR "OK\r\n"] $ \a ->
      withMockMemcached supportedVersion [DelayMS 300 (MR "OK\r\n"), MR "OK\r\n"] $ \b ->
      withMockMemcached "1.6.12" (refreshTo "1" [a, b] ++ refreshTo "2" [a] ++ noReplies) $ \cfg ->
      -- With this time limit no refresh runs out of time on a slow machine,
      -- which would shift the replies.
      withDiscovery Client.def { Client.optsTimeout = 10 } $ \opts start _ -> do
        client <- EC.newClient opts (endpoint cfg) tenMs
        initial <- Cluster.getServers client
        flushing <- async $ Client.flush client Nothing
        waitForRequests b 2 `shouldReturn` ["version\r\n", "flush_all\r\n"]
        start
        waitFor 1 (length <$> Cluster.getServers client) `shouldReturn` 1
        -- The flush isn't interrupted: it gets b's reply.
        wait flushing
        waitFor 1 (mockClosed b) `shouldReturn` 1
        -- Checked last, as in the test above.
        length initial `shouldBe` 2

  routingSpec

  where
    recvResponseFrom bytes =
      bracket
      (N.socketPair N.AF_UNIX N.Stream 0)
      (\(left, right) -> N.close left >> N.close right) $ \(left, right) -> do
      connection <- newConnection left
      _ <- forkIO $ N.sendAll right bytes
      recvResponse connection
    wire key = either (error . show) id (encodeKey key)
    isInvalidKey (ClientError (InvalidKey _)) = True
    isInvalidKey _ = False
    isInvalidArgument (ClientError (InvalidArgument _)) = True
    isInvalidArgument _ = False
    isInvalidAuthentication (ClientError (InvalidAuthentication _)) = True
    isInvalidAuthentication _ = False
    isServerError (ProtocolError (E.ServerError _)) = True
    isServerError _ = False
    isBadCommand (ProtocolError (E.BadCommand _)) = True
    isBadCommand _ = False
    isUnexpectedEOF (ProtocolError (UnexpectedEOF _)) = True
    isUnexpectedEOF _ = False
    isBadLength (ProtocolError (BadLength _)) = True
    isBadLength _ = False
    isUnknownOp (ProtocolError (UnknownOp _)) = True
    isUnknownOp _ = False
    isUnknownStatus (ProtocolError (UnknownStatus _)) = True
    isUnknownStatus _ = False
    isUnknownPkt (ProtocolError (UnknownPkt _)) = True
    isUnknownPkt _ = False
    isUnexpectedResponse (ProtocolError (UnexpectedResponse _)) = True
    isUnexpectedResponse _ = False
    closePair (left, right) = N.close left >> N.close right
    -- How many times a get is tried against a server that drops every
    -- connection. The server must then be marked dead. A get still retrying
    -- after 5 s fails the test, naming the retries, rather than hanging it.
    -- Each attempt opens a new connection, which checks the version first.
    attempts opts = withServerAndClientOpts opts (replicate 5 CloseConnection) $ \server client -> do
      ended <- timeout 5000000 (Client.get client "key" `shouldThrow` isUnexpectedEOF)
      case ended of
        Just () -> pure ()
        Nothing -> expectationFailure $ "still retrying after 5 s, with optsServerRetries = "
          <> show (Client.optsServerRetries opts)
      Client.get client "key" `shouldThrow` (== ClientError NoServersReady)
      requests <- mockRequests server
      let tries = length requests `div` 2
      requests `shouldBe` concat (replicate tries ["version\r\n", "mg key v f c\r\n"])
      return tries
    allStats [(_, [ ("curr_items", "2"), ("rusage_user", "0.1 0.2") ])] = True
    allStats _ = False
    expectedAuthRequests = "version\r\nset auth 0 0 9\r\nuser pass\r\n"
    -- A server in auth-file mode rejects the client's first version request,
    -- then accepts its credentials.
    authExchange = [MR "CLIENT_ERROR unauthenticated\r\n", MR "STORED\r\n"]
    authRequests = ["version\r\n", "set auth 0 0 9\r\nuser pass\r\n"]
    withCredentials server = (mockServerSpec server) { ssAuth = Auth.Auth "user" "pass" }
    supported = MR ("VERSION " <> supportedVersion <> "\r\n")
    -- memcached at its connection limit sends a new connection this line and
    -- closes it, without waiting for a request. The mock waits for the
    -- client's first request, the version check or the auth probe, so that
    -- the client never writes to a connection already closed, which can fail
    -- the write instead.
    atLimit = ReplyThenClose "ERROR Too many open connections\r\n"
    -- Versions as memcached reports them, with Ubuntu's suffix and a
    -- release candidate's; 1.10.0 and 1.6.9 catch comparing them as text.
    oldVersions =
      ["1.6.9", "1.5.22", "1.4.25", "1.6.0", "1.4.25 Ubuntu", "1.6.9-rc1", "0.10.10"]
    newVersions =
      ["1.6.10", "1.6.14", "1.6.24", "1.6.100", "1.7.0", "1.10.0", "2.0.0", "1.6.10-rc1", "1.6.24 Ubuntu"]
    unreadableReplies =
      [ "VERSION", "VERSION 1.6", "VERSION 1.6.x", "VERSION v1.6.24", "VERSION 1..6.24"
      , "VERSION 1.6.+10", "VERSION -1.6.24", "HD", "END" ]
    -- The operations that send a value, each storing one that would run as
    -- a command on a server older than 1.6.10.
    valueOps :: [(String, Client.Client -> IO ())]
    valueOps =
      [ ("set",     \c -> void $ Client.set c "key" injection 0 0)
      , ("add",     \c -> void $ Client.add c "key" injection 0 0)
      , ("replace", \c -> void $ Client.replace c "key" injection 0 0 Nothing)
      , ("cas",     \c -> void $ Client.cas c "key" injection 0 0 1)
      , ("append",  \c -> void $ Client.append c "key" injection Nothing)
      , ("prepend", \c -> void $ Client.prepend c "key" injection Nothing)
      ]
    -- The batch operations, which pipeline their requests.
    batchOps :: [(String, Client.Client -> IO ())]
    batchOps =
      [ ("setMany",    \c -> void $ Client.setMany c [("key", injection, 0, 0)])
      , ("deleteMany", \c -> Client.deleteMany c ["key", "other"])
      , ("getMany",    \c -> void $ Client.getMany c ["key", "other"])
      ]
    injection :: B.ByteString
    injection = "set injected 0 0 3\r\nbad"
    fastFailover = Client.def { Client.optsRetryDelay = 0.01, Client.optsDeadTimeout = 60 }
    -- One attempt per operation, and a server it marks dead is used again at once.
    oneAttempt = Client.def { Client.optsServerRetries = 0, Client.optsDeadTimeout = 0 }
    -- A pool of one connection to each server, for tests in which a request
    -- waits for the connection another holds.
    oneConnection opts =
      opts { Client.optsServerOptions = Client.defaultServerOptions { Client.soNumResources = 1 } }
    -- 300 keys, more than a batch holds: a batch of 256, then one of 44.
    batchKeys = [C.pack ("key" <> show i) | i <- [0 .. 299 :: Int]]
    -- The requests with the version checks moved to the front. The mock may
    -- read a new connection's check before the last requests on the old one,
    -- so its place varies.
    checksFirst requests = filter (== "version\r\n") requests ++ filter (/= "version\r\n") requests
    -- Where each batch ended among the requests the mock received: the
    -- positions of the mn requests.
    batchEnds requests = [i | (i, "mn\r\n") <- zip [0 :: Int ..] requests]
    -- The operations whose request mustn't be sent twice, each with a
    -- successful reply the mock would give a retry.
    sentOnce :: [(String, B.ByteString, Client.Client -> IO ())]
    sentOnce =
      [ ("an increment", "VA 1 c5\r\n6\r\n", \c -> void (Client.increment c "key" 1 (Just (0, 0)) Nothing))
      , ("a decrement", "VA 1 c5\r\n4\r\n", \c -> void (Client.decrement c "key" 1 (Just (0, 0)) Nothing))
      , ("an append", "HD c5\r\n", \c -> void (Client.append c "key" "v" Nothing))
      , ("a prepend", "HD c5\r\n", \c -> void (Client.prepend c "key" "v" Nothing))
      , ("an append with a version", "HD c5\r\n", \c -> void (Client.append c "key" "v" (Just 9)))
      , ("a prepend with a version", "HD c5\r\n", \c -> void (Client.prepend c "key" "v" (Just 9)))
      , ("an add", "HD c5\r\n", \c -> void (Client.add c "key" "v" 0 0))
      , ("a delete", "HD\r\n", \c -> void (Client.delete c "key" Nothing))
      , ("a cas", "HD c5\r\n", \c -> void (Client.cas c "key" "v" 0 0 9))
      , ("a cas with version 0", "HD c5\r\n", \c -> void (Client.cas c "key" "v" 0 0 0))
      , ("a replace with a version", "HD c5\r\n", \c -> void (Client.replace c "key" "v" 0 0 (Just 9)))
      , ("a replace with version 0", "HD c5\r\n", \c -> void (Client.replace c "key" "v" 0 0 (Just 0)))
      ]
    -- The operations whose request can be sent again, each with a reply the
    -- mock gives the retry, and a check of the result.
    sentAgain :: [(String, B.ByteString, Client.Client -> Expectation)]
    sentAgain =
      [ ("a get", "VA 1 c5\r\nv\r\n", \c -> Client.get c "key" `shouldReturn` Just ("v", 0, 5))
      , ("a get-and-touch", "VA 1 c5\r\nv\r\n", \c -> Client.gat c "key" 0 `shouldReturn` Just ("v", 0, 5))
      , ("a touch", "HD c5\r\n", \c -> Client.touch c "key" 0 `shouldReturn` Just 5)
      , ("a set", "HD c5\r\n", \c -> Client.set c "key" "v" 0 0 `shouldReturn` 5)
      , ("a replace without a version", "HD c5\r\n", \c -> Client.replace c "key" "v" 0 0 Nothing `shouldReturn` Just 5)
      , ("a getMany batch", "VA 1 c5 O0\r\nv\r\nMN\r\n", \c -> Client.getMany c ["key"] `shouldReturn` [("key", ("v", 0, 5))])
      , ("a setMany batch", "HD c5 O0\r\nMN\r\n", \c -> Client.setMany c [("key", "v", 0, 0)] `shouldReturn` [("key", 5)])
      , ("a deleteMany batch", "HD O0\r\nMN\r\n", \c -> Client.deleteMany c ["key"])
      , ("a version request", "VERSION 1.6.24\r\n", \c -> Client.version c `shouldReturn` "1.6.24")
      , ("a flush", "OK\r\n", (`Client.flush` Nothing))
      , ("a stats request", "STAT pid 1\r\nEND\r\n", \c -> map snd <$> Client.stats c Nothing `shouldReturn` [[("pid", "1")]])
      ]
    -- A get and an increment, each with the mock's reply to it.
    getOnce = (\c -> Client.get c "key" `shouldReturn` Just ("v", 0, 5), "VA 1 c5\r\nv\r\n")
    incrementOnce = (\c -> Client.increment c "key" 1 (Just (0, 0)) Nothing `shouldReturn` Just (6, 5), "VA 1 c5\r\n6\r\n")
    loopbackAddress = N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1))
    -- Run a test with a fresh path for a Unix socket, or mark it pending
    -- where there are no Unix sockets.
    withUnixSocketPath test
      | N.isUnixDomainSocketAvailable = withSocketPath test
      | otherwise = pendingWith "Unix sockets are unavailable"
    -- Long enough to read a stats reply of hundreds of thousands of lines.
    slowStats opts = opts { Client.optsTimeout = 10 }
    -- What @stats conns@ reports for one client connection at its longest,
    -- 240 bytes: a five-digit descriptor, a server listening on a Unix socket
    -- at a 107-byte path (the longest memcached takes), the longest state name
    -- and a ten-digit idle time. Over TCP the longest take 224 bytes.
    connStats = "STAT 65535:addr ?:<AF 0>\r\nSTAT 65535:listen_addr unix:" <> C.replicate 107 'p'
      <> "\r\nSTAT 65535:state conn_io_pending\r\nSTAT 65535:secs_since_last_cmd 2147483647\r\n"
    fst3 (value, _, _) = value
    localhostSpec server = ServerSpec "localhost" (show (mockPort server))
    -- Each attempt has 10 s, so that even on a slow machine one is unlikely
    -- to run out of time after using up a mock's reply.
    patient = Client.def { Client.optsTimeout = 10 }
    hour = 3600
    tenMs = 0.01
    -- The endpoint check only looks for ".cfg" somewhere in the URI, so put it
    -- in the path and keep the host a plain loopback address.
    endpoint cfg = either error id $
      EC.parseConfigurationEndpoint ("memcached://127.0.0.1:" <> show (mockPort cfg) <> "/x.cfg")
    -- A config reply body with the given version line, listing the given
    -- nodes, from its length line onwards.
    nodeList version = nodeListAt version "127.0.0.1"
    -- The same, giving each node the IP address @ip@.
    nodeListAt version ip nodes =
      let node n = "127.0.0.1|" <> ip <> "|" <> C.pack (show (mockPort n))
          body = version <> "\n" <> C.unwords (map node nodes) <> "\n"
      in C.pack (show (B.length body)) <> "\r\n" <> body <> "\r\n"
    -- A version reply of 32,000 numbers, 64,009 bytes long.
    longVersion = "VERSION " <> C.intercalate "." (replicate 32000 "1") <> "\r\n"
    -- Node entries for n nodes, each with a name of its own.
    manyNodes n = ["node" <> C.pack (show i) <> ".example|10.0.0.1|11211" | i <- [1 .. n :: Int]]
    -- A config reply with the given version line, listing the given node
    -- entries, each host|IP|port.
    configListing version entries =
      let body = version <> "\n" <> C.unwords entries <> "\n"
      in "CONFIG cluster 0 " <> C.pack (show (B.length body)) <> "\r\n" <> body <> "\r\nEND\r\n"
    -- The config endpoint's replies to one discovery of the given nodes, with
    -- the given version line, whether it creates a client or refreshes one.
    refreshTo version = refreshToAt version "127.0.0.1"
    refreshToAt version ip nodes =
      [MR "VERSION 1.6.12\r\n", MR ("CONFIG cluster 0 " <> nodeListAt version ip nodes <> "END\r\n")]
    -- The same from an endpoint that reports a version before 1.4.14 to
    -- discovery's version request, so that discovery reads the cluster key.
    keyRefreshTo version nodes =
      [ MR "VERSION 1.4.5\r\n"
      , MR ("VALUE AmazonElastiCache:cluster 0 " <> nodeList version nodes <> "END\r\n") ]
    -- What the endpoint does once a test's script is done: it reads requests
    -- and never answers. A mock that stopped listening instead would give
    -- its port back while the refresh thread, which can run until the test
    -- ends, still connects to it every interval. Another process running
    -- the tests could then get that port for a mock of its own, and the
    -- thread would take that mock's replies.
    noReplies = repeat Noop
    -- Options whose server constructor records each thread but the caller's
    -- that calls it, as the refresh thread does when it starts, and an
    -- action that lists those threads.
    recordingThreads opts = do
      me <- myThreadId
      threads <- newIORef []
      let recording serverOptions specs = do
            thread <- myThreadId
            when (thread /= me) $ atomicModifyIORef' threads (\earlier -> (thread : earlier, ()))
            Client.optsServerSpecsToServers opts serverOptions specs
      return (opts { Client.optsServerSpecsToServers = recording }, nub <$> readIORef threads)
    threadEnded thread = (`elem` [ThreadFinished, ThreadDied]) <$> threadStatus thread

-- | Run an action with a client connected to a fresh mock server, which
-- reports 'supportedVersion' to each connection's version check.
withClient :: [MockResponse] -> (Client.Client -> IO a) -> IO a
withClient responses action = withServerAndClient responses (const action)

withServerAndClient :: [MockResponse] -> (MockServer -> Client.Client -> IO a) -> IO a
withServerAndClient = withServerAndClientOpts Client.def

withServerAndClientOpts
  :: Client.Options -> [MockResponse] -> (MockServer -> Client.Client -> IO a) -> IO a
withServerAndClientOpts opts responses action = withMockMemcached supportedVersion responses $ \server ->
  bracket (Client.newClient [mockServerSpec server] opts) keepReachable (action server)

-- | The version that mock servers report unless a test says otherwise: one
-- the client accepts.
supportedVersion :: B.ByteString
supportedVersion = "1.6.24"

-- | Whether an exception is the client refusing a server that answered its
-- version check with the given reply: 'UnknownOp', with a message that quotes
-- the reply and names the minimum version.
versionRefused :: B.ByteString -> MemcacheError -> Bool
versionRefused reply (ProtocolError (UnknownOp message)) =
  show reply `isInfixOf` message && "1.6.10 or later" `isInfixOf` message
versionRefused _ _ = False

-- | Use the client, so it stays reachable until this point: otherwise the
-- pool's finalizers could close its connections while a test is checking that
-- 'Client.quit' closed them, and an ElastiCache client's refresh thread could
-- stop before the refreshes a test waits for.
keepReachable :: Client.Client -> IO ()
keepReachable = Cluster.getServers >=> mapM_ (readIORef . Server.failed)

-- | Get @"key"@ from the mock with a new client.
getFromNewClient :: MockServer -> IO (Maybe (Client.Value, Client.Flags, Client.Version))
getFromNewClient server = do
  client <- Client.newClient [mockServerSpec server] Client.def
  Client.get client "key"

-- | Run an action with a client for two mock servers that routes keys starting
-- with @a@ to the first and all other keys to the second, so a test knows which
-- server sees which key.
withTwoServerClient
  :: [MockResponse] -> [MockResponse]
  -> (MockServer -> MockServer -> Client.Client -> IO a) -> IO a
withTwoServerClient as bs action =
  withMockMemcached supportedVersion as $ \a ->
  withMockMemcached supportedVersion bs $ \b ->
    clientFor Client.def [("a", a), ("b", b)] >>= action a b

-- | Like 'withTwoServerClient', but the client is made with the given options
-- and has a connection open to each server, on which 'Client.getMany' can send
-- them their batches at the same time.
withTwoConnectedServers
  :: Client.Options -> [MockResponse] -> [MockResponse]
  -> (MockServer -> MockServer -> Client.Client -> IO a) -> IO a
withTwoConnectedServers opts as bs action =
  withMockMemcached supportedVersion as $ \a ->
  withMockMemcached supportedVersion bs $ \b -> do
    client <- clientFor opts [("a", a), ("b", b)]
    connectTo client [a, b]
    action a b client

-- | Make the client's sockets take only about 200 KB that a server doesn't
-- read, instead of some megabytes.
smallBuffers :: Client.Options -> Client.Options
smallBuffers opts = opts { Client.optsServerSpecsToServers = mapM . Server.newServerWith connect }
  where connect s = N.setSocketOption s N.SendBuffer 4096 >> newConnection s

-- | Ways to connect to a server, and how to name each in an example.
waysToConnect :: [(String, N.Socket -> IO Connection)]
waysToConnect = [("", newConnection), (", when connections give a line at a time", lineByLine)]

-- | A connection that gives a whole line at a time, as TLS gives a record, but
-- that takes more than that from the socket.
lineByLine :: N.Socket -> IO Connection
lineByLine s = do
  gathered <- newIORef B.empty
  let hasLine = B.elem 10 <$> readIORef gathered
      gather = do
        held <- hasLine
        if held then return (0, True) else do
          bytes <- N.recv s 4096
          modifyIORef' gathered (<> bytes)
          whole <- (B.null bytes ||) <$> hasLine
          return (B.length bytes, whole)
      line = do
        (_, whole) <- gather
        if not whole then line else do
          held <- readIORef gathered
          let (given, rest) = B.splitAt (maybe (B.length held) (+ 1) (B.elemIndex 10 held)) held
          given <$ writeIORef gathered rest
  newConnectionWith s Transport
    { transportSend = N.sendAll s . B.concat, transportRecv = const line
    , transportPending = hasLine, transportGather = gather, transportClose = N.close s }

-- | A client that sends each key to the server whose name starts it.
clientFor :: Client.Options -> [(B.ByteString, MockServer)] -> IO Client.Client
clientFor opts mocks = Client.newClient (map (mockServerSpec . snd) mocks) opts
  { Client.optsGetServerForKey = \cluster key ->
      let ports = [show (mockPort mock) | (name, mock) <- mocks, name `B.isPrefixOf` key]
      in find ((`elem` ports) . Server.serverPort) <$> Cluster.getServers cluster }

-- | Open one of the client's connections to each of the given servers.
connectTo :: Client.Client -> [MockServer] -> IO ()
connectTo client mocks = withConnectionsTo client mocks (return ())

-- | Run an action that holds one of the client's connections to each of the
-- given servers.
withConnectionsTo :: Client.Client -> [MockServer] -> IO a -> IO a
withConnectionsTo client mocks action = do
  servers <- toList <$> Cluster.getServers client
  foldr (\s rest -> Server.withSocket s (const rest)) action
    [s | s <- servers, Server.serverPort s `elem` map (show . mockPort) mocks]

-- | The ports of the client's servers that are marked dead.
deadPorts :: Client.Client -> IO [N.PortNumber]
deadPorts client = do
  dead <- filterM (fmap (/= 0) . readIORef . Server.failed) . toList =<< Cluster.getServers client
  return (map (read . Server.serverPort) dead)

-- | Like 'withTwoServerClient', but the client gives both servers the same
-- sid, as two servers whose hosts and ports hash alike would have. The router
-- tells the servers apart by their ports.
withSameSidClient
  :: [MockResponse] -> [MockResponse]
  -> (MockServer -> MockServer -> Client.Client -> IO a) -> IO a
withSameSidClient as bs action =
  withMockMemcached supportedVersion as $ \a ->
  withMockMemcached supportedVersion bs $ \b -> do
    let sameSid opts specs = map (\s -> s { Server.sid = 0 }) <$> mapM (Server.newServerDefault opts) specs
        route cluster key =
          let port = show (mockPort (if "a" `B.isPrefixOf` key then a else b))
          in find ((== port) . Server.serverPort) <$> Cluster.getServers cluster
    client <- Client.newClient [mockServerSpec a, mockServerSpec b]
      Client.def { Client.optsServerSpecsToServers = sameSid, Client.optsGetServerForKey = route }
    action a b client

-- | Like 'withSameSidClient', but the servers keep their sids and share one
-- 'Server.failed' IORef, as a custom @optsServerSpecsToServers@ can make them.
withSharedFailedClient
  :: [MockResponse] -> [MockResponse]
  -> (MockServer -> MockServer -> Client.Client -> IO a) -> IO a
withSharedFailedClient as bs action =
  withMockMemcached supportedVersion as $ \a ->
  withMockMemcached supportedVersion bs $ \b -> do
    let sharedFailed opts specs = do
          shared <- newIORef 0
          map (\s -> s { Server.failed = shared }) <$> mapM (Server.newServerDefault opts) specs
        route cluster key =
          let port = show (mockPort (if "a" `B.isPrefixOf` key then a else b))
          in find ((== port) . Server.serverPort) <$> Cluster.getServers cluster
    client <- Client.newClient [mockServerSpec a, mockServerSpec b]
      Client.def { Client.optsServerSpecsToServers = sharedFailed, Client.optsGetServerForKey = route }
    action a b client

-- | Run an action with a client, made with the given options, whose only
-- server is at a port that is bound but never listened on, so that every
-- attempt to connect to it is refused.
withRefusingClient :: Client.Options -> (Client.Client -> IO a) -> IO a
withRefusingClient opts action =
  withBoundSocket (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1))) $ \port ->
    Client.withClient [ServerSpec "127.0.0.1" (show port) Auth.NoAuth] opts action

-- | The longest value the client sends: 1 GiB, more than any memcached server
-- can store.
valueLimit :: Int
valueLimit = 1073741824

-- | A value one byte longer than 'valueLimit'. It is malloc'd outside the GHC
-- heap and never written, and the code under test reads only its length, so
-- its pages are never touched and the tests stay small. With glibc's
-- MALLOC_PERTURB_ set, malloc fills it, and the tests then take over 1 GB.
-- It is freed once it is garbage.
overLimitValue :: IO B.ByteString
overLimitValue = do
  let len = valueLimit + 1
  bytes <- mallocBytes len
  unsafePackMallocCStringLen (bytes, len)

-- | Wait (up to a second) for the mock to have received at least @n@ requests.
waitForRequests :: MockServer -> Int -> IO [B.ByteString]
waitForRequests server n = do
  result <- timeout 1000000 go
  maybe (mockRequests server) return result
  where
    go = do
      requests <- mockRequests server
      if length requests >= n then return requests else threadDelay 1000 >> go

-- | Poll an action until it returns the expected value, for up to five
-- seconds, returning its last result.
waitFor :: Eq a => a -> IO a -> IO a
waitFor expected action = do
  result <- timeout 5000000 go
  maybe action return result
  where
    go = do
      value <- action
      if value == expected then return value else threadDelay 1000 >> go

-- | Run an ElastiCache test with options whose server constructor holds the
-- discovery thread back, when that thread starts and whenever it adds a node,
-- until the test runs the action it is passed. The test is also passed an
-- action that lists the specs given to each call of the constructor, oldest
-- first. The thread is killed when the test ends, if it has called the
-- constructor by then, and a test that passed then checks that the thread
-- has ended. 'Client.quit' stops the thread too, and so does a garbage
-- collection once the client is unreachable, so a test that waits for
-- refreshes must keep its client reachable until they are done, as with
-- 'keepReachable'.
withDiscovery
  :: Client.Options -> (Client.Options -> IO () -> IO [[ServerSpec]] -> IO a) -> IO a
withDiscovery opts test = do
  me <- myThreadId
  started <- newEmptyMVar
  threads <- newIORef []
  calls <- newIORef []
  let makeServers serverOptions specs = do
        thread <- myThreadId
        let discovery = thread /= me
        -- Record the thread before its call, so that once a test has seen
        -- the call, the thread is killed when the test ends.
        when discovery $ atomicModifyIORef' threads (\ts -> (thread : ts, ()))
        atomicModifyIORef' calls (\earlier -> (specs : earlier, ()))
        when discovery $ readMVar started
        Client.optsServerSpecsToServers opts serverOptions specs
      -- The thread is recorded at each call it makes, but killed only once.
      discoveryThreads = nub <$> readIORef threads
  result <- test opts { Client.optsServerSpecsToServers = makeServers }
      (void (tryPutMVar started ())) (reverse <$> readIORef calls)
    `finally` (discoveryThreads >>= mapM_ killThread)
  -- A refresh lets asynchronous exceptions through, so the thread ends and
  -- stops connecting to the endpoint's port.
  killed <- discoveryThreads
  forM_ killed $ \thread -> do
    _ <- waitFor True (ended <$> threadStatus thread)
    threadStatus thread >>= (`shouldSatisfy` ended)
  return result
  where
    ended status = status == ThreadFinished || status == ThreadDied

-- | Run an action with a listener on 127.0.0.1 that takes every connection
-- and answers its version check, but nothing else. The action is passed the
-- listener's port, an action that counts the connections closed after their
-- version check without sending anything more, as the client closes an idle
-- one, and an 'MVar' that is filled once the first of them is. The
-- connections are closed when the action ends.
withSilentListener :: (N.PortNumber -> IO Int -> MVar () -> IO a) -> IO a
withSilentListener action =
  bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \listener -> do
    N.bind listener (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    -- Room in the queue for all the connections a test opens at once:
    -- 'N.maxListenQueue' is only 128 on some systems.
    N.listen listener 1024
    port <- N.socketPort listener
    accepted <- newIORef []
    idleClosed <- newIORef (0 :: Int)
    firstClosed <- newEmptyMVar
    let serve connection = do
          checked <- answerVersion connection
          -- After its version check, the client closes an idle connection
          -- without sending anything.
          request <- N.recv connection 4096
          when (checked && B.null request) $ do
            atomicModifyIORef' idleClosed (\n -> (n + 1, ()))
            void $ tryPutMVar firstClosed ()
        -- Read the version request, one byte at a time so as to read nothing
        -- past it, and report a version the client accepts. False if the
        -- client closed the connection first.
        answerVersion connection = do
          let readLine = do
                byte <- N.recv connection 1
                case byte of
                  "" -> return False
                  "\n" -> return True
                  _ -> readLine
          asked <- readLine
          when asked $ N.sendAll connection ("VERSION " <> supportedVersion <> "\r\n")
          return asked
        takeAll = forever $ do
          (connection, _) <- N.accept listener
          atomicModifyIORef' accepted (\earlier -> (connection : earlier, ()))
          forkIO (void (tryIO (serve connection)))
    bracket (forkIO takeAll) killThread $ \_ ->
      action port (readIORef idleClosed) firstClosed `finally` (readIORef accepted >>= mapM_ N.close)

-- | Open @n@ connections to the server at once, then give them all back, so
-- that they are idle in its pool. The threads that open them are spread over
-- the capabilities: with resource-pool 0.3, a pool has a stripe for each
-- capability, whatever 'Client.soNumStripes' says, each holding an even share
-- of the connections, and a thread uses its capability's stripe.
fillPool :: Server.Server -> Int -> IO ()
fillPool s n = do
  capabilities <- getNumCapabilities
  arrived <- newIORef (0 :: Int)
  release <- newEmptyMVar
  let hold = Server.withSocket s $ \_ ->
        atomicModifyIORef' arrived (\k -> (k + 1, ())) >> readMVar release
  holders <- mapM (\i -> asyncOn (i `mod` capabilities) hold) [1 .. n]
  waitFor n (readIORef arrived) `shouldReturn` n
  putMVar release ()
  mapM_ wait holders

-- | Wait until the thread is blocked, as when it waits for the pool. A thread
-- that ends instead fails the test rather than hanging it.
waitUntilBlocked :: Async a -> IO ()
waitUntilBlocked = waitUntilThreadBlocked . asyncThreadId

-- | 'waitUntilBlocked' for a thread given by its 'ThreadId'.
waitUntilThreadBlocked :: ThreadId -> IO ()
waitUntilThreadBlocked thread = do
  status <- threadStatus thread
  case status of
    ThreadRunning -> threadDelay 1000 >> waitUntilThreadBlocked thread
    ThreadBlocked _ -> return ()
    _ -> expectationFailure "the thread ended without blocking"

-- | Receive exactly @n@ bytes from a socket.
recvExactly :: N.Socket -> Int -> IO B.ByteString
recvExactly _ 0 = return B.empty
recvExactly socket n = do
  chunk <- N.recv socket n
  if B.null chunk
    then return B.empty
    else (chunk <>) <$> recvExactly socket (n - B.length chunk)

-- | Run a test with the first address localhost resolves to and a later,
-- different one, or mark it pending where there are no two such addresses that
-- a mock server can listen on. There are where localhost resolves to both ::1
-- and 127.0.0.1 and IPv6 is enabled, but not where it resolves to 127.0.0.1
-- alone or doesn't resolve at all.
withLocalhostAddresses :: (N.SockAddr -> N.SockAddr -> Expectation) -> Expectation
withLocalhostAddresses test = do
  resolved <- tryIO $ N.getAddrInfo (Just hints) (Just "localhost") (Just "0")
  case map N.addrAddress <$> resolved of
    Left err -> pendingWith $ "cannot resolve localhost: " ++ displayException err
    Right addresses@(first : rest) | later : _ <- reverse (filter (/= first) rest) -> do
      listenable <- and <$> mapM canListenAt [first, later]
      if listenable
        then test first later
        else pendingWith $ "cannot listen on the addresses of localhost: " ++ show addresses
    Right addresses -> pendingWith $ "localhost resolves to a single address: " ++ show addresses
  where
    hints = N.defaultHints { N.addrSocketType = N.Stream }

-- | Run a test that has up to @n@ sockets open at once, or mark it pending
-- where the process can't open that many files. The soft limit on open files
-- is raised first, by @n@ or as far as the hard limit allows: the usual ones,
-- 1024 on Linux and 256 on macOS, are too low for these tests.
withOpenFiles :: Int -> Expectation -> Expectation
withOpenFiles n test = do
  raiseFileLimit n
  opened <- newIORef []
  let open = N.socket N.AF_INET N.Stream N.defaultProtocol
        >>= \socket -> atomicModifyIORef' opened (\sockets -> (socket : sockets, ()))
  enough <- isRight <$> tryIO (replicateM_ n open) `finally` (readIORef opened >>= mapM_ N.close)
  if enough then test else pendingWith $ "cannot have " ++ show n ++ " files open at once"

-- | Run a test with servers that connect with TLS, trusting the system's
-- CAs, for 'Client.optsServerSpecsToServers', or mark it pending where there
-- are none, as loading them then fails.
withSystemCAs :: ((Client.ServerOptions -> [ServerSpec] -> IO [Server.Server]) -> Expectation) -> Expectation
withSystemCAs test =
  tryIO (Client.tlsServers Client.def) >>= either (pendingWith . displayException) test

-- | Run an action with a listener on 127.0.0.1 that serves each connection
-- it takes with the function, in a thread of its own, and then closes it.
-- The action is passed the listener's port and an action that counts the
-- connections taken. The connections are closed when the action ends.
withListenerServing :: (N.Socket -> IO ()) -> (N.PortNumber -> IO Int -> IO a) -> IO a
withListenerServing serve action =
  bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \listener -> do
    N.bind listener (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    N.listen listener 8
    port <- N.socketPort listener
    accepted <- newIORef []
    let takeAll = forever $ do
          (connection, _) <- N.accept listener
          atomicModifyIORef' accepted (\earlier -> (connection : earlier, ()))
          forkIO (void (tryIO (serve connection)) `finally` N.close connection)
    bracket (forkIO takeAll) killThread $ \_ ->
      action port (length <$> readIORef accepted) `finally` (readIORef accepted >>= mapM_ N.close)

-- | The given address with its port replaced.
atPort :: N.PortNumber -> N.SockAddr -> N.SockAddr
atPort port (N.SockAddrInet _ host) = N.SockAddrInet port host
atPort port (N.SockAddrInet6 _ flow host scope) = N.SockAddrInet6 port flow host scope
atPort _ address = address

-- | Requests to pack into TLS records, each filled with a byte that differs
-- from its neighbours', of up to about three times the 16 KiB a record holds.
-- Some are within a byte of 16 KiB, and some come in runs that together are
-- within two bytes of it.
requestsGen :: Gen [B.ByteString]
requestsGen = zipWith request [0 ..] . concat <$> listOf (oneof [nearRecord, (: []) <$> size])
  where
    request i n = B.replicate n (fromIntegral (i :: Int))
    size = frequency [(4, choose (1, 300)), (1, choose (16383, 16385)), (1, choose (16386, 50000))]
    nearRecord = do
      target <- choose (16382, 16386)
      cuts <- nub . sort <$> resize 4 (listOf (choose (1, target - 1)))
      return (zipWith (-) (cuts ++ [target]) (0 : cuts))

-- | Split requests into consecutive runs of the given lengths in bytes, or
-- 'Nothing' if a run would end inside a request or requests are left over.
runsOfLengths :: [Int] -> [B.ByteString] -> Maybe [[B.ByteString]]
runsOfLengths [] [] = Just []
runsOfLengths (len : lens) requests = do
  (run, rest) <- takeRun len requests
  (run :) <$> runsOfLengths lens rest
  where
    takeRun 0 rest = Just ([], rest)
    takeRun n (r : rs) | B.length r <= n = do
      (run, rest) <- takeRun (n - B.length r) rs
      Just (r : run, rest)
    takeRun _ _ = Nothing
runsOfLengths _ _ = Nothing

-- | Keys of up to 260 arbitrary bytes, biased towards safe ones.
keyGen :: Gen B.ByteString
keyGen = B.pack <$> do
  len <- frequency [(4, choose (1, 64)), (1, choose (180, 260))]
  vectorOf len (frequency [(8, choose (0x21, 0x7e)), (1, arbitrary)])

-- | Non-empty credentials of arbitrary bytes, biased towards ones a URI
-- must escape, without the bytes 'validateCredentials' rejects (space, CR,
-- LF, NUL) or any in @extra@.
credentialGen :: String -> Gen B.ByteString
credentialGen extra = C.pack <$> listOf1 (byte `suchThat` (`notElem` (" \r\n\0" <> extra)))
  where
    byte = frequency [(4, choose ('\0', '\xff')), (1, elements ":@%/?#[]")]

-- | Percent-encode every byte except RFC 3986's unreserved characters.
percentEncode :: B.ByteString -> String
percentEncode = concatMap encode . C.unpack
  where
    encode c
      | c `elem` (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "-._~") = [c]
      | otherwise = ['%', hex (fromEnum c `div` 16), hex (fromEnum c `mod` 16)]
    hex = C.index "0123456789ABCDEF"

-- | A server spec's fields, with the password as bytes: 'show' hides it, so
-- a failed comparison of specs wouldn't show the password that was parsed.
specFields :: ServerSpec -> (String, String, Maybe (B.ByteString, B.ByteString))
specFields (ServerSpec host port auth) = (host, port, credentials auth)
  where
    credentials (Auth.Auth user pass) = Just (user, pass)
    credentials Auth.NoAuth = Nothing

valueGen :: Gen B.ByteString
valueGen = B.pack <$> do
  len <- choose (0, 3000)
  vectorOf len arbitrary

-- | Keys the encoder accepts, plain and base64.
wireKeyGen :: Gen WireKey
wireKeyGen = keyGen `suchThatMap` (either (const Nothing) Just . encodeKey)

-- | Keys of up to 260 arbitrary bytes, often including the bytes 'C.words'
-- splits on: space, tab to CR, and 0xa0, which memcached keeps in a key.
separatorKeyGen :: Gen B.ByteString
separatorKeyGen = B.pack <$> do
  len <- frequency [(4, choose (1, 16)), (1, choose (17, 260))]
  vectorOf len (frequency
    [ (8, choose (0x21, 0x7e)), (2, return 0xa0)
    , (1, elements [0x09, 0x0a, 0x0b, 0x0c, 0x0d, 0x20]), (1, arbitrary) ])

-- | Request values, sometimes over the size above which
-- 'Data.ByteString.Builder.byteString' stops copying.
requestValueGen :: Gen B.ByteString
requestValueGen = frequency
  [ (4, valueGen)
  , (1, B.replicate <$> choose (8 * 1024, 20 * 1024) <*> arbitrary)
  ]

-- | Numbers of any size, with the edges of their range picked often.
numberGen :: (Arbitrary a, Bounded a, Num a) => Gen a
numberGen = frequency [(1, elements [0, 1, maxBound]), (4, arbitrary)]

unsafeByte :: (Ord a, Num a) => a -> Bool
unsafeByte c = c <= 0x20 || c == 0x7f

base64Length :: B.ByteString -> Int
base64Length key = 4 * ((B.length key + 2) `div` 3)

-- | Add flags to the end of a request's command line.
addFlags :: B.ByteString -> B.ByteString -> B.ByteString
addFlags flags request = line <> flags <> rest
  where (line, rest) = B.breakSubstring "\r\n" request

-- | A request line: ends in CRLF and contains no other line break.
oneLine :: B.ByteString -> Property
oneLine request =
  counterexample (show request) $
    C.count '\n' request === 1 .&&. C.count '\r' request === 1 .&&.
      property ("\r\n" `B.isSuffixOf` request)

-- | Split bytes at the given fractions of their length.
splitAtFractions :: [Double] -> B.ByteString -> [B.ByteString]
splitAtFractions cuts bytes = go 0 (map toIndex cuts) bytes
  where
    toIndex f = floor (f * fromIntegral (B.length bytes))
    go _ [] rest = [rest]
    go offset (i:is) rest
      | i <= offset = go offset is rest
      | otherwise =
          let (now, later) = B.splitAt (i - offset) rest
          in now : go i is later

-- | Numbers from across a type's whole range, including both ends, rather than
-- only the small ones 'arbitrary' mostly gives.
wordGen :: (Arbitrary a, Bounded a, Integral a) => Gen a
wordGen = oneof [arbitrary, arbitraryBoundedIntegral, elements [minBound, maxBound]]

-- | A number as memcached writes it.
asDecimal :: Show a => a -> B.ByteString
asDecimal = C.pack . show
