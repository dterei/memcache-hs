{-# LANGUAGE OverloadedStrings #-}

-- | A load test: worker threads make requests as fast as they can, and each
-- run reports the throughput, latency percentiles, and the client's CPU time
-- and allocation per operation.
module Main (main) where

import           Control.Concurrent        (forkFinally, threadDelay)
import           Control.Concurrent.MVar   (newEmptyMVar, putMVar, takeMVar)
import           Control.DeepSeq           (rnf)
import           Control.Exception         (SomeException (..), displayException, evaluate, throwIO)
import           Control.Monad             (forM, replicateM, unless, void, when, (>=>))
import           Data.Bits                 (countLeadingZeros, shiftL, shiftR, xor)
import           Data.ByteString           (ByteString)
import qualified Data.ByteString.Char8     as C
import           Data.IORef
import           Data.List                 (intercalate, sort, transpose)
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (catMaybes, fromMaybe, isJust)
import           Data.Typeable             (typeOf)
import qualified Data.Vector               as V
import qualified Data.Vector.Unboxed       as U
import qualified Data.Vector.Unboxed.Mutable as MV
import           Data.Word                 (Word64)
import           Database.Memcache.Client  (Client, Options (..), ServerOptions (..), ServerSpec (..))
import qualified Database.Memcache.Client  as M
import           GHC.Clock                 (getMonotonicTimeNSec)
import           GHC.Conc                  (getNumCapabilities)
import           GHC.Stats                 (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import           System.Console.GetOpt
import           System.Environment        (getArgs)
import           System.Exit               (die, exitSuccess)
import           System.IO                 (hSetEncoding, stdout, utf8)
import           System.Mem                (performMinorGC)
import           Text.Printf               (printf)
import           Text.Read                 (readMaybe)
import           UnliftIO.Exception        (tryAny)
import           UnliftIO.Temporary        (withSystemTempDirectory)

import           Memcached

data Config = Config
  { cThreads   :: Int
  , cDuration  :: Double
  , cWarmup    :: Double
  , cRuns      :: Int
  , cKeys      :: Int
  , cValueSize :: Int
  , cGetRatio  :: Double
  , cGetMany   :: Int
  , cServers   :: Maybe Int
  , cPool      :: Maybe Int
  , cTLS       :: Bool
  , cGiven     :: [ServerSpec]
  , cHelp      :: Bool
  }

defaults :: Config
defaults = Config
  { cThreads = 8, cDuration = 5, cWarmup = 1, cRuns = 3, cKeys = 10000, cValueSize = 100
  , cGetRatio = 0.9, cGetMany = 0, cServers = Nothing, cPool = Nothing, cTLS = False
  , cGiven = [], cHelp = False
  }

options :: [OptDescr (Config -> Either String Config)]
options =
  [ Option "" ["threads"] (number "threads" (>= 1) (\n c -> c { cThreads = n }) "N")
      "worker threads (8)"
  , Option "" ["duration"] (number "duration" (> 0) (\n c -> c { cDuration = n }) "S")
      "seconds recorded in each run (5)"
  , Option "" ["warmup"] (number "warmup" (>= 0) (\n c -> c { cWarmup = n }) "S")
      "seconds of load before each run's recording starts (1)"
  , Option "" ["runs"] (number "runs" (>= 1) (\n c -> c { cRuns = n }) "R")
      "runs (3)"
  , Option "" ["keys"] (number "keys" (>= 1) (\n c -> c { cKeys = n }) "K")
      "keys, each stored before each run (10000)"
  , Option "" ["value-size"] (number "value-size" (>= 0) (\n c -> c { cValueSize = n }) "B")
      "bytes in each value (100)"
  , Option "" ["get-ratio"] (number "get-ratio" (\f -> f >= 0 && f <= 1) (\f c -> c { cGetRatio = f }) "F")
      "fraction of operations that read, the rest set (0.9)"
  , Option "" ["get-many"] (number "get-many" (>= 0) (\n c -> c { cGetMany = n }) "N")
      "read N random keys with getMany instead of one with get (0: get)"
  , Option "" ["servers"] (number "servers" (>= 1) (\n c -> c { cServers = Just n }) "N")
      "memcached servers to start (1)"
  , Option "" ["pool"] (number "pool" (>= 1) (\n c -> c { cPool = Just n }) "N")
      "connections per server (soNumResources; the library's default)"
  , Option "" ["tls"] (NoArg (\c -> Right c { cTLS = True }))
      "connect over TLS"
  , Option "" ["server"] (ReqArg given "HOST:PORT")
      "use this running server instead of starting any; repeatable"
  , Option "h" ["help"] (NoArg (\c -> Right c { cHelp = True }))
      "show this help"
  ]
  where
    number :: Read a => String -> (a -> Bool) -> (a -> Config -> Config) -> String
           -> ArgDescr (Config -> Either String Config)
    number name valid set = ReqArg $ \text c -> case readMaybe text of
      Just n | valid n -> Right (set n c)
      _ -> Left ("invalid --" <> name <> ": " <> text)
    given text c = case M.parseServerSpec ("memcached://" <> text) of
      Right spec -> Right c { cGiven = cGiven c <> [spec] }
      Left err -> Left ("invalid --server " <> text <> ": " <> err)

usage :: String
usage = unlines
  [ "Usage: memcache-load [OPTION...]"
  , ""
  , "Each run stores every key, puts load on for the warmup, and then records for"
  , "the duration: the operations per second, latency percentiles, and the CPU"
  , "time and bytes allocated per operation, over the whole process. An operation"
  , "counts in the phase it started in. Failed operations are counted by type of"
  , "exception, and left out of the rate and latencies, but not of the CPU time"
  , "and bytes per operation. A last line gives the median of each column over"
  , "the runs."
  ]

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  config <- case getOpt Permute options args of
    (changes, [], []) -> either die return (foldl (>>=) (Right defaults) changes)
    (_, extra, errors) -> die $
      concat errors <> concatMap (\arg -> "unexpected argument: " <> arg <> "\n") extra <> "Try --help."
  when (cHelp config) $ putStr (usageInfo usage options) >> exitSuccess
  when (isJust (cServers config) && not (null (cGiven config))) $
    die "--servers and --server can't be used together"
  withServers config $ \servers specs settings -> do
    capabilities <- getNumCapabilities
    printf "%d threads on %d capabilities, %d runs of %s after %s of warmup\n"
      (cThreads config) capabilities (cRuns config)
      (seconds (cDuration config)) (seconds (cWarmup config))
    printf "%d keys of %s, %s reads (%s), the rest sets\n"
      (cKeys config) (size (fromIntegral (cValueSize config))) (percent (cGetRatio config))
      (if cGetMany config == 0 then "get" else "getMany of " <> show (cGetMany config) :: String)
    printf "servers %s; %d connections to each%s\n" servers
      (soNumResources (optsServerOptions settings)) (if cTLS config then ", TLS" else "" :: String)
    let keys = V.fromList ["load:" <> C.pack (show i) | i <- [1 .. cKeys config]]
        value = C.replicate (cValueSize config) 'v'
    evaluate (rnf (keys, value))
    M.withClient specs settings $ \c -> do
      rows <- forM [1 .. cRuns config] $ \n -> do
        (row, errors) <- run config c keys value n
        putStrLn (render ("run " <> show n) row)
        unless (Map.null errors) $ putStrLn $ "  errors: " <> intercalate ", "
          [name <> " " <> show count <> ", such as: " <> example | (name, (count, example)) <- Map.toList errors]
        return row
      putStrLn (render "median" (medians rows))

-- | Run the action with a description of the servers, their specs, and the
-- client options: the running servers given, or memcached servers started
-- for the test.
withServers :: Config -> (String -> [ServerSpec] -> Options -> IO a) -> IO a
withServers config action
  | not (null (cGiven config)) =
      clientOptions (if cTLS config then Just M.defaultTLSOptions else Nothing) >>=
        action (show (length (cGiven config)) <> " given") (cGiven config)
  | otherwise = do
      memcached <- maybe (die "memcached isn't on PATH") return =<< findMemcached
      if cTLS config
        then do
          secure <- servesTLS memcached
          unless secure $ die "--tls needs openssl on PATH, and memcached built with TLS"
          withSystemTempDirectory "memcache-load" $ makeCertificates >=> \(ca, chain, key) ->
            start memcached ["-Z", "-o", "ssl_chain_cert=" <> chain <> ",ssl_key=" <> key] $
              Just M.defaultTLSOptions { M.tlsCAFile = Just ca, M.tlsServerName = Just "localhost" }
        else start memcached [] Nothing
  where
    count = fromMaybe 1 (cServers config)
    start memcached extra tlsOptions = startAll count $ \ports -> do
      o <- clientOptions tlsOptions
      action (show count <> " started: memcached " <> unwords memcachedArgs)
        [ServerSpec "127.0.0.1" (show port) M.NoAuth | port <- ports] o
      where
        startAll :: Int -> ([Int] -> IO a) -> IO a
        startAll 0 k = k []
        startAll n k = withMemcached memcached (memcachedArgs <> extra) $ \port -> startAll (n - 1) (k . (port :))
    clientOptions tlsOptions = do
      servers <- maybe (return (optsServerSpecsToServers M.defaultOptions)) M.tlsServers tlsOptions
      let serverOptions = M.defaultServerOptions
            { soNumResources = fromMaybe (soNumResources M.defaultServerOptions) (cPool config) }
      return M.defaultOptions { optsServerSpecsToServers = servers, optsServerOptions = serverOptions }

-- | The memcached options of the servers started.
memcachedArgs :: [String]
memcachedArgs = ["-m", "1024", "-I", "2m", "-t", "4", "-c", "4096"]

data Phase = Warmup | Record | Stop
  deriving Eq

-- | A run's columns: operations per second; latencies at 'percentiles', then
-- the largest, in nanoseconds; CPU time in nanoseconds and bytes allocated,
-- per operation; and errors.
data Row = Row
  { rowRate      :: Maybe Double
  , rowLatencies :: [Maybe Double]
  , rowCpu       :: Maybe Double
  , rowAlloc     :: Maybe Double
  , rowErrors    :: Maybe Double
  }

percentiles :: [(String, Double)]
percentiles = [("p50", 0.5), ("p90", 0.9), ("p99", 0.99), ("p99.9", 0.999)]

-- | One run: store every key, start the workers, let them warm up, and then
-- record for the duration. Returns the run's row, and its errors by type of
-- exception, with how many there were and the first one's message.
run :: Config -> Client -> V.Vector ByteString -> ByteString -> Int -> IO (Row, Map.Map String (Int, String))
run config c keys value n = do
  void $ M.setMany c [(k, value, 0, 0) | k <- V.toList keys]
  phase <- newIORef Warmup
  recorders <- replicateM (cThreads config) ((,) <$> MV.replicate (buckets + 1) 0 <*> newIORef Map.empty)
  finished <- forM (zip [1 ..] recorders) $ \(i, recorder) -> do
    done <- newEmptyMVar
    -- Distinct seeds, none zero, as the multiplier is odd.
    let seed = 0x9e3779b97f4a7c15 * fromIntegral (n * 65536 + i)
    _ <- forkFinally (worker config c keys value phase recorder seed) (putMVar done)
    return done
  threadDelay (micros (cWarmup config))
  before <- rtsStats
  start <- getMonotonicTimeNSec
  atomicWriteIORef phase Record
  threadDelay (micros (cDuration config))
  atomicWriteIORef phase Stop
  end <- getMonotonicTimeNSec
  mapM_ (takeMVar >=> either throwIO return) finished
  after <- rtsStats
  -- Each histogram's last slot holds the largest latency.
  histograms <- mapM (U.freeze . fst) recorders
  errors <- Map.unionsWith (\(count, example) (count', _) -> (count + count', example))
    <$> mapM (readIORef . snd) recorders
  let counts = U.generate buckets (\i -> sum (map (U.! i) histograms))
      slowest = fromIntegral (maximum (0 : map (U.! buckets) histograms))
      ops = U.sum counts
      failures = sum (map fst (Map.elems errors))
      -- The CPU time and allocation are those of every operation, failed or not.
      recorded = ops + failures
      perOp :: Integral a => (RTSStats -> a) -> Maybe Double
      perOp f = case (before, after) of
        (Just s0, Just s1) | recorded > 0 -> Just (fromIntegral (f s1 - f s0) / fromIntegral recorded)
        _ -> Nothing
      latency p = min slowest (quantile p counts ops)
      latencies
        | ops == 0 = replicate (length percentiles + 1) Nothing
        | otherwise = map (Just . latency . snd) percentiles <> [Just slowest]
  return
    ( Row
      { rowRate = Just (fromIntegral ops * 1e9 / fromIntegral (end - start))
      , rowLatencies = latencies
      , rowCpu = perOp cpu_ns
      , rowAlloc = perOp allocated_bytes
      , rowErrors = Just (fromIntegral failures)
      }
    , errors )

-- | The RTS's statistics, if it keeps them (@+RTS -T@), right after a minor
-- collection, which is when it counts the bytes allocated.
rtsStats :: IO (Maybe RTSStats)
rtsStats = do
  enabled <- getRTSStatsEnabled
  if enabled then performMinorGC >> Just <$> getRTSStats else return Nothing

-- | Make requests until the phase is 'Stop', recording those that start in
-- 'Record'.
worker :: Config -> Client -> V.Vector ByteString -> ByteString -> IORef Phase
       -> (MV.IOVector Int, IORef (Map.Map String (Int, String))) -> Word64 -> IO ()
worker config c keys value phase (histogram, errors) = loop
  where
    loop !rng = do
      current <- readIORef phase
      unless (current == Stop) $ do
        let choice = step rng
            (operation, rng') = if unit choice < cGetRatio config then reading choice else writing choice
        started <- getMonotonicTimeNSec
        result <- tryAny operation
        ended <- getMonotonicTimeNSec
        when (current == Record) $ either failed (const (record (ended - started))) result
        loop rng'

    reading rng
      | cGetMany config == 0 = let r = step rng in (M.get c (key r) >>= evaluate . rnf, r)
      | otherwise = let (ks, r) = pick (cGetMany config) rng [] in (M.getMany c ks >>= evaluate . rnf, r)
    writing rng = let r = step rng in (M.set c (key r) value 0 0 >>= evaluate . rnf, r)

    pick :: Int -> Word64 -> [ByteString] -> ([ByteString], Word64)
    pick 0 rng ks = (ks, rng)
    pick m rng ks = let r = step rng in pick (m - 1) r (key r : ks)

    key r = keys V.! fromIntegral (r `mod` fromIntegral (V.length keys))

    record :: Word64 -> IO ()
    record ns = do
      MV.modify histogram (+ 1) (bucket ns)
      slowest <- MV.read histogram buckets
      when (fromIntegral ns > slowest) $ MV.write histogram buckets (fromIntegral ns)

    failed (SomeException e) = atomicModifyIORef' errors $ \m ->
      (Map.insertWith (\_ (count, example) -> (count + 1, example)) (show (typeOf e)) (1, displayException e) m, ())

-- | The next state, and output, of a xorshift64 generator.
step :: Word64 -> Word64
step x0 = x3
  where
    x1 = x0 `xor` (x0 `shiftL` 13)
    x2 = x1 `xor` (x1 `shiftR` 7)
    x3 = x2 `xor` (x2 `shiftL` 17)

-- | A number from the generator as a fraction from 0 up to 1.
unit :: Word64 -> Double
unit x = fromIntegral (x `shiftR` 11) / 9007199254740992

-- | Histogram buckets, for latencies in nanoseconds: one for each up to 127,
-- and above that 64 of equal width for each power of two, so a latency's
-- bucket is within about 1.6% of it.
buckets :: Int
buckets = 3776

bucket :: Word64 -> Int
bucket ns
  | ns < 128 = fromIntegral ns
  | otherwise = shift * 64 + fromIntegral (ns `shiftR` shift)
  where shift = 57 - countLeadingZeros ns

-- | The middle of a bucket.
middle :: Int -> Double
middle i
  | i < 128 = fromIntegral i
  | otherwise = (fromIntegral (64 + i `mod` 64) + 0.5) * 2 ^^ (i `div` 64 - 1)

-- | The latency at the fraction of the histogram's latencies: the middle of
-- the bucket that holds it.
quantile :: Double -> U.Vector Int -> Int -> Double
quantile p histogram total = go 0 (zip [0 ..] (U.toList histogram))
  where
    wanted = max 1 (ceiling (p * fromIntegral total))
    go seen ((i, count) : rest)
      | seen + count >= wanted = middle i
      | otherwise = go (seen + count) rest
    go _ [] = 0

-- | The median of each column, over the runs that have one.
medians :: [Row] -> Row
medians rows = Row
  { rowRate = median (map rowRate rows)
  , rowLatencies = map median (transpose (map rowLatencies rows))
  , rowCpu = median (map rowCpu rows)
  , rowAlloc = median (map rowAlloc rows)
  , rowErrors = median (map rowErrors rows)
  }
  where
    median xs = case sort (catMaybes xs) of
      [] -> Nothing
      sorted -> case (drop ((length sorted - 1) `div` 2) sorted, drop (length sorted `div` 2) sorted) of
        (low : _, high : _) -> Just ((low + high) / 2)
        _ -> Nothing

render :: String -> Row -> String
render label row = label <> ": " <> intercalate "  "
  ( maybe "-" (printf "%.0f") (rowRate row) <> " ops/s"
  : zipWith (\name l -> name <> " " <> maybe "-" duration l) (map fst percentiles <> ["max"]) (rowLatencies row)
  <> [ "CPU " <> maybe "-" duration (rowCpu row) <> "/op"
     , "alloc " <> maybe "-" size (rowAlloc row) <> "/op"
     , "errors " <> maybe "-" (printf "%.0f") (rowErrors row) ] )

-- | A duration in nanoseconds, to two or three significant figures.
duration :: Double -> String
duration ns
  | ns < 999.5 = figures ns "ns"
  | ns < 999.5e3 = figures (ns / 1e3) "µs"
  | ns < 999.5e6 = figures (ns / 1e6) "ms"
  | otherwise = figures (ns / 1e9) "s"

-- | A number of bytes, to two or three significant figures.
size :: Double -> String
size b
  | b < 1023.5 = figures b "B"
  | b < 1023.5 * 1024 = figures (b / 1024) "KiB"
  | otherwise = figures (b / 1048576) "MiB"

figures :: Double -> String -> String
figures x unit' = (if x < 9.95 && x /= fromIntegral (round x :: Int) then printf "%.1f" x else printf "%.0f" x) <> " " <> unit'

seconds :: Double -> String
seconds s = figures s "s"

percent :: Double -> String
percent f = printf "%.0f%%" (f * 100)

micros :: Double -> Int
micros s = round (s * 1e6)
