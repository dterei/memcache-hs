{-# LANGUAGE OverloadedStrings #-}

-- | Starting memcached for the benchmarks, and making TLS certificates for it.
module Memcached (findMemcached, startMemcached, withMemcached, servesTLS, makeCertificates) where

import           Control.Concurrent        (threadDelay)
import           Control.Exception         (bracket, onException)
import           Control.Monad             (unless, void)
import           Data.List                 (isInfixOf)
import qualified Network.Socket            as N
import           System.Directory          (doesFileExist, findExecutable, getTemporaryDirectory, removeFile,
                                            removePathForcibly)
import           System.Exit               (ExitCode (..))
import           System.Info               (os)
import           System.IO                 (IOMode (WriteMode), openFile)
import           System.Process            (ProcessHandle, StdStream (UseHandle), createProcess, getCurrentPid,
                                            getProcessExitCode, proc, readProcessWithExitCode, std_out,
                                            terminateProcess, waitForProcess)

-- | The @memcached@ on PATH.
findMemcached :: IO (Maybe FilePath)
findMemcached = findExecutable "memcached"

-- | Start @memcached -l 127.0.0.1 -p PORT -U 0@ with the extra arguments on a
-- free loopback port, and wait until it listens there, which it shows by
-- writing its pid file: a connection to the port would show that something
-- listens there, but not that it is this memcached. Returns the port and an
-- action that stops memcached and waits for it. memcached exits if another
-- process took the port first, so up to five ports are tried.
startMemcached :: FilePath -> [String] -> IO (Int, IO ())
startMemcached executable args = do
  tmp <- getTemporaryDirectory
  pid <- getCurrentPid
  let attempt :: Int -> IO (Int, IO ())
      attempt attempts = do
        port <- freePort
        -- The name has this run's pid, so no other run uses it, but a run
        -- that was killed can leave it behind.
        let pidFile = tmp <> "/memcached-" <> show pid <> "-" <> show port <> ".pid"
        removePathForcibly pidFile
        -- Discard memcached's stdout. A closed one could be reused for a socket.
        devNull <- openFile (if os == "mingw32" then "NUL" else "/dev/null") WriteMode
        (_, _, _, process) <- createProcess
          (proc executable (["-l", "127.0.0.1", "-p", show port, "-U", "0", "-P", pidFile] <> args))
            { std_out = UseHandle devNull }
        let stop = terminateProcess process >> void (waitForProcess process)
        listening <- written process pidFile (500 :: Int) `onException` stop
        case listening of
          Just True -> removeFile pidFile >> return (port, stop)
          Just False | attempts > 1 -> attempt (attempts - 1)
          Just False -> fail "memcached exited before listening, on each of five ports"
          Nothing -> stop >> fail ("memcached didn't write its pid file within 5 s, on port " <> show port)
  attempt 5
  where
    -- Whether memcached wrote the file, polling every 10 ms, or exited first;
    -- Nothing if it did neither.
    written :: ProcessHandle -> FilePath -> Int -> IO (Maybe Bool)
    written _ _ 0 = return Nothing
    written process file polls = do
      exists <- doesFileExist file
      if exists then return (Just True) else do
        exited <- getProcessExitCode process
        case exited of
          Just _ -> return (Just False)
          Nothing -> threadDelay 10000 >> written process file (polls - 1)

-- | Like 'startMemcached', stopping memcached once the action is done.
withMemcached :: FilePath -> [String] -> (Int -> IO a) -> IO a
withMemcached executable args action = bracket (startMemcached executable args) snd (action . fst)

-- | A port on the loopback interface that nothing is bound to.
freePort :: IO Int
freePort = bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \sock -> do
  N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
  fromIntegral <$> N.socketPort sock

-- | Whether the memcached can serve TLS to the benchmarks: it was built with
-- TLS, and openssl is on PATH, to make its certificates with.
servesTLS :: FilePath -> IO Bool
servesTLS memcached = findExecutable "openssl" >>= maybe (return False) (const built)
  where
    built = (\(_, out, _) -> "--enable-ssl" `isInfixOf` out)
      <$> readProcessWithExitCode memcached ["-h"] ""

-- | Make a CA certificate, and a certificate and key it issued for
-- @localhost@, in the directory, with openssl as the integration tests do.
-- Returns the CA's file, the certificate's and the key's.
makeCertificates :: FilePath -> IO (FilePath, FilePath, FilePath)
makeCertificates dir = do
  issue "ca" "/CN=memcache-hs benchmark CA" "1" ["-signkey", file "ca.key"]
    ["basicConstraints=critical,CA:TRUE", "keyUsage=critical,keyCertSign,cRLSign"]
  issue "server" "/CN=localhost" "2" ["-CA", file "ca.pem", "-CAkey", file "ca.key"]
    [ "basicConstraints=CA:FALSE", "keyUsage=critical,digitalSignature,keyEncipherment"
    , "extendedKeyUsage=serverAuth", "subjectAltName=DNS:localhost" ]
  return (file "ca.pem", file "server.pem", file "server.key")
  where
    file name = dir <> "/" <> name
    -- A new RSA 2048 key, and a certificate for it with the subject, serial
    -- number and extensions, signed as the arguments say.
    issue name subject serial signer extensions = do
      writeFile (file (name <> ".ext")) (unlines extensions)
      run [ "req", "-new", "-newkey", "rsa:2048", "-nodes", "-subj", subject
          , "-keyout", file (name <> ".key"), "-out", file (name <> ".csr") ]
      run $ [ "x509", "-req", "-in", file (name <> ".csr"), "-out", file (name <> ".pem")
            , "-days", "2", "-set_serial", serial, "-extfile", file (name <> ".ext") ] <> signer
    run args = do
      (status, _, err) <- readProcessWithExitCode "openssl" args ""
      unless (status == ExitSuccess) $ fail $ unwords ("openssl" : args) <> " failed: " <> err
