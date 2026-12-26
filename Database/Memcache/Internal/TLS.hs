{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_HADDOCK not-home #-}

{-|
Module      : Database.Memcache.Internal.TLS
Description : Connections over TLS
Copyright   : (c) David Terei, 2026
License     : BSD
Maintainer  : code@davidterei.com
Stability   : internal
Portability : GHC

This module is internal: it isn't covered by the PVP, and may change in any
release.

Connections to memcached over TLS, which it serves with @-Z@, through the
@tls@ package. The server's certificate is always checked.
-}
module Database.Memcache.Internal.TLS (
        TLSOptions, tlsCAFile, tlsServerName, tlsClientCert, defaultTLSOptions, tlsServers,
        TLSSettings, loadTLSSettings, connectTLS, packRequests
    ) where

import           Database.Memcache.Errors
import           Database.Memcache.Internal.Server (Server, ServerOptions, newServerWith)
import           Database.Memcache.Internal.Socket (Connection, Transport (..), newConnectionWith, recvResponse,
                                                    responseStatus)
import           Database.Memcache.Types    (ServerSpec (..))

import           Control.Applicative        ((<|>))
import           Control.Exception          (ErrorCall (..))
import           Control.Monad              (unless, void, when)
import           Data.Bifunctor             (first)
import           Data.ByteString            (ByteString)
import qualified Data.ByteString            as B
import qualified Data.ByteString.Lazy       as BL
import           Data.Char                  (isDigit)
import           Data.Default
import           Data.IORef
import           Data.List                  (intercalate)
import           Data.Maybe                 (fromMaybe)
import           Data.X509                  (CertificateChain (..), ExtKeyUsageFlag (KeyUsage_digitalSignature),
                                             ExtKeyUsagePurpose (KeyUsagePurpose_ServerAuth),
                                             HashALG (HashSHA256))
import           Data.X509.CertificateStore (CertificateStore, listCertificates, readCertificateStore)
import           Data.X509.File             (PEMError (..))
import           Data.X509.Validation       (checkLeafKeyPurpose, checkLeafKeyUsage, defaultChecks, defaultHooks,
                                             validate)
import qualified GHC.IO.Exception           as IOE
import           Network.Socket             (HostName, Socket)
import qualified Network.Socket.ByteString  as N
import qualified Network.TLS                as TLS
import           Network.TLS.Extra.Cipher   (ciphersuite_strong)
import           System.IO.Error            (isResourceVanishedError)
import           System.X509                (getSystemCertificateStore)
import           UnliftIO.Exception         (catch, throwIO, try)

-- | Options for 'tlsServers'. Set them by a record update of
-- 'defaultTLSOptions' or 'def', as in @def { tlsCAFile = Just \"ca.pem\" }@.
data TLSOptions = TLSOptions
    { -- | A PEM file of the CAs to trust instead of the system's.
      tlsCAFile     :: Maybe FilePath
      -- | The name to check each server's certificate for, and to send for
      -- SNI unless it is an IP address, instead of the server's host.
    , tlsServerName :: Maybe HostName
      -- | PEM files of a certificate chain and its unencrypted key, sent when
      -- the server asks for a client certificate, as memcached does with
      -- @ssl_verify_mode@.
    , tlsClientCert :: Maybe (FilePath, FilePath)
    }

-- | The default TLS options: trust the system's CAs, check each server's
-- certificate for its host, and send no client certificate.
defaultTLSOptions :: TLSOptions
defaultTLSOptions = TLSOptions
    { tlsCAFile = Nothing
    , tlsServerName = Nothing
    , tlsClientCert = Nothing
    }

-- | 'def' is 'defaultTLSOptions'.
instance Default TLSOptions where
    def = defaultTLSOptions

-- | Servers that connect with TLS, for
-- 'Database.Memcache.Client.optsServerSpecsToServers':
--
-- > servers <- tlsServers def { tlsCAFile = Just "ca.pem" }
-- > mc <- newClient specs def { optsServerSpecsToServers = servers }
--
-- This reads the files once, and throws an 'IOError' if one can't be read,
-- has no certificates or no key, or if there is no CA file and the system
-- has no CAs.
--
-- Each new connection then runs the TLS handshake, offering TLS 1.3 and 1.2,
-- before it authenticates and checks the server's version. It fails with
-- v'ClientError' 'InvalidAuthentication' unless the server's certificate
-- chains to a trusted CA and is for the name checked; nothing turns these
-- checks off. A refused client certificate fails so too, unless, with tls
-- 2.4.4 to 2.6.4, the refusal comes after the handshake. Other TLS failures
-- throw an t'Control.Exception.IOException', as network failures do.
--
-- memcached never serves TLS on a Unix socket, so for a server whose host
-- begins with @/@, the function this returns throws an @ErrorCall@ before
-- making any server, and 'Database.Memcache.Client.newClient' throws at once.
tlsServers :: TLSOptions -> IO (ServerOptions -> [ServerSpec] -> IO [Server])
tlsServers options = do
    settings <- loadTLSSettings (tlsCAFile options) (tlsServerName options) (tlsClientCert options)
    return $ \serverOptions specs -> case [path | ServerSpec{ssHost = path@('/' : _)} <- specs] of
        path : _ -> throwIO $ ErrorCall $ "tlsServers: memcached doesn't serve TLS on the Unix socket " <> path
        [] -> mapM (\spec -> newServerWith (connectTLS settings (ssHost spec)) serverOptions spec) specs

-- | What TLS connections check the server's certificate against, and the
-- certificate they send when the server asks for one. 'loadTLSSettings'
-- reads them once, for every connection.
data TLSSettings = TLSSettings
    CertificateStore       -- The CAs to trust.
    (Maybe HostName)       -- The name to check instead of the server's host.
    (Maybe TLS.Credential) -- The client certificate chain and its key.

-- | Load the CAs to trust from a PEM file, or the system's when there is
-- none; the name to check each server's certificate for instead of its host,
-- if any; and the client certificate, if any, from a PEM file of its chain
-- and one of its key. Throws an 'IOError' if a file can't be read or parsed,
-- the CA or chain file has no certificates, the key file has no key, or there
-- is no CA file and the system has no CAs. A key that doesn't match its
-- certificate only fails the handshake.
loadTLSSettings :: Maybe FilePath -> Maybe HostName -> Maybe (FilePath, FilePath) -> IO TLSSettings
loadTLSSettings caFile serverName clientCert = do
    store <- maybe systemCAs readCAs caFile
    credential <- mapM (uncurry readCredential) clientCert
    return (TLSSettings store serverName credential)
  where
    systemCAs = do
        store <- getSystemCertificateStore
        when (null (listCertificates store)) $
            failWith "the system has no CA certificates, so a CA file must be given"
        return store
    -- readCertificateStore finds no certificates in a file it can't read, so
    -- read the file again for the reason.
    readCAs file = readCertificateStore file
        >>= maybe (B.readFile file >> failWith ("no certificates in " <> file)) return
    readCredential chain key = do
        loaded <- TLS.credentialLoadX509 chain key `catch` \(PEMError err) -> return (Left err)
        case loaded of
            Left err -> failWith (chain <> " and " <> key <> ": " <> err)
            Right (CertificateChain [], _) -> failWith ("no certificates in " <> chain)
            Right credential -> return credential
    failWith = ioError . userError

-- | Run the TLS handshake on a socket connected to the server at the host,
-- and return a connection that sends and receives through TLS. The handshake
-- offers TLS 1.3 and 1.2, with forward-secret AEAD cipher suites only, and
-- fails unless the server's certificate chains to one of the settings' CAs,
-- may be used by a server, has a key that may sign, and is for their server
-- name, or else the host. That name is sent for SNI, unless it is an IP
-- address.
--
-- No exception of tls's reaches the caller. A TLS failure, in the handshake
-- or later, throws an t'Control.Exception.IOException' with tls's message, as
-- a network failure does, except that:
--
-- * A refused server certificate throws 'InvalidAuthentication', unless
--   tls's own checks refuse it, such as of an RSA key's size on tls 2.5 and
--   later.
-- * So does the server's alert that it refuses the client certificate, or
--   requires one, unless, with tls 2.4.4 to 2.6.4, it comes after the
--   handshake.
-- * memcached's plaintext reply in place of the handshake throws what it
--   throws as any reply, saying that the port isn't serving TLS, unless it
--   is the connection-limit line. In auth-file mode, memcached without TLS
--   may close the connection instead.
--
-- Closing the connection closes the socket without a @close_notify@ alert,
-- which memcached doesn't need, so that closing can't block or throw.
connectTLS :: TLSSettings -> HostName -> Socket -> IO Connection
connectTLS (TLSSettings store serverName credential) host sock = do
    refused <- newIORef []
    awaiting <- newIORef False
    received <- newIORef Nothing
    gathered <- newIORef B.empty
    context <- TLS.contextNew (watching received awaiting (resuming gathered (TLS.getBackend sock)))
        (params refused awaiting)
    let -- The server refuses the client certificate with an alert, which is
        -- taken for that while it can come: from the server's request for a
        -- certificate until the handshake is done under TLS 1.2, and until
        -- the server's first reply under TLS 1.3, where memcached refuses
        -- the certificate after the handshake.
        failed :: TLS.TLSException -> IO a
        failed err = do
            waiting <- readIORef awaiting
            if waiting && certificateAlert err
                then throwIO $ ClientError $ InvalidAuthentication $
                    maybe "server requires a client certificate" (const "server refused the client certificate")
                        credential
                else throwIO (asIOException err)
    handshake <- try (TLS.handshake context)
    case handshake of
        Right () -> do
            version <- fmap TLS.infoVersion <$> TLS.contextGetInformation context
            unless (version == Just TLS.TLS13) $ writeIORef awaiting False
        Left err -> do
            reasons <- readIORef refused
            unless (null reasons) $ throwIO $ ClientError $ InvalidAuthentication $
                "server certificate rejected: " <> intercalate ", " (map show reasons)
            readIORef received >>= mapM_ (plaintextReply sock)
            failed err
    newConnectionWith sock Transport
        { transportSend = \requests ->
            TLS.sendData context (BL.fromChunks (packRequests requests)) `catch` failed
        -- A record at a time, whatever the size asked for.
        , transportRecv = \_ -> do
            bytes <- TLS.recvData context `catch` failed
            unless (B.null bytes) $ writeIORef awaiting False
            return bytes
        -- tls reads one record at a time, and gives all of it.
        , transportPending = return False
        , transportGather = gatherRecord sock gathered
        , transportClose = TLS.contextClose context
        }
  where
    name = fromMaybe host serverName
    defaults = TLS.defaultParamsClient name B.empty
    params refused awaiting = defaults
        { TLS.clientUseServerNameIndication = not (isAddress name)
        , TLS.clientShared = (TLS.clientShared defaults) { TLS.sharedCAStore = store }
        , TLS.clientHooks = (TLS.clientHooks defaults)
            { TLS.onCertificateRequest = \_ -> writeIORef awaiting True >> return credential
            -- tls's default checks, set here so that no change of default
            -- can turn them off; the certificate's purpose, which tls before
            -- 2.4.4 doesn't check; and that its key may sign, as every cipher
            -- suite offered needs, which tls checks only after this hook.
            -- Their reasons for refusing a certificate are kept, which tls's
            -- exception doesn't show on every version.
            , TLS.onServerCertificate = \caStore cache service chain -> do
                reasons <- validate HashSHA256 defaultHooks
                    defaultChecks
                        { checkLeafKeyPurpose = [KeyUsagePurpose_ServerAuth]
                        , checkLeafKeyUsage = [KeyUsage_digitalSignature]
                        }
                    caStore cache service chain
                writeIORef refused reasons
                return reasons
            }
        -- tls before 2.0.6 offers no cipher suites by default, and before
        -- 2.0, its strong ones include some without forward secrecy or AEAD.
        , TLS.clientSupported = (TLS.clientSupported defaults)
            { TLS.supportedVersions = [TLS.TLS13, TLS.TLS12]
            , TLS.supportedCiphers = filter forwardSecretAEAD ciphersuite_strong
            }
        }

-- | The backend, keeping the first bytes received through it, and receiving
-- nothing more once those can't start a TLS record, so that tls fails at once
-- on a plaintext reply rather than wait for a record's worth of it. While the
-- server may still refuse the client certificate, a send that finds the
-- connection reset is dropped, so that tls goes on to receive the server's
-- alert, which a reset leaves readable on Linux.
watching :: IORef (Maybe ByteString) -> IORef Bool -> TLS.Backend -> TLS.Backend
watching received awaiting backend = backend
    { TLS.backendSend = \bytes -> TLS.backendSend backend bytes `catch` \err -> do
        waiting <- readIORef awaiting
        unless (waiting && isResourceVanishedError err) $ throwIO err
    , TLS.backendRecv = \n -> do
        start <- readIORef received
        case start of
            Just bytes | not (startsRecord bytes) -> return B.empty
            _ -> do
                bytes <- TLS.backendRecv backend n
                modifyIORef' received (<|> Just bytes)
                return bytes
    }
  where
    -- A record's first byte is its type, from 20 (change_cipher_spec) to 24
    -- (heartbeat).
    startsRecord = maybe False (\(byte, _) -> byte >= 20 && byte <= 24) . B.uncons

-- | The backend, receiving first the bytes that @gatherRecord@ has received.
resuming :: IORef ByteString -> TLS.Backend -> TLS.Backend
resuming gathered backend = backend
    { TLS.backendRecv = \n -> do
        (bytes, rest) <- B.splitAt n <$> readIORef gathered
        writeIORef gathered rest
        if B.length bytes == n then return bytes else (bytes <>) <$> TLS.backendRecv backend (n - B.length bytes)
    }

-- | Receive once from the socket, no further than the end of a record's header,
-- or of the record. Gives how many bytes came, and whether all of the record
-- has. That is 'True' too at the end of the stream, for tls to find.
gatherRecord :: Socket -> IORef ByteString -> IO (Int, Bool)
gatherRecord sock gathered = do
    before <- readIORef gathered
    bytes <- N.recv sock (size before - B.length before)
    let record = before <> bytes
    writeIORef gathered record
    return (B.length bytes, B.null bytes || B.length record == size record)
  where
    -- The header is 5 bytes, and ends with the length of the rest.
    size record
        | B.length record < 5 = 5
        | otherwise = 5 + 256 * fromIntegral (B.index record 3) + fromIntegral (B.index record 4)

-- | Whether tls failed on the server's fatal alert that it refuses a client
-- certificate, or requires one: under TLS 1.3, after the handshake, and under
-- TLS 1.2, in place of the handshake message tls expected. Only tls's
-- messages tell these apart on every version.
certificateAlert :: TLS.TLSException -> Bool
certificateAlert err = case err of
    TLS.Terminated True message _ -> message `elem` map (("received fatal error: " <>) . show) alerts
    TLS.HandshakeFailed (TLS.Error_Packet_unexpected packet _) ->
        packet `elem` map (\alert -> "Alert [(AlertLevel_Fatal," <> show alert <> ")]") alerts
    _ -> False
  where
    alerts =
        [ TLS.CertificateRequired, TLS.BadCertificate, TLS.UnsupportedCertificate, TLS.CertificateRevoked
        , TLS.CertificateExpired, TLS.CertificateUnknown, TLS.UnknownCa, TLS.AccessDenied, TLS.DecryptError
        , TLS.HandshakeFailure
        ]

-- | Throw what memcached's plaintext reply in place of the handshake throws
-- as any reply, if the first bytes received, which tls read as a record
-- header, start one; the rest of its line is still to be read. The message
-- says that the port isn't serving TLS, except for the connection-limit line,
-- @ERROR Too many open connections@, which memcached sends to a new
-- connection, TLS or not, and which throws 'ServerError'. memcached without
-- TLS answers the handshake, which holds line feeds, with @ERROR@, or in
-- auth-file mode with @CLIENT_ERROR unauthenticated@.
plaintextReply :: Socket -> ByteString -> IO ()
plaintextReply sock received = unless (B.null received || not (any (received `B.isPrefixOf`) codes)) $ do
    unread <- newIORef received
    reply <- newConnectionWith sock Transport
        { transportSend = const (return ())
        , transportRecv = \n -> do
            held <- atomicModifyIORef' unread (B.empty,)
            if B.null held then N.recv sock n else return held
        , transportPending = not . B.null <$> readIORef unread
        , transportGather = return (0, True)
        , transportClose = return ()
        }
    response <- recvResponse reply
    void (responseStatus response) `catch` \err -> throwIO $ case err of
        ProtocolError ServerError{} -> err
        ProtocolError e -> ProtocolError e { protocolError = protocolError e <> notServingTLS }
        _ -> err
  where
    codes = ["ERROR", "CLIENT_ERROR", "SERVER_ERROR"]
    notServingTLS = " in reply to the TLS handshake; the port isn't serving TLS"

-- | A TLS failure as the t'Control.Exception.IOException' of a network
-- failure, with tls's message.
asIOException :: TLS.TLSException -> IOE.IOException
asIOException err = IOE.IOError Nothing IOE.ProtocolError "TLS" (show err) Nothing Nothing

-- | Pack consecutive requests greedily into chunks of at most 16 KiB, the
-- most a TLS record holds; a longer request is a chunk of its own.
-- 'TLS.sendData' sends each chunk in records of its own, so each record holds
-- whole requests or part of just one. memcached needs that to pipeline
-- requests over TLS. Otherwise it can read just part of a record and wait on
-- the socket while OpenSSL holds the rest, so the batch stalls: before 1.6.39
-- when it reads the rest of a value straight from the connection, and still
-- in 1.6.47 when it reads a record while its 16 KiB read buffer holds the
-- start of a request.
packRequests :: [ByteString] -> [ByteString]
packRequests [] = []
packRequests (request : requests) = B.concat (request : more) : packRequests rest
  where
    (more, rest) = fill (B.length request) requests
    fill size (next : others)
      | size' <= maxRecordSize = first (next :) (fill size' others)
      where size' = size + B.length next
    fill _ others = ([], others)

-- | The most data a TLS record holds. tls cuts a longer chunk into records of
-- this size, as the client negotiates no smaller limit (with
-- max_fragment_length or record_size_limit).
maxRecordSize :: Int
maxRecordSize = 16384

-- | Whether a cipher suite has forward secrecy and authenticated encryption,
-- as every one in tls 2's @ciphersuite_strong@ does.
forwardSecretAEAD :: TLS.Cipher -> Bool
forwardSecretAEAD cipher =
    TLS.cipherKeyExchange cipher `elem`
        [TLS.CipherKeyExchange_ECDHE_RSA, TLS.CipherKeyExchange_ECDHE_ECDSA, TLS.CipherKeyExchange_TLS13]
    && TLS.bulkAuthTagLen (TLS.cipherBulk cipher) > 0

-- | Whether the host is an IPv4 or IPv6 address, which SNI can't carry.
isAddress :: HostName -> Bool
isAddress host = ':' `elem` host || all (\c -> isDigit c || c == '.') host
