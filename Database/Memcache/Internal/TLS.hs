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
        TLSSettings, loadTLSSettings, connectTLS, packRequests
    ) where

import           Database.Memcache.Internal.Socket (Connection, Transport (..), newConnectionWith)

import           Control.Monad              (when)
import           Data.Bifunctor             (first)
import           Data.ByteString            (ByteString)
import qualified Data.ByteString            as B
import qualified Data.ByteString.Lazy       as BL
import           Data.Char                  (isDigit)
import           Data.Maybe                 (fromMaybe)
import           Data.X509                  (CertificateChain (..),
                                             ExtKeyUsagePurpose (KeyUsagePurpose_ServerAuth),
                                             HashALG (HashSHA256))
import           Data.X509.CertificateStore (CertificateStore, listCertificates, readCertificateStore)
import           Data.X509.File             (PEMError (..))
import           Data.X509.Validation       (checkLeafKeyPurpose, defaultChecks, defaultHooks, validate)
import           Network.Socket             (HostName, Socket)
import qualified Network.TLS                as TLS
import           Network.TLS.Extra.Cipher   (ciphersuite_strong)
import           System.X509                (getSystemCertificateStore)
import           UnliftIO.Exception         (catch)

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
-- may be used by a server, and is for their server name, or else the host.
-- That name is sent for SNI, unless it is an IP address.
--
-- Closing the connection closes the socket without a @close_notify@ alert,
-- which memcached doesn't need, so that closing can't block or throw.
connectTLS :: TLSSettings -> HostName -> Socket -> IO Connection
connectTLS (TLSSettings store serverName credential) host sock = do
    context <- TLS.contextNew sock params
    TLS.handshake context
    newConnectionWith sock Transport
        { transportSend = TLS.sendData context . BL.fromChunks . packRequests
        -- A record at a time, whatever the size asked for.
        , transportRecv = const (TLS.recvData context)
        , transportClose = TLS.contextClose context
        }
  where
    name = fromMaybe host serverName
    defaults = TLS.defaultParamsClient name B.empty
    params = defaults
        { TLS.clientUseServerNameIndication = not (isAddress name)
        , TLS.clientShared = (TLS.clientShared defaults) { TLS.sharedCAStore = store }
        , TLS.clientHooks = (TLS.clientHooks defaults)
            { TLS.onCertificateRequest = const (return credential)
            -- tls's default checks, set here so that no change of default
            -- can turn them off, and the certificate's purpose, which tls
            -- before 2.4.4 doesn't check.
            , TLS.onServerCertificate = validate HashSHA256 defaultHooks
                defaultChecks { checkLeafKeyPurpose = [KeyUsagePurpose_ServerAuth] }
            }
        -- tls before 2.0.6 offers no cipher suites by default, and before
        -- 2.0, its strong ones include some without forward secrecy or AEAD.
        , TLS.clientSupported = (TLS.clientSupported defaults)
            { TLS.supportedVersions = [TLS.TLS13, TLS.TLS12]
            , TLS.supportedCiphers = filter forwardSecretAEAD ciphersuite_strong
            }
        }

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
