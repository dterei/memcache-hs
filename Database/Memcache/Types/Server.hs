{-# LANGUAGE RecordWildCards #-}

{-|
Module      : Database.Memcache.Types.Server
Description : The Server type
Copyright   : (c) David Terei, 2016
License     : BSD
Maintainer  : code@davidterei.com
Stability   : stable
Portability : GHC

The 'Server' type, with all its fields. "Database.Memcache.Internal.Server"
exports it with only some of them; "Database.Memcache.Internal.Cluster" also
sets 'slotTaken'. Not exposed.
-}
module Database.Memcache.Types.Server (
        Server(..), Slot
    ) where

import           Database.Memcache.Internal.Lookup (Lookup)
import           Database.Memcache.Internal.Socket (Connection)
import           Database.Memcache.Types        (Authentication)

import           Data.IORef
import           Data.Ord                       (comparing)
import           Data.Pool                      (Pool)
import           Data.Time.Clock.POSIX          (POSIXTime)
import           GHC.Conc                       (TVar)
import           Network.Socket                 (HostName, ServiceName, Socket)

-- | Memcached server connection.
data Server = Server {
        -- | Hash of the server's host and port. The 'Eq' and 'Ord' instances
        -- compare it first, and then the host and port, so two servers whose
        -- hashes collide are still different servers.
        sid    :: {-# UNPACK #-} !Int,
        -- | Connection pool to server. It holds slots rather than
        -- connections, so that waiting for a free slot is all a request does
        -- before it holds one; it connects afterwards, if it needs to.
        pool   :: Pool Slot,
        -- | Hostname of server.
        addr   :: !HostName,
        -- | Port number of server.
        port   :: !ServiceName,
        -- | Credentials for server.
        auth   :: !Authentication,
        -- | When did the server fail? 0 if it is alive.
        failed :: IORef POSIXTime,
        -- | Bumped by @closeAll@. A connection opened in an earlier generation
        -- is closed instead of being used again or returned to the pool.
        -- @keyedBatchOp@ takes servers sharing it for copies of one server,
        -- so a copy must keep its host and port.
        generation :: IORef Int,
        -- | Set to 'True' by @withSocket@ as soon as it holds a slot. Cluster
        -- operations give each attempt a copy of the server with a new one,
        -- so that a timeout can tell an attempt still waiting for a slot,
        -- which never reached the server, from one that has taken a slot.
        -- 'Nothing' on the server itself.
        slotTaken :: Maybe (IORef Bool),
        -- | How many requests are waiting for a connection, as others hold
        -- them all. A batch operation that holds one then reads this server's
        -- replies before the others' (see @keyedBatchOp@).
        waiting :: TVar Int,
        -- | The server's host lookup, while one runs. New connections wait
        -- for it rather than start another.
        hostLookup :: Lookup,
        -- | Makes each new connection from its connected socket: plainly,
        -- or with a TLS handshake.
        fromSocket :: Socket -> IO Connection
    }

-- | A place in a server's pool for one connection, which @withSocket@ opens
-- when a request first needs it. The connection is paired with the
-- 'generation' it was opened in.
type Slot = IORef (Maybe (Int, Connection))

instance Show Server where
  show Server{..} =
    "Server [" ++ show sid ++ "] " ++ addr ++ ":" ++ show port

-- | Servers are equal when they have the same host, port and @sid@, whatever
-- their pools, credentials and failure state. @newServerDefault@ sets @sid@
-- to a hash of the host and port, so the servers it makes for the same host
-- and port are equal, even for different clients; a custom
-- @optsServerSpecsToServers@ can set it to anything.
instance Eq Server where
    x == y = comparedFields x == comparedFields y

-- | Servers are ordered by @sid@, then by host, then by port.
instance Ord Server where
    compare = comparing comparedFields

-- | What the 'Eq' and 'Ord' instances compare. The 'sid' comes first, so
-- servers whose hashes differ keep the order they had when the instances
-- compared nothing else.
comparedFields :: Server -> (Int, HostName, ServiceName)
comparedFields s = (sid s, addr s, port s)
