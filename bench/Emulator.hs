{-# LANGUAGE OverloadedStrings #-}

-- | Servers emulated in memory, for the overhead benchmarks. A client of them
-- does all of its own work, but its connections answer each request from a
-- store, as memcached 1.6 would, instead of sending it over the network.
module Emulator (emulatedServers, emulator, received) where

import           Control.Concurrent        (forkIO, killThread)
import           Control.Exception         (IOException, bracketOnError, catch)
import           Control.Monad             (foldM, forever)
import           Data.ByteString           (ByteString)
import qualified Data.ByteString           as B
import qualified Data.ByteString.Char8     as C
import qualified Data.ByteString.Internal  as BI
import qualified Data.ByteString.Unsafe    as BU
import           Data.IORef
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (fromMaybe, isJust, listToMaybe)
import           Data.Word                 (Word64)
import           Database.Memcache.Internal.Server (Server, ServerOptions, newServerWith)
import           Database.Memcache.Internal.Socket (Connection, Transport (..), newConnectionWith)
import           Database.Memcache.Types   (ServerSpec (..))
import           Foreign.Marshal.Utils     (copyBytes)
import           Foreign.Ptr               (castPtr, plusPtr)
import qualified Network.Socket            as N

-- | Servers for @optsServerSpecsToServers@, and an action that stops them.
-- Each server has a store of its own, and a listener on a loopback port whose
-- host and port replace its spec's, so that each has a name of its own on the
-- hash ring. The ports are 21211 and up, one for each server in turn, so that
-- the names are the same in every run, unless a port is taken. The listener
-- accepts connections and holds them open without reading or writing: the
-- client needs connected sockets, and looks at them before some requests, but
-- sends and receives through the store.
emulatedServers :: IO (ServerOptions -> [ServerSpec] -> IO [Server], IO ())
emulatedServers = do
  closers <- newIORef []
  ports <- newIORef 21211
  let server options spec = do
        (port, close) <- atomicModifyIORef' ports (\p -> (p + 1, p)) >>= listener
        atomicModifyIORef' closers (\cs -> (close : cs, ()))
        store <- newIORef $! Items 0 Map.empty
        newServerWith (emulate store) options spec { ssHost = "127.0.0.1", ssPort = show port }
  return (mapM . server, readIORef closers >>= sequence_)

-- | Listen on the loopback port, or on a free one if it is taken, holding
-- each connection open, until the action returned closes the listener and the
-- connections.
listener :: N.PortNumber -> IO (N.PortNumber, IO ())
listener preferred = do
  sock <- listenOn preferred `catch` \(_ :: IOException) -> listenOn 0
  held <- newIORef []
  acceptor <- forkIO $ forever $ do
    (connection, _) <- N.accept sock
    atomicModifyIORef' held (\cs -> (connection : cs, ()))
  port <- N.socketPort sock
  return (port, killThread acceptor >> N.close sock >> readIORef held >>= mapM_ N.close)
  where
    listenOn port = bracketOnError (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \sock -> do
      N.bind sock (N.SockAddrInet port (N.tupleToHostAddress (127, 0, 0, 1)))
      sock <$ N.listen sock 16

-- | A connection on the socket that answers from the store.
emulate :: Store -> N.Socket -> IO Connection
emulate store sock = do
  answering <- transport store
  newConnectionWith sock answering { transportClose = N.close sock }

-- | An emulated server's answers to requests, from a store of its own that
-- holds the keys and values, to time the emulator alone: without what its
-- connections do as a socket's would, which the client pays for.
emulator :: [(ByteString, ByteString)] -> IO (ByteString -> IO [ByteString])
emulator values = answer <$> (newIORef $! Items (fromIntegral (length values)) items)
  where items = Map.fromList [(k, newItem v "0" (decimal i)) | (i, (k, v)) <- zip [1 ..] values]

-- | A server's items.
type Store = IORef Items

-- | Items by key, as sent, and the CAS value last given out.
data Items = Items !Word64 !(Map.Map ByteString Item)

-- | A value, with its length, flags and CAS value as replies give them.
data Item = Item { value, size, flags, cas :: !ByteString }

-- | An item with the value, flags and CAS value.
newItem :: ByteString -> ByteString -> ByteString -> Item
newItem v = Item v (decimal (fromIntegral (B.length v)))

-- | A transport that answers the requests it sends into a buffer of replies,
-- which it then receives from. As the socket's transport does, it sends the
-- requests as one string, and receives into a new buffer.
transport :: Store -> IO Transport
transport store = do
  pending <- newIORef []
  return Transport
    { transportSend = \requests -> do
        replies <- answer store (B.concat requests)
        modifyIORef' pending (++ replies)
    , transportRecv = \n -> do
        (taken, rest) <- splitChunks n <$> readIORef pending
        writeIORef pending rest
        received n taken
    , transportClose = return ()
    }

-- | The chunks as a socket's receive of at most the given number of bytes
-- returns them: copied into a new buffer of that size, and from there into
-- one of their own size if they don't fill it.
received :: Int -> [ByteString] -> IO ByteString
received n chunks = BI.createAndTrim n $ \buffer -> foldM (copy buffer) 0 chunks
  where
    copy buffer offset chunk = BU.unsafeUseAsCStringLen chunk $ \(bytes, len) ->
      (offset + len) <$ copyBytes (buffer `plusPtr` offset) (castPtr bytes) len

-- | The first chunks, making at most the given number of bytes, splitting a
-- chunk if need be, and the chunks left.
splitChunks :: Int -> [ByteString] -> ([ByteString], [ByteString])
splitChunks room (chunk : chunks)
  | B.length chunk <= room = let (taken, rest) = splitChunks (room - B.length chunk) chunks in (chunk : taken, rest)
  | room > 0 = let (start, end) = B.splitAt room chunk in ([start], end : chunks)
splitChunks _ chunks = ([], chunks)

-- | Answer the commands in a request, in order.
answer :: Store -> ByteString -> IO [ByteString]
answer store request = case tokens of
  _ | B.null request -> return []
  "mg" : key : fs -> do
    Items _ items <- readIORef store
    (metaGet items key fs ++) <$> next rest
  "ms" : key : len : fs | Just (n, "") <- C.readInt len -> do
    let (new, rest') = B.splitAt n rest
    (++) <$> update (metaSet key new fs) <*> next (B.drop 2 rest')
  "md" : key : fs -> (++) <$> update (metaDelete key fs) <*> next rest
  "ma" : key : fs -> (++) <$> update (metaArith key fs) <*> next rest
  ["mn"] -> ("MN\r\n" :) <$> next rest
  ["version"] -> ("VERSION 1.6.24\r\n" :) <$> next rest
  _ -> ("ERROR\r\n" :) <$> next rest
  where
    (line, rest) = B.drop 1 <$> B.break (== 10) request
    -- As memcached does, split on spaces alone, without the CR.
    tokens = filter (not . B.null) (C.split ' ' (fromMaybe line (B.stripSuffix "\r" line)))
    next = answer store
    update = atomicModifyIORef' store

-- | mg: the value and the flags asked for, or a miss.
metaGet :: Map.Map ByteString Item -> ByteString -> [ByteString] -> [ByteString]
metaGet items key fs = case Map.lookup key items of
  Nothing -> ["EN\r\n" | "q" `notElem` fs]
  Just item
    | "v" `elem` fs -> reply ("VA " : size item : returned (Just item) fs) : [value item, "\r\n"]
    | otherwise -> [reply ("HD" : returned (Just item) fs)]

-- | ms: store the value as the mode says, if the CAS value given matches.
metaSet :: ByteString -> ByteString -> [ByteString] -> Items -> (Items, [ByteString])
metaSet key new fs state@(Items counter items) = case outcome of
    Right item -> (Items next (Map.insert key item items), [reply ("HD" : returned (Just item) fs)])
    -- memcached gives a store it refuses a CAS value of 0.
    Left code -> (state, [reply (code : returned (Just (newItem "" "0" "0")) fs)])
  where
    next = counter + 1
    outcome = case (Map.lookup key items, token 'C' fs, fromMaybe "S" (token 'M' fs)) of
      (Nothing, Just _, _) -> Left "NF"
      (Just old, Just given, _) | given /= cas old -> Left "EX"
      (Just _, _, "E") -> Left "NS"
      (Nothing, _, mode) | mode `elem` ["R", "A", "P"] -> Left "NS"
      (Just old, _, "A") -> Right (newItem (value old <> new) (flags old) (decimal next))
      (Just old, _, "P") -> Right (newItem (new <> value old) (flags old) (decimal next))
      _ -> Right (newItem new (fromMaybe "0" (token 'F' fs)) (decimal next))

-- | md: delete the item, if the CAS value given matches.
metaDelete :: ByteString -> [ByteString] -> Items -> (Items, [ByteString])
metaDelete key fs state@(Items counter items) = case (Map.lookup key items, token 'C' fs) of
  (Nothing, _) -> (state, [reply ("NF" : returned Nothing fs)])
  (Just item, Just given) | given /= cas item -> (state, [reply ("EX" : returned Nothing fs)])
  _ -> (Items counter (Map.delete key items), [reply ("HD" : returned Nothing fs)])

-- | ma: add to or subtract from a number, or create it with the initial value.
metaArith :: ByteString -> [ByteString] -> Items -> (Items, [ByteString])
metaArith key fs state@(Items counter items) = case Map.lookup key items of
  Nothing
    | isJust (token 'N' fs) -> put "0" 0 (fromMaybe 0 (number =<< token 'J' fs))
    | otherwise -> (state, [reply ("NF" : returned Nothing fs)])
  Just item
    | Just given <- token 'C' fs, given /= "0", given /= cas item -> (state, [reply ("EX" : returned Nothing fs)])
    | Just n <- number (C.dropWhileEnd (== ' ') (value item)) ->
        put (flags item) (B.length (value item)) (if decrement then n - min n delta else n + delta)
    | otherwise -> (state, ["CLIENT_ERROR cannot increment or decrement non-numeric value\r\n"])
  where
    delta = fromMaybe 1 (number =<< token 'D' fs)
    decrement = token 'M' fs `elem` [Just "D", Just "d", Just "-"]
    -- As memcached does, pad a number shorter than the one it replaces with
    -- spaces, to the old one's length.
    put itemFlags width n = (Items next (Map.insert key item items), answered)
      where
        next = counter + 1
        text = decimal n
        item = newItem (text <> C.replicate (width - B.length text) ' ') itemFlags (decimal next)
        answered
          | "v" `elem` fs = [reply ("VA " : decimal (fromIntegral (B.length text)) : returned (Just item) fs), text, "\r\n"]
          | otherwise = [reply ("HD" : returned (Just item) fs)]

-- | The flags a reply returns, for those asked for, in their order.
returned :: Maybe Item -> [ByteString] -> [ByteString]
returned item = concatMap $ \f -> case (C.uncons f, item) of
  (Just ('O', _), _) -> [" ", f]
  (Just ('f', _), Just i) -> [" f", flags i]
  (Just ('c', _), Just i) -> [" c", cas i]
  _ -> []

-- | The rest of the first flag with the letter, such as the number of @O123@.
token :: Char -> [ByteString] -> Maybe ByteString
token letter fs = listToMaybe [rest | f <- fs, Just (l, rest) <- [C.uncons f], l == letter]

-- | A reply line from its pieces.
reply :: [ByteString] -> ByteString
reply pieces = B.concat (pieces ++ ["\r\n"])

decimal :: Word64 -> ByteString
decimal = C.pack . show

-- | A number of 64 bits, written in decimal as memcached reads one.
number :: ByteString -> Maybe Word64
number text = case C.readInteger text of
  Just (n, rest) | B.null rest, n >= 0, n <= toInteger (maxBound :: Word64) -> Just (fromInteger n)
  _ -> Nothing
