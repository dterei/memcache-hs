{-|
Module      : Database.Memcache.Timeout
Description : Timeouts that share a thread
Copyright   : (c) David Terei, 2026
License     : BSD
Maintainer  : code@davidterei.com
Stability   : internal
Portability : GHC

The timeouts of a cluster's requests, all watched by one thread. A request can
start its time again, as the batches of "Database.Memcache.Internal.Cluster" do
for each reply. Not exposed.

'System.Timeout.timeout' sets a timer for each request instead, in a queue that
the whole program shares. A change to that queue is stored as a thunk, and a
thread that is paused while it evaluates one holds up every thread that changes
the queue after it. With many busy threads, much of their time can go on that.
-}
module Database.Memcache.Timeout (
        Timeouts, newTimeouts, timeoutRestartable, nextLook
    ) where

import           Control.Concurrent       (ThreadId, forkIOWithUnmask, killThread, myThreadId, threadDelay, throwTo)
import           Control.Concurrent.MVar  (MVar, isEmptyMVar, newEmptyMVar, takeMVar, tryPutMVar)
import qualified Control.Exception        as E
import           Control.Monad            (foldM, unless, void, when, (<$!>))
import           Data.IORef               (IORef, atomicWriteIORef, newIORef, readIORef)
import           Data.Maybe               (fromMaybe, isNothing)
import           GHC.Clock                (getMonotonicTimeNSec)
import           GHC.Conc                 (STM, TVar, ThreadStatus (..), atomically, newTVarIO, readTVar, readTVarIO,
                                           retry, threadStatus, writeTVar)

-- | A time limit in microseconds, the thread that watches, if any, or that is
-- about to fork the one that will, and the actions running under the limit,
-- some of which may have finished. Then how often it has looked at them.
data Timeouts = Timeouts !Int !(TVar (Maybe ThreadId, [Running])) !(TVar Int)

data Running = Running
  { worker   :: !ThreadId
  -- | On the monotonic clock, in nanoseconds.
  , deadline :: !(IORef Integer)
  -- | Filled by the action once it finishes, or before that by a thread that
  -- is to interrupt it, with its own id.
  , lock     :: !(MVar (Maybe ThreadId))
  }

newTimeouts :: Int -> IO Timeouts
newTimeouts usecs = Timeouts usecs <$> newTVarIO (Nothing, []) <*> newTVarIO 0

-- | Give a transaction that waits until the thread that watches next looks at
-- the running actions, which it does every 10 ms or so.
nextLook :: Timeouts -> IO (STM ())
nextLook (Timeouts _ _ looks) = do
    before <- readTVarIO looks
    return $ readTVar looks >>= \now -> when (now == before) retry

-- | Like 'System.Timeout.timeout', but the action is given an action that
-- starts its time again, from the moment it is run. As with
-- 'System.Timeout.timeout', a time below zero means none, and zero gives
-- 'Nothing' without running the action.
timeoutRestartable :: Timeouts -> (IO () -> IO a) -> IO (Maybe a)
timeoutRestartable timeouts@(Timeouts usecs running _) action
    | usecs < 0 = Just <$> action (return ())
    | usecs == 0 = return Nothing
    | otherwise = do
        !mine <- Running <$> myThreadId <*> (newIORef =<< later) <*> newEmptyMVar
        E.handleJust (\e -> if e == TimedOut (lock mine) then Just () else Nothing) (const (return Nothing)) $
            E.bracket_ (start mine) (E.uninterruptibleMask_ (finish mine)) $
                Just <$> action (later >>= atomicWriteIORef (deadline mine))
  where
    later = (+ toInteger usecs * 1000) <$!> nanoseconds

    start mine = do
        (unwatched, watcher) <- atomically $ do
            (current, others) <- readTVar running
            let !watcher = fromMaybe (worker mine) current
            writeTVar running (Just watcher, mine : others)
            return (isNothing current, watcher)
        -- After forkProcess the child has the state, but not the thread.
        ended <- (`elem` [ThreadFinished, ThreadDied]) <$> threadStatus watcher
        when (unwatched || ended) $ void $ forkIOWithUnmask $ \unmask -> unmask (watch timeouts watcher)

    finish mine = do
        first <- tryPutMVar (lock mine) Nothing
        unless first $ takeMVar (lock mine) >>= mapM_ killThread

-- | Take over from the given thread, unless another has, and interrupt the
-- actions whose time runs out, until none is running. Finished actions stay on
-- the list until this looks through it, so it does that every 10 ms, before
-- many build up. With many still running it waits longer, or looking would take
-- much of the time. It never waits longer than the limit, so it sees each
-- action by about when the action's time runs out.
watch :: Timeouts -> ThreadId -> IO ()
watch (Timeouts usecs running looks) before = do
    me <- myThreadId
    replaced <- atomically $ do
        (watcher, actions) <- readTVar running
        let replaced = watcher == Just before
        when replaced $ writeTVar running (Just me, actions)
        return replaced
    when replaced $ go me (period 0)
  where
    period left = min usecs (10000 + 10 * left)

    go me wait = do
        threadDelay wait
        atomically $ readTVar looks >>= \n -> writeTVar looks $! n + 1
        actions <- atomically $ (snd <$> readTVar running) <* writeTVar running (Just me, [])
        now <- nanoseconds
        left <- foldM (check now) [] actions
        rest <- atomically $ do
            rest <- (map snd left ++) . snd <$> readTVar running
            writeTVar running $! if null rest then (Nothing, []) else (Just me, rest)
            return rest
        unless (null rest) $ go me $ minimum (period (length left) : map (untilEnd now . fst) left)

    untilEnd now end = fromInteger (min (toInteger usecs) ((end - now) `div` 1000 + 1))

    check now left one = do
        unfinished <- isEmptyMVar (lock one)
        end <- readIORef (deadline one)
        if unfinished && end <= now
            then left <$ interrupt one
            else return (if unfinished then (end, one) : left else left)

    -- In a thread of its own, as throwTo waits for an action that can't be
    -- interrupted yet.
    interrupt one = forkIOWithUnmask $ \unmask -> unmask $ do
        claimed <- tryPutMVar (lock one) . Just =<< myThreadId
        when claimed $ throwTo (worker one) (TimedOut (lock one))

nanoseconds :: IO Integer
nanoseconds = toInteger <$> getMonotonicTimeNSec

-- | Thrown by 'timeoutRestartable' to the action it runs, once the action's
-- time has run out. Each call catches only the one with its own lock. Like
-- the exception of 'System.Timeout.timeout', it is asynchronous, so that
-- handlers for synchronous exceptions let it through.
newtype TimedOut = TimedOut (MVar (Maybe ThreadId))
  deriving Eq

instance Show TimedOut where
  show _ = "<<timeout>>"

instance E.Exception TimedOut where
  toException = E.asyncExceptionToException
  fromException = E.asyncExceptionFromException
