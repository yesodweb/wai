{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE RankNTypes #-}

module Network.Wai.Handler.Warp.Counter (
    Counter,
    newCounter,
    HasDecreased (..),
    waitForZero,
    waitForZeroFor,
    forkConnection,
    waitForDecreased,
    getCount,
    getCountSTM,
    threadManager,
) where

import Control.Concurrent.STM
import Control.Monad (when)
import Control.Exception (onException)
import Data.IORef (atomicModifyIORef', newIORef)
import System.ThreadManager (
    ThreadManager,
    countManaged,
    forkManagedByFinally,
    newThreadManager,
    waitUntilAllGone,
    waitUntilAllGoneFor,
 )

-- | The connections of a server: how many there are, and which threads
--   are serving them.
--
--   Both come from the 'ThreadManager', which counts a connection from
--   when the accept loop keeps a place for it -- before the thread that
--   will serve it has been scheduled, which is too late for a graceful
--   shutdown to notice it.
newtype Counter = Counter ThreadManager

newCounter :: IO Counter
newCounter = Counter <$> newThreadManager

-- | The manager owning the connections, for supervising them.
threadManager :: Counter -> ThreadManager
threadManager (Counter tm) = tm

waitForZero :: Counter -> IO ()
waitForZero (Counter tm) = waitUntilAllGone tm

-- | Waits like 'waitForZero', but for at most the microseconds specified.
-- Returns 'True' when no connection is left.
waitForZeroFor :: Counter -> Int -> IO Bool
waitForZeroFor (Counter tm) = waitUntilAllGoneFor tm

data HasDecreased = HasDecreased | NoConnections | StillOpen
    deriving (Eq, Show)

-- | Waits for a connection to end, for at most 'decreaseWait'.  The accept
-- loop calls 'waitForDecreased' when file descriptors run out, and after
-- 'decreaseWait' checks again whether the loop has to stop.  With no
-- connection to wait for, 'waitForDecreased' still waits for
-- 'decreaseWait' and returns 'NoConnections'.  Returning immediately would
-- make the accept loop spin, because accept fails again immediately while
-- the descriptors stay exhausted.
waitForDecreased :: Counter -> IO HasDecreased
waitForDecreased (Counter tm) = do
    n0 <- atomically $ countManaged tm
    late <- registerDelay decreaseWait
    let expired = readTVar late >>= check
    if n0 <= 0
        then NoConnections <$ atomically expired
        else atomically $
            ( do
                n <- countManaged tm
                check (n < n0)
                pure HasDecreased
            )
                `orElse` (StillOpen <$ expired)

-- | Microseconds for which 'waitForDecreased' waits at most: one second
-- keeps the accept loop responsive to a stop.
decreaseWait :: Int
decreaseWait = 1_000_000

-- | Makes a thread with 'settingsFork', which is passed as the second
-- argument, to serve a connection.  The connection is counted before the
-- fork, not when the thread starts.  Counted by the thread, it could be
-- missed by a 'waitForZero' running before the thread starts, and the
-- server would stop without serving it.
forkConnection
    :: Counter
    -> (((forall x. IO x -> IO x) -> IO ()) -> IO ())
    -- ^ The fork from the settings
    -> ((forall x. IO x -> IO x) -> IO ())
    -- ^ Serving the connection
    -> IO ()
    -- ^ Run instead when no thread serves the connection: when the fork
    --   fails, or when the manager stops before recording the thread
    -> IO ()
forkConnection (Counter tm) fork io refused = do
    -- Either the serving thread or 'abandon' claims the connection, and
    -- only the first claim runs.
    claimed <- newIORef False
    let claim = atomicModifyIORef' claimed $ \b -> (True, not b)
        abandon = claim >>= \won -> when won refused
    forkManagedByFinally
        tm
        fork
        "Warp just forked"
        (\unmask -> claim >>= \won -> when won $ io unmask)
        abandon
        `onException` abandon

-- | Get the current count of open connections.
--
-- @since 3.4.11
getCount :: Counter -> IO Int
getCount = atomically . getCountSTM

-- | Get the current count in an 'STM' transaction.
--
-- @since 3.4.13
getCountSTM :: Counter -> STM Int
getCountSTM (Counter tm) = countManaged tm
