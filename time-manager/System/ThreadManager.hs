{-# LANGUAGE CPP #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A thread manager.
--   The manager has responsibility to kill managed threads.
--
-- Because this is based on the accompanying "System.TimeManager" module,
-- the same caveats apply:
--
--   * Only works for GHC.
--   * Only works with a threaded runtime.
--   * Users of older versions should check the current semantics.
--   * Using 32-bit systems means the max timeout is @'maxBound' :: Int@
--     (2147483647) microseconds, which is less than 36 minutes.
--   * Using the same 'Handle' in different threads might cause issues in some
--     edge cases. (i.e. using cancel/pause in one thread, and resume in another)
module System.ThreadManager (
    ThreadManager,
    newThreadManager,
    withThreadManager,
    stopAfter,
    stopAfterWithResult,
    stopGracefullyAfter,
    waitStoppingSTM,
    KilledByThreadManager (..),

    -- * Fork
    Reservation,
    reserveManaged,
    takeReservation,
    forkManaged,
    forkManagedFinally,
    forkManagedUnmask,
    forkManagedUnmaskFinally,
    forkManagedBy,
    forkManagedByFinally,
    forkManagedTimeout,
    forkManagedTimeoutFinally,

    -- * Results
    Managed,
    forkManagedResult,
    ManagedThreadStopped (..),
    ManagedThreadKilled (..),
    managedThreadId,
    waitManagedSTM,
    pollManagedSTM,
    waitManaged,
    waitEitherManaged,
    waitEitherManagedSTM,

    -- * Synchronization
    waitUntilAllGone,
    waitUntilAllGoneFor,
    isAllGone,
    countManaged,
) where

import Control.Applicative ((<|>))
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception (
    AssertionFailed (..),
    Exception (..),
    SomeException (..),
 )
import qualified Control.Exception as E
import Control.Monad (unless, void, when, (<=<))
import Data.Foldable (forM_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GHC.Conc.Sync (labelThread)
#if __GLASGOW_HASKELL__ >= 908
import GHC.Conc.Sync (fromThreadId)
#endif
import System.Mem.Weak (Weak, deRefWeak)
import qualified System.TimeManager as T

----------------------------------------------------------------

-- | A record of the threads forked with it, so that they can be stopped
--   together.  It is not a thread itself: its functions run in the
--   threads which call them.
data ThreadManager = ThreadManager
    { managedThreads :: TVar ManagedThreads
    , reservedPlaces :: TVar Int
    -- ^ Places kept by 'reserveManaged' for threads not started yet.
    , managerStopped :: TVar Bool
    -- ^ Stopped by 'stopAfter'.  A thread which registers after that
    --   is refused, and does not run its body: it was forked before the
    --   stop and would otherwise run on with nobody owning it.
    }

type Key = Word64
type ManagedThreads = Map Key ManagedThread

----------------------------------------------------------------

-- The 'IORef' keeps the kills of the timeout of 'forkManagedTimeout'
-- and of 'stopAfter' in order with each other and with the thread's end:
-- once the thread is finishing, no kill is decided on, and one decided on
-- before is waited for there and caught, rather than cutting the cleanup
-- short or landing after the thread has left.
data ManagedThread = ManagedThread (Weak ThreadId) (IORef Kill)

data Kill
    = Alive
    | -- | Thrown by a thread of its own, filled once the exception is
      --   taken.  A thread is killed once: one which takes the exception
      --   and carries on breaks the contract, and is not chased.
      Killing (MVar ())
    | -- | Whether it was killed.
      Finishing Bool

----------------------------------------------------------------

-- | Create a thread manager.
--
-- A manager owns threads; it does not time them out.  A caller which wants
-- both passes its own 'T.Manager' to 'forkManagedTimeout'.
newThreadManager :: IO ThreadManager
newThreadManager = do
    managedThreads <- newTVarIO Map.empty
    reservedPlaces <- newTVarIO 0
    managerStopped <- newTVarIO False
    return ThreadManager{..}

----------------------------------------------------------------

-- | A reservation for a thread which is about to be forked, made by
--   'reserveManaged'.  A reservation counts as one thread in
--   'countManaged' until the thread records itself with
--   'takeReservation'.
--
--   A reservation is needed because only the thread itself can record
--   the thread, with its own 'ThreadId'.  A caller which forks with a
--   function that does not return the 'ThreadId' cannot record the new
--   thread, so the reservation keeps the new thread counted until the
--   new thread starts.
newtype Reservation = Reservation (IORef Bool)

-- | Makes a reservation for a thread about to be forked (see
--   t'Reservation').  From the call of 'reserveManaged', 'countManaged'
--   counts the reservation as a thread, so a caller which waits for all
--   the threads to end, e.g. with 'waitUntilAllGone', also waits for the
--   thread being forked.  Pass the reservation to 'takeReservation' in
--   the new thread.
--
--   A reservation which is never taken is never released, so if the fork
--   fails after 'reserveManaged', the manager keeps counting the
--   reservation.
reserveManaged :: ThreadManager -> IO Reservation
reserveManaged ThreadManager{..} = E.mask_ $ do
    atomically $ modifyTVar' reservedPlaces (+ 1)
    Reservation <$> newIORef False

-- | Runs the given code in the calling thread as a managed thread, using
--   a reservation made by 'reserveManaged'.  Call 'takeReservation' at
--   the start of a thread forked after 'reserveManaged', e.g.:
--
-- > rsv <- reserveManaged mgr
-- > _ <- myFork $ takeReservation mgr rsv code
--
--   The thread is recorded by the manager before the reservation is
--   released, so 'countManaged' counts the thread all the time, from
--   'reserveManaged' until the code ends.  When the code ends, the thread
--   is removed from the manager.
--
--   If the manager already refuses new threads (see 'stopAfter'), the
--   code is not run, the reservation is released, and 'takeReservation'
--   returns immediately.
--
--   The reservation must be one made by the given manager.  Taking one
--   made by another manager lowers the count of the given manager instead
--   of the other's: the other manager never reaches zero, and once the
--   count of the given manager goes negative, 'countManaged', 'isAllGone'
--   and 'waitUntilAllGone' throw 'AssertionFailed'.
takeReservation :: ThreadManager -> Reservation -> IO () -> IO ()
takeReservation mgr rsv io = taking mgr rsv (return ()) $ \_ -> io

-- | Giving a place back, at most once however often this is called: the
--   thread which takes it gives it back, and so does a caller whose fork
--   throws, and only one of them can have it.
release :: ThreadManager -> Reservation -> IO ()
release ThreadManager{..} (Reservation ref) = E.mask_ $ do
    taken <- atomicModifyIORef' ref (\b -> (True, b))
    unless taken $ atomically $ modifyTVar' reservedPlaces (subtract 1)

----------------------------------------------------------------

-- | The asynchronous exception which a manager sends to its threads to
--   stop them: when the action given to 'stopAfter', 'stopGracefullyAfter'
--   or 'withThreadManager' ends, and when the timeout of
--   'forkManagedTimeout' fires.
--
--   A thread which receives t'KilledByThreadManager' from its own manager
--   ends quietly: the exception is not rethrown, so nothing is printed.
--   A t'KilledByThreadManager' from elsewhere, e.g. from another manager,
--   is rethrown like any other exception.
--
--   @Just e@ means that the action given to 'stopAfter' and the like
--   ended with the exception @e@.  'Nothing' means that the action ended
--   normally, or that the timeout fired.
data KilledByThreadManager = KilledByThreadManager (Maybe SomeException)
    deriving (Show)

instance Exception KilledByThreadManager where
    toException = E.asyncExceptionToException
    fromException = E.asyncExceptionFromException

-- | Runs an action with a new t'ThreadManager', which is passed to the
--   action.  When the action ends, normally or with an exception:
--
--   * the manager refuses new threads: even if a new thread has been
--     spawned, it terminates immediately without running its code,
--     though the cleanup given to 'forkManagedFinally' and the like
--     still runs;
--
--   * the remaining threads are sent t'KilledByThreadManager';
--
--   * 'withThreadManager' waits for at most the given number of
--     microseconds for them to finish their cleanups and end, and then
--     returns.  Threads which have not ended by then are left.
--
--   The action forks the threads to be managed with the manager, e.g.:
--
-- > withThreadManager 1_000_000 $ \mgr ->
-- >     forever $ do
-- >         (sock, _) <- accept listenSock
-- >         forkManagedFinally mgr "conn" (serve sock) (close sock)
--
--   To let threads end by themselves before they are killed, use
--   'stopGracefullyAfter' inside the action.
--
--   If an exception arrives during the wait, the wait ends, and that
--   exception is thrown instead of the action's result.
--
-- @since 0.5.3
withThreadManager :: Int -> (ThreadManager -> IO a) -> IO a
withThreadManager cap action = do
    mgr <- newThreadManager
    stopAfterWithResult mgr (action mgr) $ \r -> do
        void $ waitUntilAllGoneFor mgr cap
        either E.throwIO return r

-- | Runs an action, and stops the manager when the action ends,
-- normally or with an exception:
--
-- * the manager refuses new threads: even if a new thread has been
--   spawned, it terminates immediately without running its code,
--   though the cleanup given to 'forkManagedFinally' and the like
--   still runs;
--
-- * the remaining threads are sent t'KilledByThreadManager';
--
-- * the cleanup runs, given the exception the action ended with, if
--   any.  The exception is then rethrown.
--
-- This does not wait for the threads to end.  They stay counted by
-- 'countManaged' until they end, so a caller which frees what they use
-- waits for them with 'waitUntilAllGone' first, e.g.:
--
-- > server db listenSock = do
-- >     mgr <- newThreadManager
-- >     stopAfter mgr (serve mgr) $ \_ -> do
-- >         waitUntilAllGone mgr -- no thread uses db any more
-- >         closeDB db
-- >   where
-- >     serve mgr = forever $ do
-- >         (sock, _) <- accept listenSock
-- >         forkManagedFinally mgr "conn" (handle db sock) (close sock)
--
-- A thread which catches t'KilledByThreadManager' and never ends is
-- counted forever, and then 'waitUntilAllGone' never returns.  To wait
-- for a limited time, use 'waitUntilAllGoneFor'.
stopAfter :: ThreadManager -> IO a -> (Maybe SomeException -> IO ()) -> IO a
stopAfter mgr action cleanup =
    stopAfterWithResult mgr action $ \mResult ->
        case mResult of
            Left err -> do
                cleanup (Just err)
                E.throwIO err
            Right result -> do
                cleanup Nothing
                return result

-- | Generalization of 'stopAfter' where the cleanup handler is allowed to construct the final result
--
-- Unlike in 'stopAfter', if an exception is thrown, it is not re-thrown after the cleanup
-- handler completes; the cleanup handler itself can decide to rethrow it or compute a result.
--
-- @since 0.3.2
stopAfterWithResult
    :: ThreadManager -> IO a -> (Either SomeException a -> IO b) -> IO b
stopAfterWithResult mgr@ThreadManager{..} action cleanup = do
    E.mask $ \unmask -> do
        ma <- E.try $ unmask action
        -- The threads are left in the map rather than taken out of it:
        -- 'throwTo' waits for the exception to be taken, not for the
        -- thread to be gone, and a manager which reports that it owns
        -- nothing while its threads are still unwinding is no use to a
        -- caller which frees what they were using.  They should take
        -- themselves out as they end, and 'managerStopped' is what keeps
        -- new ones from arriving.
        atomically $ writeTVar managerStopped True
        killAll mgr ma
        cleanup ma

-- | Killing every thread the manager has, telling them how the action
--   ended.  This does not wait for the exceptions to be taken: a thread
--   in a foreign call takes one only once the call returns, and the
--   others are not to wait for it.  A thread killed before, by its timeout
--   or an earlier stop, is unwinding and is not killed again.
killAll :: ThreadManager -> Either SomeException a -> IO ()
killAll ThreadManager{..} ma = do
    ths <- Map.elems <$> readTVarIO managedThreads
    let ex = KilledByThreadManager $ either Just (const Nothing) ma
    forM_ ths $ \(ManagedThread wtid ref) -> killWith wtid ref ex

-- | Like 'stopAfter', but the threads get time to end by themselves
-- before they are sent t'KilledByThreadManager'.  When the action ends,
-- normally or with an exception:
--
-- * the manager refuses new threads, as in 'stopAfter', and
--   'waitStoppingSTM' succeeds;
--
-- * 'stopGracefullyAfter' waits for at most the given number of
--   microseconds for the threads to end by themselves;
--
-- * the threads still running after that are sent
--   t'KilledByThreadManager';
--
-- * the cleanup runs, given the exception the action ended with, if
--   any.  The exception is then rethrown.
--
-- The threads learn of the stop from 'waitStoppingSTM'.  A thread
-- blocked on a socket, for example, passes it to @recvWith@ of the
-- network package, which then returns @Left@:
--
-- > server db listenSock stop = do
-- >     mgr <- newThreadManager
-- >     stopGracefullyAfter mgr 5_000_000 (serve mgr) $ \_ -> do
-- >         waitUntilAllGone mgr -- no thread uses db any more
-- >         closeDB db
-- >   where
-- >     serve mgr = do
-- >         r <- acceptWith listenSock stop
-- >         case r of
-- >             Left () -> return ()
-- >             Right (sock, _) -> do
-- >                 forkManagedFinally mgr "conn" (session mgr sock) (close sock)
-- >                 serve mgr
-- >     session mgr sock = do
-- >         -- 'recvWith' returns 'Left' when 'serve' ends
-- >         r <- recvWith sock 4096 (waitStoppingSTM mgr)
-- >         case r of
-- >             Left () -> return () -- the server is stopping
-- >             Right bs
-- >                 | BS.null bs -> return ()
-- >                 | otherwise -> handle db sock bs >> session mgr sock
--
-- Threads which do not wait for 'waitStoppingSTM' are better stopped
-- with 'stopAfter'.
--
-- If an exception arrives during the wait, the wait ends: the remaining
-- threads are sent t'KilledByThreadManager', the cleanup runs, and that
-- exception is thrown instead of the action's result.
--
-- @since 0.5.3
stopGracefullyAfter
    :: ThreadManager -> Int -> IO a -> (Maybe SomeException -> IO ()) -> IO a
stopGracefullyAfter mgr@ThreadManager{..} grace action cleanup =
    E.mask $ \unmask -> do
        ma <- E.try $ unmask action
        atomically $ writeTVar managerStopped True
        -- An exception landing in the grace ends it, and is thrown once
        -- the last resort and the cleanup have run.
        waited <- E.try (waitUntilAllGoneFor mgr grace) :: IO (Either SomeException Bool)
        case waited of
            Right True -> return ()
            _ -> killAll mgr ma
        cleanup $ either Just (const Nothing) ma
        either E.throwIO (const $ either E.throwIO return ma) waited

-- | Waits until the action given to 'stopAfter', 'stopGracefullyAfter'
--   or 'withThreadManager' has ended, normally or with an exception.
--
--   A managed thread passes 'waitStoppingSTM' to a function which gives
--   up waiting when an STM action succeeds, such as @recvWith@ of the
--   network package, so that the thread can end by itself.  See
--   'stopGracefullyAfter' for an example.
--
-- @since 0.5.3
waitStoppingSTM :: ThreadManager -> STM ()
waitStoppingSTM ThreadManager{..} = readTVar managerStopped >>= check

----------------------------------------------------------------

-- | Forks a managed thread which runs the given code.  The thread is
--   removed from the manager when the code ends, normally or with an
--   exception.  An exception from the code ends the thread as with
--   'forkIO', except a t'KilledByThreadManager' from the manager, which
--   ends the thread quietly.
--
--   'forkManaged' makes a reservation (see 'reserveManaged') before the
--   fork, so 'countManaged' counts the thread from the call of
--   'forkManaged', not from the moment the thread starts.
forkManaged
    :: ThreadManager
    -> String
    -- ^ Thread name
    -> IO ()
    -- ^ Action
    -> IO ()
forkManaged mgr label io = forkManagedFinally mgr label io $ return ()

-- | Like 'forkManaged', but with a cleanup function, run regardless of how
--   the action ends.  An exception from the action is not caught: it ends
--   the thread as it would under 'forkManaged'.
forkManagedFinally
    :: ThreadManager
    -> String
    -- ^ Thread name
    -> IO ()
    -- ^ Action
    -> IO ()
    -- ^ Cleanup function
    -> IO ()
forkManagedFinally mgr label io final =
    forkManagedUnmaskFinally mgr label (\restore -> restore io) final

-- | Like 'forkManaged', but run the action with exceptions masked
--   until the provided `unmask` is used. (i.e. @(forall x. IO x -> IO x)@)
forkManagedUnmask
    :: ThreadManager
    -> String
    -- ^ Thread name
    -> ((forall x. IO x -> IO x) -> IO ())
    -- ^ Action with unmask argument
    -> IO ()
forkManagedUnmask mgr label io = forkManagedUnmaskFinally mgr label io $ return ()

-- | Like 'forkManagedUnmask', but with a cleanup function, run regardless of
--   how the action ends.  An exception from the action is not caught: it
--   ends the thread as it would under 'forkManagedUnmask'.
forkManagedUnmaskFinally
    :: ThreadManager
    -> String
    -- ^ Thread name
    -> ((forall x. IO x -> IO x) -> IO ())
    -- ^ Action with unmask argument
    -> IO ()
    -- ^ Cleanup: will always run, regardless of how the thread ends
    -> IO ()
forkManagedUnmaskFinally mgr label io final =
    E.mask_ $
        forkManagedByFinally mgr (\body -> void $ forkIOWithUnmask body) label io final

-- | Forks a managed thread with a fork function given by the caller,
--   instead of 'forkIO'.  For example, the @warp@ library forks the
--   thread serving a connection with a function in its settings, so that
--   the user can replace the function.
--
--   'forkManagedBy' makes a reservation (see 'reserveManaged') before the
--   fork, so 'countManaged' counts the thread from the call of
--   'forkManagedBy', not from the moment the thread starts.  The
--   reservation is released whether the fork function makes the thread
--   or throws.
--
--   When 'forkManagedBy' is called from a thread of the same manager, the
--   fork function must run the code in a new thread, since a manager
--   cannot record the same thread twice.
--
--   A caller which forks by itself can do the same with 'reserveManaged'
--   and 'takeReservation', which 'forkManagedBy' is made of.
forkManagedBy
    :: ThreadManager
    -> (((forall x. IO x -> IO x) -> IO ()) -> IO a)
    -- ^ The fork to make the thread with
    -> String
    -- ^ Thread name
    -> ((forall x. IO x -> IO x) -> IO ())
    -- ^ Action with unmask argument
    -> IO a
forkManagedBy mgr fork label io = forkManagedByFinally mgr fork label io $ return ()

-- | Like 'forkManagedBy', but with a cleanup function.
forkManagedByFinally
    :: ThreadManager
    -> (((forall x. IO x -> IO x) -> IO ()) -> IO a)
    -- ^ The fork to make the thread with
    -> String
    -- ^ Thread name
    -> ((forall x. IO x -> IO x) -> IO ())
    -- ^ Action with unmask argument
    -> IO ()
    -- ^ Cleanup: will always run, regardless of how the thread ends
    -> IO a
forkManagedByFinally mgr fork label io final =
    E.bracketOnError (reserveManaged mgr) (release mgr) $ \rsv ->
        fork $ \unmask -> managed mgr rsv label final $ \_ -> io unmask

-- | Forks a managed thread with a timeout.  The timeout is registered
--   with the given time manager ('T.Manager'), and the code receives the
--   'T.Handle' of the timeout, e.g. to extend the timeout with
--   'T.tickle'.  When the timeout fires, the thread is sent
--   t'KilledByThreadManager' with 'Nothing'.  When the code ends, the
--   timeout is cancelled.
--
--   The time manager is the caller's, since a t'ThreadManager' has none:
--   managing a thread and timing it out are separate things.
--   'forkManagedTimeout' takes both so that the timeout and 'stopAfter'
--   send t'KilledByThreadManager' to the thread at most once, and not
--   after the cleanup of the thread has started.
forkManagedTimeout
    :: ThreadManager
    -> T.Manager
    -- ^ Time manager
    -> String
    -- ^ Thread name
    -> (T.Handle -> IO ())
    -- ^ Action with timeout handle
    -> IO ()
forkManagedTimeout mgr timmgr label io =
    forkManagedTimeoutFinally mgr timmgr label io $ return ()

-- | Like 'forkManagedTimeout', but with a cleanup function, run regardless of
--   how the action ends.  An exception from the action is not caught: it
--   ends the thread as it would under 'forkManagedTimeout'.
forkManagedTimeoutFinally
    :: ThreadManager
    -> T.Manager
    -- ^ Time manager
    -> String
    -- ^ Thread name
    -> (T.Handle -> IO ())
    -- ^ Action with timeout handle
    -> IO ()
    -- ^ Cleanup: will always run, regardless of how the thread ends
    -> IO ()
forkManagedTimeoutFinally mgr timmgr label io final =
    E.bracketOnError (reserveManaged mgr) (release mgr) $ \rsv ->
        void $ forkIO $
            managed mgr rsv label final $ \(_n, ManagedThread wtid ref) ->
                T.withHandle timmgr (killWith wtid ref ex) io
  where
    ex = KilledByThreadManager Nothing

----------------------------------------------------------------

-- | A handle to a thread forked with 'forkManagedResult'.  It is used to
--   wait for the result of the thread, or for the exception the thread
--   ended with, like an @Async@ of the async package.  See 'waitManaged',
--   'waitManagedSTM' and 'pollManagedSTM'.
--
-- @since 0.5.3
data Managed a = Managed ThreadId (TMVar (Either SomeException a))

-- | Forks a managed thread which runs the given code, and returns a
--   t'Managed' handle to the thread.  The 'String' is the label of the
--   thread.  The result of the code, or the exception the code ended
--   with, can be waited for with 'waitManaged' or 'waitManagedSTM'.
--
--   The thread does not rethrow the exception, so nothing is printed;
--   the thread waiting with 'waitManaged' and the like gets it instead.
--   Since the waiting thread itself was not killed, an asynchronous
--   exception which ended the code is given to the waiting thread as a
--   synchronous one:
--
--   * t'ManagedThreadStopped' if the manager sent the thread
--     t'KilledByThreadManager', or refused the thread before it started
--     (see 'stopAfter');
--
--   * 'ManagedThreadKilled', holding the exception, for any other
--     asynchronous exception.
--
--   A synchronous exception is given as it is.
--
-- @since 0.5.3
forkManagedResult :: ThreadManager -> String -> IO a -> IO (Managed a)
forkManagedResult mgr label io = do
    var <- newEmptyTMVarIO
    let put = atomically . void . tryPutTMVar var
        stopped = put $ Left $ E.toException ManagedThreadStopped
    -- Masked except during the action, so that a kill cannot arrive after
    -- the action ends but before its result is stored.  The action runs
    -- with the caller's masking state, as in async.
    tid <-
        E.mask $ \restore ->
            E.bracketOnError (reserveManaged mgr) (release mgr) $ \rsv ->
                forkIO $ managed mgr rsv label stopped $ \(_, ManagedThread _ ref) ->
                    E.try (restore io) >>= either (put . Left <=< forWaiter ref) (put . Right)
    return $ Managed tid var
  where
    -- The kill of its manager's, or someone else's asynchronous exception,
    -- as what its waiter is handed.
    forWaiter ref e = case E.fromException e of
        Just (E.SomeAsyncException _) -> do
            k <- readIORef ref
            return $ case (E.fromException e, k) of
                (Just (KilledByThreadManager _), Killing _) -> E.toException ManagedThreadStopped
                _ -> E.toException $ ManagedThreadKilled e
        Nothing -> return e

-- | The exception given to the thread waiting with 'waitManaged' and the
--   like, when the code of a 'forkManagedResult' thread did not complete
--   because of the manager: the manager sent the thread
--   t'KilledByThreadManager', or refused the thread before the thread
--   started (see 'stopAfter').  t'ManagedThreadStopped' is a synchronous
--   exception, because the waiting thread itself was not killed.
--
--   t'ManagedThreadStopped' means that the manager is stopping, not that
--   the work failed.  The waiting thread usually ends too, without
--   reporting an error.  Compare t'ManagedThreadKilled'.
--
-- @since 0.5.3
data ManagedThreadStopped = ManagedThreadStopped
    deriving (Show)

instance Exception ManagedThreadStopped

-- | The exception given to the thread waiting with 'waitManaged' and the
--   like, when the code of a 'forkManagedResult' thread did not complete
--   because of an asynchronous exception from elsewhere than the
--   manager, e.g. 'killThread' with 'managedThreadId', or a heap
--   overflow.  t'ManagedThreadKilled' holds that asynchronous exception.
--   t'ManagedThreadKilled' is a synchronous exception, because the
--   waiting thread itself was not killed.
--
--   t'ManagedThreadKilled' means that the work failed, not that the
--   manager is stopping.  The waiting thread treats
--   t'ManagedThreadKilled' as an error, looking at the asynchronous
--   exception held if needed.  Compare t'ManagedThreadStopped'.
--
-- @since 0.5.3
newtype ManagedThreadKilled = ManagedThreadKilled SomeException
    deriving (Show)

instance Exception ManagedThreadKilled

-- | Returns the 'ThreadId' of a thread forked with 'forkManagedResult'.
--   The caller uses the 'ThreadId' to act on the thread directly, e.g.
--   to stop the thread with 'killThread' apart from the manager.  Then
--   the thread waiting with 'waitManaged' and the like gets
--   t'ManagedThreadKilled'.
--
-- @since 0.5.3
managedThreadId :: Managed a -> ThreadId
managedThreadId (Managed tid _) = tid

-- | Waits for the outcome of a thread forked with 'forkManagedResult',
--   and returns 'Right' with the result of the code, or 'Left' with the
--   exception the code ended with.  An asynchronous exception is given
--   as t'ManagedThreadStopped' or t'ManagedThreadKilled' (see
--   'forkManagedResult').
--
--   Unlike 'waitManaged', 'waitManagedSTM' does not throw the exception.
--   Since 'waitManagedSTM' is an STM action, it can be combined with
--   other STM actions.
--
-- @since 0.5.3
waitManagedSTM :: Managed a -> STM (Either SomeException a)
waitManagedSTM (Managed _ var) = readTMVar var

-- | Returns the outcome of a thread forked with 'forkManagedResult'
--   without waiting: 'Nothing' if there is no outcome yet, or 'Just' with
--   what 'waitManagedSTM' returns.
--
-- @since 0.5.3
pollManagedSTM :: Managed a -> STM (Maybe (Either SomeException a))
pollManagedSTM (Managed _ var) = tryReadTMVar var

-- | Waits for the outcome of a thread forked with 'forkManagedResult',
--   and returns the result of the code, or throws the exception the code
--   ended with, similar to @wait@ of the async package.
--
--   The exception thrown is always synchronous (see 'forkManagedResult'),
--   so catching the exception does not swallow an asynchronous exception
--   sent to the waiting thread.
--
-- @since 0.5.3
waitManaged :: Managed a -> IO a
waitManaged m = waiting (waitManagedSTM m) >>= either E.throwIO return

-- | Waits until one of two threads forked with 'forkManagedResult' has an
--   outcome.  Returns 'Left' with the result of the code of the thread of
--   the first argument, or 'Right' with that of the second, or throws the
--   exception the code ended with, similar to @waitEither@ of the async
--   package.  If both threads have an outcome, the first argument's is
--   taken.
--
--   As with 'waitManaged', the exception thrown is always synchronous.
--
-- @since 0.5.3
waitEitherManaged :: Managed a -> Managed b -> IO (Either a b)
waitEitherManaged a b = waiting $ waitEitherManagedSTM a b

-- | Runs a wait, and retries it once on 'E.BlockedIndefinitelyOnSTM', as
--   async does.  The run-time system may throw it to the waiter and to the
--   threads waited for at the same time; those threads still store their
--   results.  If the retry is blocked as well, the exception is thrown.
waiting :: STM a -> IO a
waiting stm = atomically stm `E.catch` \E.BlockedIndefinitelyOnSTM -> atomically stm

-- | Waits until one of two threads forked with 'forkManagedResult' has an
--   outcome.  Returns 'Left' with the result of the code of the thread of
--   the first argument, or 'Right' with that of the second, or throws the
--   exception the code ended with, similar to @waitEitherSTM@ of the async
--   package.  If both threads have an outcome, the first argument's is
--   taken.
--
--   'waitEitherManagedSTM' is the STM version of 'waitEitherManaged', and
--   can be combined with other STM actions.  The exception is thrown with
--   'throwSTM'.
--
-- @since 0.5.3
waitEitherManagedSTM :: Managed a -> Managed b -> STM (Either a b)
waitEitherManagedSTM a b =
    (Left <$> (waitManagedSTM a >>= either throwSTM return))
        `orElse` (Right <$> (waitManagedSTM b >>= either throwSTM return))

----------------------------------------------------------------

-- | The body of a managed thread, under its own label, taking the place
--   kept for it.
managed
    :: ThreadManager
    -> Reservation
    -> String
    -> IO ()
    -> ((Key, ManagedThread) -> IO ())
    -> IO ()
managed mgr rsv label final body = do
    labelMe label
    taking mgr rsv final body

-- | Running the body of a thread which had a place kept for it.  The
--   place is given back only once the thread is recorded, so that it is
--   counted throughout.
taking
    :: ThreadManager
    -> Reservation
    -> IO ()
    -> ((Key, ManagedThread) -> IO ())
    -> IO ()
taking mgr rsv final body =
    -- Not recorded: the place is given back after the cleanup, so that
    -- a caller waiting for no thread left also waits for the cleanup.
    recorded mgr (final `E.finally` give) $ \key -> give >> body key
  where
    give = release mgr rsv

-- | Running the body of a managed thread with the thread recorded.
--
--   The cleanup runs regardless of how the body ends, and while the thread is still
--   recorded, so that a manager which has none left has none whose cleanup
--   is still running either.
--
--   A thread forked before the manager was stopped and scheduled after it
--   is not recorded and does not run its body: there is nobody left to
--   kill it, and running it is what the stop was for.
recorded
    :: ThreadManager
    -> IO ()
    -> ((Key, ManagedThread) -> IO ())
    -> IO ()
recorded mgr final body = E.mask $ \restore -> do
    -- The handlers are in place before anything is unmasked: a kill
    -- decided on as soon as the thread is recorded lands inside them.
    mkey <- setup mgr
    case mkey of
        Nothing -> final
        Just key@(_, ManagedThread _ ref) ->
            ( (restore (body key) `E.finally` (finishing ref `E.finally` final))
                `E.catch` \e@(KilledByThreadManager _) -> do
                    -- Only a kill of this manager's ends the thread quietly.
                    killed <- readIORef ref
                    case killed of
                        Finishing True -> return ()
                        _ -> E.throwIO e
            )
                `E.finally` clear mgr key

-- | Marks the thread as finishing, after which no kill is sent.  A kill
--   sent before is waited for in an interruptible 'readMVar' and caught.
--   Another exception arriving meanwhile is rethrown after the kill.
--   Under an uninterruptible mask the kill cannot arrive, so it is not
--   waited for.
finishing :: IORef Kill -> IO ()
finishing ref = do
    old <- atomicModifyIORef' ref $ \k -> case k of
        Alive -> (Finishing False, k)
        Killing _ -> (Finishing True, k)
        Finishing _ -> (k, k)
    st <- E.getMaskingState
    case old of
        Killing done | st /= E.MaskedUninterruptible -> await done Nothing
        _ -> return ()
  where
    await done other = do
        r <- E.try $ readMVar done
        case r of
            Right () -> mapM_ E.throwIO other
            Left e
                | Just (KilledByThreadManager _) <- E.fromException e -> await done other
                | otherwise -> await done (other <|> Just (e :: SomeException))

-- | Recording this thread, or 'Nothing' once the manager has stopped.
setup
    :: ThreadManager
    -> IO (Maybe (Key, ManagedThread))
setup ThreadManager{..} = do
    (wtid, n) <- myWeakThreadId
    ref <- newIORef Alive
    let ent = ManagedThread wtid ref
    -- asking to throw KilledByThreadManager to me
    atomically $ do
        stopped <- readTVar managerStopped
        if stopped
            then return Nothing
            else do
                modifyTVar' managedThreads $ Map.insert n ent
                return $ Just (n, ent)

-- | Kills a thread, for its timeout or a stop, unless it is already being
--   killed or finishing.  The exception is thrown from a new thread, since
--   'throwTo' blocks until the target receives it.
killWith :: Weak ThreadId -> IORef Kill -> KilledByThreadManager -> IO ()
killWith wtid ref e = E.mask_ $ do
    done <- newEmptyMVar
    alive <- atomicModifyIORef' ref $ \k -> case k of
        Alive -> (Killing done, True)
        _ -> (k, False)
    when alive $
        void $
            forkIO $
                (labelMe "time-manager: kill" >> deRefWeak wtid >>= mapM_ (`E.throwTo` e))
                    `E.finally` putMVar done ()

clear
    :: ThreadManager
    -> (Key, ManagedThread)
    -> IO ()
clear ThreadManager{..} (n, _) =
    atomically $ modifyTVar' managedThreads $ Map.delete n

-- | Waits until all the threads of the manager have ended.  As in
--   'countManaged', reservations made by 'reserveManaged' are counted as
--   threads.
--
--   After 'stopAfter', 'waitUntilAllGone' waits until the threads which
--   were sent t'KilledByThreadManager' have ended, not only until the
--   threads have received the exception.
--
--   'waitUntilAllGone' never returns if a thread never ends (see
--   'stopAfter'), or if a reservation is never taken (see
--   'reserveManaged').  To wait for a limited time, use
--   'waitUntilAllGoneFor'.
waitUntilAllGone :: ThreadManager -> IO ()
waitUntilAllGone tm =
    atomically $
        isAllGone tm >>= check

-- | Waits until all the threads of the manager have ended, for at most
--   the given number of microseconds.  Returns 'True' if all the threads
--   have ended, or 'False' if the time ran out.  As in 'countManaged',
--   reservations made by 'reserveManaged' are counted as threads.
--
--   Unlike 'waitUntilAllGone' wrapped with @timeout@,
--   'waitUntilAllGoneFor' throws no asynchronous exception when the time
--   runs out.  Use 'waitUntilAllGoneFor' when a thread may never end
--   (see 'stopAfter').
--
-- @since 0.5.3
waitUntilAllGoneFor :: ThreadManager -> Int -> IO Bool
waitUntilAllGoneFor tm us = do
    late <- registerDelay us
    atomically $
        (True <$ (isAllGone tm >>= check)) `orElse` (False <$ (readTVar late >>= check))

-- | STM action that checks if all managed threads are finished.
isAllGone :: ThreadManager -> STM Bool
isAllGone tm = (== 0) <$> countManaged tm

-- | Returns the number of the threads of the manager.  The number
--   includes reservations made by 'reserveManaged' for threads which have
--   not started yet, and threads which were sent t'KilledByThreadManager'
--   but have not ended yet.
--
--   Throws 'AssertionFailed' if the number of reservations has gone
--   negative, which happens when a reservation is taken with a manager
--   other than the one which made the reservation (see
--   'takeReservation').  Such a mistake goes unnoticed while the number
--   stays non-negative.
countManaged :: ThreadManager -> STM Int
countManaged ThreadManager{..} = do
    places <- readTVar reservedPlaces
    when (places < 0) $
        throwSTM $
            AssertionFailed $
                "System.ThreadManager: "
                    ++ show places
                    ++ " reserved places; a reservation was taken by a"
                    ++ " manager other than its own"
    (+ places) . Map.size <$> readTVar managedThreads

----------------------------------------------------------------

myWeakThreadId :: IO (Weak ThreadId, Key)
myWeakThreadId = do
    tid <- myThreadId
    wtid <- mkWeakThreadId tid
    let n = fromThreadId tid
    return (wtid, n)

labelMe :: String -> IO ()
labelMe l = do
    tid <- myThreadId
    labelThread tid l

#if __GLASGOW_HASKELL__ < 908
fromThreadId :: ThreadId -> Word64
fromThreadId tid = read (drop 9 $ show tid)
#endif
