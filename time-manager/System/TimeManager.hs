{-# LANGUAGE CPP #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE RecordWildCards #-}

-- | Timeout manager. Since @v0.3.0@, timeout manager is a wrapper of
-- GHC System TimerManager, except on Windows, where it has a timer of
-- its own: the one in @GHC.Event.Windows@ belongs to WinIO and never
-- runs in a program not using WinIO, which has no I\/O manager.
-- (GHC on Windows does not use WinIO by default.)
--
-- Some caveats of using this package:
--
--   * Only works for GHC
--   * Only works with a threaded runtime
--   * Users of older versions should check the current semantics.
--   * Using 32-bit systems means the max timeout is @'maxBound' :: Int@
--     (2147483647) microseconds, which is less than 36 minutes.
--   * Using the same 'Handle' in different threads might cause issues in some
--     edge cases. (i.e. using 'cancel'/'pause' in one thread, and 'resume' in another)
module System.TimeManager (
    -- ** Types
    Manager,
    defaultManager,
    TimeoutAction,
    Handle,
    emptyHandle,

    -- ** Manager
    initialize,
    stopManager,
    killManager,
    withManager,
    withManager',

    -- ** Registering a timeout action
    withHandle,
    withHandleKillThread,

    -- ** Control timeout
    tickle,
    pause,
    resume,
    cancel,

    -- ** Low level
    register,
    registerKillThread,

    -- ** Exceptions
    TimeoutThread (..),
) where

import Control.Concurrent (
    forkIO,
    mkWeakThreadId,
    myThreadId,
    newEmptyMVar,
    newMVar,
    putMVar,
    readMVar,
 )
import Control.Applicative ((<|>))
import qualified Control.Exception as E
import Control.Monad (unless, void, when)
import Data.Bits (shiftR)
import qualified Data.IORef as I
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc.Sync (labelThread)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem.Weak (deRefWeak)
import System.TimeManager.Internal

#if defined(mingw32_HOST_OS)
import qualified System.TimeManager.Windows as EV
#else
import qualified GHC.Event as EV
#endif

----------------------------------------------------------------

-- | A manager whose timeout value is 0 (no callbacks are fired).
defaultManager :: Manager
defaultManager = Manager 0

----------------------------------------------------------------

-- | Dummy 'Handle'.
emptyHandle :: Handle
emptyHandle =
    Handle
        { handleTimeout = 0
        , handleAction = pure ()
        , handleTimerManager = mutError "handleTimerManager"
        , handleState = mutError "handleState"
        , handleLastRenewed = mutError "handleLastRenewed"
        , handleMinRenewGap = 0
        , handleLock = emptyLock
        }
  where
    mutError s = error $ "time-manager: Handle." <> s <> " not set"

emptyLock :: Lock
emptyLock = unsafePerformIO $ newMVar ()
{-# NOINLINE emptyLock #-}

----------------------------------------------------------------

-- | Creating timeout manager with a timeout value in microseconds.
--
--   Setting the timeout to zero or lower @(<= 0)@ will produce a
--   `defaultManager`.
initialize :: Int -> IO Manager
initialize = pure . Manager . max 0

----------------------------------------------------------------

-- | Obsoleted since version 0.3.0
--   Is now equivalent to @pure ()@.
stopManager :: Manager -> IO ()
stopManager _ = pure ()
{-# DEPRECATED stopManager "This function does nothing since version 0.3.0" #-}

-- | Obsoleted since version 0.3.0
--   Is now equivalent to @pure ()@.
killManager :: Manager -> IO ()
killManager _ = pure ()
{-# DEPRECATED killManager "This function does nothing since version 0.3.0" #-}

----------------------------------------------------------------

-- | Registering a timeout action and unregister its handle
--   when the body action is finished.
withHandle :: Manager -> TimeoutAction -> (Handle -> IO a) -> IO a
withHandle mgr onTimeout action
    | isNoManager mgr = action emptyHandle
    | otherwise = E.bracket (register mgr onTimeout) cancel action

-- | Runs the body with a timeout which, when it fires, runs the given
--   timeout action and then throws 'TimeoutThread' to the calling thread.
--   The body receives the 'Handle' of the timeout, e.g. to extend the
--   timeout with 'tickle'.  When the body ends, the timeout is cancelled.
--
--   'withHandleKillThread' catches one 'TimeoutThread', and only if its
--   own timeout fired, then returns normally, so a body cut short by the
--   timeout looks like a body which returned.  Any other 'TimeoutThread',
--   e.g. from an enclosing 'withHandleKillThread', is rethrown.
--
--   If the timeout fires just as the body ends, 'withHandleKillThread'
--   waits for the 'TimeoutThread' and catches it, so that the exception
--   does not arrive after 'withHandleKillThread' has returned.  Under an
--   uninterruptible mask, 'TimeoutThread' cannot arrive, so
--   'withHandleKillThread' does not wait, and the exception may arrive
--   later.
withHandleKillThread :: Manager -> TimeoutAction -> (Handle -> IO ()) -> IO ()
withHandleKillThread mgr onTimeout action
    | isNoManager mgr = action emptyHandle
    | otherwise = do
        wtid <- myThreadId >>= mkWeakThreadId
        -- Whoever sets this first decides: the timer, to kill, or this
        -- thread, to leave without being killed.
        claimed <- I.newIORef False
        delivered <- newEmptyMVar
        -- Whether this timer's kill was sent, and whether it was taken
        -- here: only that one is caught, once; one of an enclosing
        -- 'withHandleKillThread' goes on to it.
        fired <- I.newIORef False
        swallowed <- I.newIORef False
        let tryClaim = I.atomicModifyIORef' claimed $ \b -> (True, not b)
            kill =
                (labelKiller >> deRefWeak wtid >>= mapM_ (`E.throwTo` TimeoutThread))
                    `E.finally` putMVar delivered ()
            -- Neither the action nor the kill once the body has left.
            -- Forked: 'throwTo' blocks while this thread is masked, and the
            -- action runs on the system timer manager's thread.
            onTimeout' = do
                won <- tryClaim
                when won $ do
                    I.writeIORef fired True
                    onTimeout `E.finally` void (forkIO kill)
            ours = do
                f <- I.readIORef fired
                if f
                    then I.atomicModifyIORef' swallowed $ \b -> (True, not b)
                    else return False
            -- Claimed before the cancel, which can be interrupted: the
            -- timer then finds it claimed and does nothing.
            leave h = do
                won <- tryClaim
                if won
                    then cancel h
                    else do
                        -- Lost: the kill is on its way.  It is taken here,
                        -- where it is caught.  'readMVar' is interruptible,
                        -- so it arrives even though this runs masked; what
                        -- else arrives meanwhile is held until it has, and
                        -- thrown then.  Uninterruptibly masked, it could
                        -- never arrive, and it is not waited for.
                        st <- E.getMaskingState
                        unless (st == E.MaskedUninterruptible) $
                            awaitKill delivered Nothing
            awaitKill dlv held = do
                r <- E.try $ readMVar dlv
                case r of
                    Right () -> mapM_ E.throwIO held
                    Left e
                        | Just TimeoutThread <- E.fromException e -> do
                            mine <- ours
                            awaitKill dlv $ if mine then held else held <|> Just e
                        | otherwise -> awaitKill dlv (held <|> Just (e :: E.SomeException))
            ignore TimeoutThread = do
                mine <- ours
                unless mine $ E.throwIO TimeoutThread
        E.handle ignore $ E.bracket (register mgr onTimeout') leave action

----------------------------------------------------------------

-- ============== NOTE ABOUT THREAD SAFETY ==============
--
-- The use of 'IORef's are fine in the current situation where
-- the 'TimeManager' is supposed to be used in a single thread.
--
-- The triggered action, though, is run by the Timer Manager
-- outside of the thread it was registered in.
-- This will potentially cause race conditions if we implement
-- anything that depends on the 'Handle's state.
--
-- Given the following:
--   - If run in one thread: 'register/tickle/pause/resume/cancel' never
--     overlap, making them devoid of race conditions in the general sense.
--   - We want to hit the Timer Manager as little as possible.
--   - We want to keep the 'resume/pause' surface functionality intact, while
--     not hitting the Timer Manager when we don't have to. This means not
--     cancelling the timeout on a pause, but rather mark the timeout paused.
--   - Not actually stopping the timeout on 'pause' introduces race
--     conditions, because the registered action will need to check the 'Handle'
--     state to see whether it should actually run (Active) or if it should
--     drop the action (Paused/Stopped).
--   - Not hitting the Timer Manager on a 'pause' will increase performance on
--     hot 'resume/pause' loops, like 'warp' has when using a streaming response.
--   - 'tickle' gets a sort of debounce to avoid repeated updates in hot loops.
--     - The debounce is 1/4 of the timeout, but we cap it to a maximum of 1 second.
--     - This means the registered action might run earlier than the timeout
--       would indicate; that difference going up to a maximum of 'handleMinRenewGap'.
--   - The following can happen:
--     - == The "Surprise Active" issue ==
--        A 'resume' might get called right after a 'Paused' registered action
--        starts running, and sets the state to 'Active' __before__ the action
--        inspects the 'Handle' state.
--     - == The "Dropped Active" issue ==
--        A 'resume' might get called right after a 'Paused' registered action
--        starts running, but inspects the state __before__ the action sets the
--        state to 'Stopped', and the registered action inspects the state
--        __before__ the 'resume' has set it to 'Active'. Essentially missing
--        the 'resume' completely.
--     - == The "Dropped Cancel" issue ==
--       A 'cancel' getting called right after a 'Paused' registered action
--       starts running, and cancelling __after__ the action reads the state
--       will have the registered action overwrite the state to 'Stopped',
--       when it shouldn't register a new action, but stop everything.
--     - A 'pause' should technically not be an issue, as it will only run when
--       the state is 'Active', but it is a function that changes the state, so
--       just to be cautious, we let it grab the lock.
--     - A 'tickle' in the same situation doesn't matter, as a 'tickle'
--       shouldn't activate a 'Paused' state. (and doesn't change any state)
--   - The "Surprise Active" issue can be mitigated by checking the
--     'handleLastRenewed' time and reregistering the timeout action with the
--     remaining amount of microseconds in the case where it has not yet been
--     'handleTimeout' amount of time.
--     - A 'tickle' could also cause this if the state was 'Active' all along,
--       but we'll accept the 'tickle' as being on time to extend the timeout.
--   - The "Dropped Active" issue is a bit more difficult to mitigate. We'll
--     need a lock to guarantee that either the activation of 'resume' is seen
--     by the registered action, or that the termination of the registered
--     action is seen by the 'resume'.
--   - The "Dropped Cancel" issue will also be avoided when using a lock.
--   - The lock will generally never be contested. It is there only for the
--     off-chance that a state-changing function runs JUST after the registered
--     action triggers. So in general, we don't expect the lock to reduce
--     performance noticeably.

----------------------------------------------------------------

-- | Registering a timeout action.
register :: Manager -> TimeoutAction -> IO Handle
register mgr@(Manager timeout) onTimeout
    | isNoManager mgr = pure emptyHandle
    | otherwise = do
        -- The system timer manager is stable for the lifetime of the
        -- process (and even if it were replaced, e.g. around a fork,
        -- the key registered below would only be meaningful to the
        -- manager it was registered with). So fetch it once here and
        -- cache it in the 'Handle' instead of re-reading the global
        -- IORef on every tickle/pause/resume.
        sysmgr <- getTimerManager
        stateRef <- I.newIORef Stopped
        lock <- newLock
        lastRenewedRef <- I.newIORef =<< getMonotonicTimeNSec
        let h =
                Handle
                    { handleTimeout = timeout
                    , handleAction = onTimeout
                    , handleTimerManager = sysmgr
                    , handleState = stateRef
                    , handleLastRenewed = lastRenewedRef
                    , handleMinRenewGap = minRenewGap timeout
                    , handleLock = lock
                    }
        -- Just in case the timeout is only 1 microsecond and because of thread
        -- scheduling it runs before we can change the state to 'Active'
        withLock lock $ do
            key <- registerAdjustedTimeout h timeout
            now <- getMonotonicTimeNSec
            I.writeIORef lastRenewedRef now
            I.writeIORef stateRef $ Active key
        pure h

-- | This function needs a separate 'timeout' argument, because we might not
-- register the full amount of time when continuing a timeout that was started
-- a bit earlier. (cf. "Surprise Active" situation)
registerAdjustedTimeout :: Handle -> Int -> IO EV.TimeoutKey
registerAdjustedTimeout h@Handle{..} timeout = do
    originalKeyRef <-
        I.newIORef $
            error "System.TimeManager.registerAdjustedTimeout: originalKeyRef not filled"
    key <-
        EV.registerTimeout handleTimerManager timeout $
            adjustOnTimeout originalKeyRef h
    I.writeIORef originalKeyRef key
    pure key

-- | Wrapper around a registered action to ensure correct handling.
--
-- We basically need the 'Handle', but this is used before making the handle, so
adjustOnTimeout :: I.IORef EV.TimeoutKey -> Handle -> TimeoutAction
adjustOnTimeout originalKeyRef h@Handle{..} = do
    let writeState = I.atomicWriteIORef handleState
    -- Lock ensures we don't get race conditions.
    -- We return a boolean so that we don't run the (potentially long) action
    -- while holding on to the lock.
    shouldRun <- withLock handleLock $ do
        st <- I.readIORef handleState
        case st of
            -- We can check the @now - handleLastRenewed@ diff
            -- and 'threadDelay' the diff to make the timing better?
            -- @if diff > 'handleTimeout - 'handleMinRenewGap' then runTimeout@
            Active key -> do
                -- set state ref to 'Active'?
                ifSameKey key $ do
                    lastRenewed <- I.readIORef handleLastRenewed
                    now <- getMonotonicTimeNSec
                    let diff = fromIntegral $ (now - lastRenewed) `div` 1_000
                    if diff >= handleTimeout
                        -- Valid expiration of the timeout, we run the action
                        then do
                            -- We're going to run the action, so set the state
                            -- so that it won't be resumed.
                            writeState Terminated
                            pure True
                        -- "Surprise Active" situation
                        else do
                            -- We reschedule, but with only the remaining time
                            let remainingTimeout = handleTimeout - diff
                            k <- registerAdjustedTimeout h remainingTimeout
                            writeState $ Active k
                            pure False
            -- We find this action being run after it's been paused. We write
            -- the state to 'Stopped' so that 'resume' knows to reregister the
            -- timeout action.
            Paused key ->
                ifSameKey key $ do
                    writeState Stopped
                    pure False
            -- 'Stopped' and 'Terminated' mean the action shouldn't run.
            _ -> pure False
    when shouldRun handleAction
  where
    -- If the key in the state isn't the same as the one this action
    -- was registered with, then this action shouldn't run.
    -- (Technically, this situation shouldn't happen. but since the registered
    -- action only ever runs once, we can afford to be redundant)
    ifSameKey key f = do
        originalKey <- I.readIORef originalKeyRef
        if key == originalKey
            then f
            else pure False

-- | How long 'tickle' waits before actually renewing the timeout:
--   a quarter of the timeout, capped at one second. Skipping a renewal
--   inside this window only shortens the effective timeout by up to
--   this gap, but turns hot 'tickle' loops (one per chunk sent or
--   received) into a clock read and a comparison.
minRenewGap :: Int -> Word64
minRenewGap timeout =
    -- @shiftR 2 === divide by 4@
    min maxRenewDebounce (microToNano timeout `shiftR` 2)
  where
    microToNano = (* 1_000) . fromIntegral

-- | One second in nanoseconds
maxRenewDebounce :: Word64
maxRenewDebounce = 1_000_000_000

-- | Run 'f' if the minimum renew gap has been crossed.
whenRenew :: Handle -> IO () -> IO ()
whenRenew h f = do
    now <- getMonotonicTimeNSec
    lastRenewed <- I.readIORef $ handleLastRenewed h
    when (now - lastRenewed >= handleMinRenewGap h) f

-- | Unregistering the timeout.
--
-- The timeout can not be 'resume'd. To "resume" the timeout, you need to
-- 'register' again.
cancel :: Handle -> IO ()
cancel h@Handle{..} =
    withNonEmptyHandle h $
        -- "Dropped Cancel" remedy
        --
        -- We can eat a potential mutex pause here to avoid race conditions,
        -- because we don't expect 'cancel' to be called in hot loops.
        --
        -- (The race condition being: the 'Terminated' state being overwritten
        -- because the 'cancel' runs JUST after the registered action starts
        -- running, sets the state to 'Terminated', and then the registered
        -- action finishes and overwrites it to 'Stopped')
        withLock handleLock $ do
            withTimeoutKey h $ EV.unregisterTimeout handleTimerManager
            I.atomicWriteIORef handleState Terminated

-- | Extending the timeout.
--
-- To keep frequent callers cheap, the renewal is rate-limited: it is
-- skipped unless at least a quarter of the timeout (capped at one
-- second) has passed since the timeout was last registered or updated.
--
-- The renewal only moves the deadline of the 'Handle' and leaves GHC's
-- timer queue alone: the registered timer checks the deadline when it fires
-- and reregisters itself for the remaining time ('adjustOnTimeout'). Every
-- timeout shares that queue, one 'IORef' which each edit has to wait for, and
-- the debounce does not spare it when many connections each renew seldom.
--
-- Careful: this does NOT reactivate an already 'pause'd 'Handle'!
--
tickle :: Handle -> IO ()
tickle h@Handle{..} =
    withNonEmptyHandle h $
        whenRenew h $
            withActiveTimeoutKey h $ \_ ->
                I.atomicWriteIORef handleLastRenewed =<< getMonotonicTimeNSec

-- | Pauses the timeout so you can 'resume' it later. Does not stop it entirely.
-- Use 'cancel' if you want to make sure the action will not be resumed.
--
-- To resume a timeout with the same 'Handle', 'resume' MUST be called.
-- Don't call 'tickle' for resumption.
pause :: Handle -> IO ()
pause h@Handle{..} =
    withNonEmptyHandle h $
        withLock handleLock . withActiveTimeoutKey h $
            I.atomicWriteIORef handleState . Paused

-- | Resuming the timeout.
--
-- Works like 'tickle' if the 'Handle' wasn't 'pause'd or 'cancel'ed.
resume :: Handle -> IO ()
resume h@Handle{..} =
    withNonEmptyHandle h $
        -- we ignore the key when paused, because we recheck the state after
        -- grabbing the lock.
        checkStateWith (\_ -> onPausedOrStopped) onPausedOrStopped
  where
    -- "Dropped Active" remedy
    --
    -- Grabbing the lock ensures 'resume' runs either before or after the
    -- registered action changes the state.
    onPausedOrStopped =
        withLock handleLock $ checkStateWith pausedF stoppedF
    checkStateWith onPaused onStopped = do
        state <- I.readIORef handleState
        case state of
            -- 'tickle' doesn't introduce race conditions, so can always be run.
            Active{} -> tickle h
            -- Abort when terminated.
            Terminated -> pure ()
            Paused k -> onPaused k
            Stopped -> onStopped
    pausedF k = do
        -- Set state to 'Active' before 'tickle'ing, because
        -- 'tickle' only runs when the state is 'Active'.
        activateTimeout k
        tickle h
    stoppedF = do
        key <- registerAdjustedTimeout h handleTimeout
        now <- getMonotonicTimeNSec
        I.atomicWriteIORef handleLastRenewed now
        activateTimeout key
    activateTimeout =
        I.atomicWriteIORef handleState . Active

----------------------------------------------------------------

-- | The asynchronous exception thrown if a thread is registered via
-- 'registerKillThread'.
data TimeoutThread = TimeoutThread

instance E.Exception TimeoutThread where
    toException = E.asyncExceptionToException
    fromException = E.asyncExceptionFromException

instance Show TimeoutThread where
    show TimeoutThread = "Thread killed by timeout manager"

-- | Registering a timeout action of killing this thread.
--   'TimeoutThread' is thrown to the thread which called this
--   function on timeout. Catch 'TimeoutThread' if you don't
--   want to leak the asynchronous exception to GHC RTS.
--
--   'cancel' does not stop a kill already decided on: one decided on just
--   before 'cancel' can still arrive after it.  Use 'withHandleKillThread',
--   which waits for such a kill and catches it, unless the code after
--   'cancel' can take 'TimeoutThread'.
registerKillThread :: Manager -> TimeoutAction -> IO Handle
registerKillThread m onTimeout = do
    wtid <- myThreadId >>= mkWeakThreadId
    -- First run the timeout action in case the child thread is masked.
    register m $
        onTimeout `E.finally` do
            mtid <- deRefWeak wtid
            case mtid of
                Nothing -> pure ()
                Just tid' -> void . forkIO $ labelKiller >> E.throwTo tid' TimeoutThread

----------------------------------------------------------------

-- | Call the inner function with a timeout manager.
withManager
    :: Int
    -- ^ timeout in microseconds
    -> (Manager -> IO a)
    -> IO a
withManager timeout f = initialize timeout >>= f

-- | Call the inner function with a timeout manager.
--   This is identical to 'withManager'.
withManager'
    :: Int
    -- ^ timeout in microseconds
    -> (Manager -> IO a)
    -> IO a
withManager' = withManager
{-# DEPRECATED withManager' "This function is the same as 'withManager' since version 0.3.0" #-}

-- | Naming a thread forked to deliver 'TimeoutThread'.
labelKiller :: IO ()
labelKiller = myThreadId >>= \t -> labelThread t "time-manager: timeout kill"
