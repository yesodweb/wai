{-# LANGUAGE CPP #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}

-- | One timeout supervisor per task.
--
-- A task is anything which runs for a while and should not take too long
-- at what it is doing: serving a network connection, running a job,
-- talking to a device. It is an alternative to "System.TimeManager":
-- rather than tickling a timer, the task records what it is doing in a
-- context, and a separate thread, the watchdog, decides from that alone
-- whether it has been doing it for too long.
--
-- When it has, the watchdog does not throw anything at the task: it
-- writes 'True' to a 'TVar'. The threads of the task compose
-- 'timedOutSTM' with what they wait for in STM (a socket, a queue) and
-- finish by themselves, at a known point. Throwing to a thread remains
-- only as the last resort, given to 'withWatchdog', for a task which has
-- not finished by itself in time: one blocked in a foreign call, say.
--
-- For instance, a worker which may wait for its next job as long as it
-- likes, but must not spend more than five seconds on reading one:
--
-- > data Worker
-- >
-- > instance WatchdogFor Worker where
-- >     data ContextFor Worker = Idle | Reading
-- >     decide _ Idle = return unlimited
-- >     decide _ Reading = return $ setTimeout 5_000_000
-- >
-- > worker :: TQueue Job -> IO ()
-- > worker q = do
-- >     wd <- newWatchdog Idle
-- >     tid <- myThreadId
-- >     withWatchdog wd (throwTo tid WorkerTimeout) $ do
-- >         update (const Reading) wd
-- >         mjob <- atomically $
-- >             (Just <$> readTQueue q) <|> (Nothing <$ timedOutSTM wd)
-- >         ...
--
-- What the context holds, and what counts as too long, are not decided
-- here. A user gives a type of its own to 'WatchdogFor': 'ContextFor' says
-- what it records, and 'decide' says what the watchdog should do when the
-- record changes. Warp, for instance, records the phase an HTTP\/1.1
-- connection is in, so that it can give reading a request header a
-- shorter leash than writing a response, while the application runs with
-- no limit at all.
--
-- A watchdog belongs to one owner, for as long as that owner has the
-- task. When the task is handed to someone else -- Warp handing a
-- connection to the http2 library, say -- the watchdog is handed over
-- with 'handOver' (or by a 'decide' which answers 'abort'): it stops
-- deciding anything about the task, and the new owner supervises what
-- follows with a watchdog of its own. A task should never be watched
-- by two watchdogs at the same time.
--
-- The watchdog looks at the task at most once per a quarter of the
-- timeout it is waiting out (capped at one second), so a timeout may fire
-- up to that much late, never early.
--
-- A timeout is for detecting a peer which is gone or has stopped
-- sending, not for cutting off a peer which is alive but slow. If the
-- protocol has a ping, use 'setTimeoutProbing': the watchdog pings a
-- quiet peer when half of the timeout has passed, and a peer which
-- answers does not time out.
module System.Watchdog (
    -- * A watchdog, and what it watches
    Watchdog,
    newWatchdog,
    WatchdogFor (..),

    -- * Supervision
    withWatchdog,

    -- * What the watchdog does next
    Action,
    ignore,
    setTimeout,
    setTimeoutProbing,
    unlimited,
    abort,
    timedOut,

    -- * Recording what the task is doing
    update,
    updateSTM,

    -- * Observing a timeout
    timedOutSTM,
    isTimedOut,

    -- * Handing the task on
    handOver,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (void)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc.Sync (labelThread, myThreadId)

#if defined(mingw32_HOST_OS)
import qualified System.TimeManager.Windows as EV
#else
import qualified GHC.Event as EV
#endif

----------------------------------------------------------------

-- | A kind of task, with what is recorded about it and how that is
--   judged: @a@ names the kind, not a task. Warp's HTTP\/1.1 connections
--   and the http2 library's are two.
class WatchdogFor a where
    -- | What a task of this kind is doing, as it records it: which phase it is in, how much has gone by, and whatever
    --   else 'decide' needs, the timeout among it.
    data ContextFor a

    -- | @decide old new@, where @new@ is what the context has become
    --   since the watchdog last looked at it and @old@ is what it was
    --   then. Equal contexts mean the task ended up where it
    --   started. 'Nothing' is the watchdog starting, before the
    --   task has done anything: answering 'ignore' there leaves it
    --   with no timeout until something changes.
    --
    --   The watchdog collapses a burst of updates into one call, so this
    --   is asked about where the task ended up, not about every
    --   step on the way.
    --
    --   It runs on the watchdog's thread and must return immediately: while
    --   it blocks nothing times out, and 'withWatchdog' cannot return.
    --   A synchronous exception from it times the task out.
    decide :: Maybe (ContextFor a) -> ContextFor a -> IO Action

-- | What 'decide' answers: what the watchdog does with the timeout of
--   the task.  An 'Action' is made with 'ignore', 'setTimeout',
--   'setTimeoutProbing', 'unlimited', 'abort' or 'timedOut'.
data Action
    = Ignore
    | -- | In microseconds.
      SetTimeout !Word64
    | -- | In microseconds, with the probe.
      SetTimeoutProbing !Word64 (IO ())
    | Unlimited
    | Abort
    | TimedOut

-- | Leave the timeout alone. The task has not done anything that
--   counts, so its time keeps ticking down.
ignore :: Action
ignore = Ignore

-- | Restarts the timeout with the given number of microseconds.  Zero
--   times the task out immediately.
--
--   When the timeout fires, 'timedOutSTM' succeeds, and the task gets a
--   quarter of the given time, at least 0.1 and at most 1 second, to
--   finish by itself.  If the task has not finished by then, the last
--   resort given to 'withWatchdog' runs.
setTimeout :: Word64 -> Action
setTimeout = SetTimeout

-- | Restarts the timeout with the given number of microseconds, like
--   'setTimeout', and runs the given probe once when half of that time
--   has passed without an 'update' which restarts the timeout.  The probe
--   asks the peer for a sign of life, e.g. by sending a PING.  When the
--   answer arrives, the task records the answer with 'update', so a live
--   peer does not time out.
--
--   The probe runs on the watchdog thread and must return immediately,
--   like 'decide'; for example, the probe only enqueues the PING.  A
--   synchronous exception from the probe times the task out.
--
-- @since 0.5.3
setTimeoutProbing :: Word64 -> IO () -> Action
setTimeoutProbing = SetTimeoutProbing

-- | No limit. The task may take as long as it likes until the
--   context changes again: an application is running, say.
unlimited :: Action
unlimited = Unlimited

-- | Stop watching this task, for good. The same as 'handOver'.
abort :: Action
abort = Abort

-- | Times the task out immediately: 'timedOutSTM' succeeds.  Unlike
--   @'setTimeout' 0@, the time which the task then gets to finish by
--   itself is based on the last timeout set: a quarter of that timeout,
--   at least 0.1 and at most 1 second, or 1 second if no timeout was set.
--   If the task has not finished by then, the last resort given to
--   'withWatchdog' runs.
timedOut :: Action
timedOut = TimedOut

----------------------------------------------------------------

-- | The context, with a count of the updates made to it. The watchdog
--   waits for the count to move rather than compare two contexts, so a
--   context needs no 'Eq'.
data Recorded a = Recorded !Int !(ContextFor a)

-- | The supervised state of one task.
data Watchdog a = Watchdog
    { wdRecorded :: TVar (Recorded a)
    , wdTimedOut :: TVar Bool
    , wdHandedOver :: TVar Bool
    }

-- | Creating the state of a task, with what it is doing now.
newWatchdog :: ContextFor a -> IO (Watchdog a)
newWatchdog ctx = do
    wdRecorded <- newTVarIO $ Recorded 0 ctx
    wdTimedOut <- newTVarIO False
    wdHandedOver <- newTVarIO False
    return Watchdog{..}

-- | Recording what the task is now doing. This is how a
--   task tells its watchdog about any change, and each change is
--   what 'decide' is asked about.
--
--   For example, in HTTP\/1 connection handling, 'update' would be
--   called when the headers have been received, to signify that the
--   application starts running server code, which would probably result
--   in an 'unlimited' action, until 'update' is called again when the
--   request body starts being read.
update :: (ContextFor a -> ContextFor a) -> Watchdog a -> IO ()
update f = atomically . updateSTM f

-- | 'update' as part of a transaction of the caller's own.
updateSTM :: (ContextFor a -> ContextFor a) -> Watchdog a -> STM ()
updateSTM f wd = modifyTVar' (wdRecorded wd) $ \(Recorded n ctx) ->
    Recorded (n + 1) (f ctx)

----------------------------------------------------------------

-- | Succeeding once the watchdog has decided that the task timed
--   out. Retrying otherwise, and will retry forever once the task has been
--   handed over.
timedOutSTM :: Watchdog a -> STM ()
timedOutSTM wd = decided wd >>= check

-- | Whether the watchdog has decided that the task timed out.
--
--   Will always return 'False' if the watchdog has been stopped with
--   'abort', or 'handOver' has been used.
isTimedOut :: Watchdog a -> IO Bool
isTimedOut wd = atomically $ decided wd

decided :: Watchdog a -> STM Bool
decided wd = do
    out <- readTVar $ wdTimedOut wd
    if out
        then not <$> readTVar (wdHandedOver wd)
        else pure False

----------------------------------------------------------------

-- | Stops watching the task, so that another owner can supervise the
--   task with a watchdog of its own.  The same as 'decide' answering
--   'abort'.
--
--   After 'handOver', the watchdog thread ends, 'timedOutSTM' never
--   succeeds again, 'update' does nothing, and the last resort given to
--   'withWatchdog' is not started any more.  A last resort which has
--   already started may still run; 'withWatchdog' waits for the last
--   resort to finish.
--
--   A watchdog cannot watch the task again after 'handOver'.
handOver :: Watchdog a -> IO ()
handOver wd = atomically $ writeTVar (wdHandedOver wd) True

----------------------------------------------------------------

data Event = Stop | Changed | Expired

-- | Runs the body while a watchdog thread watches the task.  The
--   watchdog thread calls 'decide' at the start and whenever the task
--   records a change with 'update', and ends when the body ends.  Call
--   'withWatchdog' only once for each watchdog.
--
--   If the task has not finished by itself in the time it gets after a
--   timeout (see 'setTimeout'), the watchdog thread runs the last resort,
--   the second argument, which typically throws an exception to the
--   thread running the body.
--
--   If the last resort is running when the body ends, 'withWatchdog'
--   waits for the last resort to finish, and the exception which the
--   last resort throws to the calling thread is thrown from
--   'withWatchdog', even if the body returned.  Under an uninterruptible
--   mask, 'withWatchdog' does not wait for the last resort.
withWatchdog :: WatchdogFor a => Watchdog a -> IO () -> IO b -> IO b
withWatchdog wd lastResort body = E.mask $ \restore -> do
    done <- newTVarIO False
    finished <- newTVarIO False
    void $ forkIOWithUnmask $ \unmask -> do
        myThreadId >>= \me -> labelThread me "watchdog"
        unmask (watchdog wd lastResort done)
            `E.finally` atomically (writeTVar finished True)
    restore body `E.finally` do
        atomically $ writeTVar done True
        -- The last resort may be on its way: it lands in this wait, which
        -- is interruptible for it.  Whatever arrives meanwhile is held
        -- until the watchdog has finished, and the first thrown then.
        awaiting finished Nothing

-- | Waiting for the watchdog thread to finish, holding what arrives.
--   Uninterruptibly masked, a last resort throwing to this thread could
--   never arrive, and the watchdog is not waited for.
awaiting :: TVar Bool -> Maybe E.SomeException -> IO ()
awaiting finished held = do
    st <- E.getMaskingState
    if st == E.MaskedUninterruptible
        then mapM_ E.throwIO held
        else do
            r <- E.try $ atomically $ readTVar finished >>= check
            case r of
                Right () -> mapM_ E.throwIO held
                Left e -> awaiting finished (held <|> Just e)

watchdog :: WatchdogFor a => Watchdog a -> IO () -> TVar Bool -> IO ()
watchdog wd lastResort done = do
    Recorded n curr <- readTVarIO $ wdRecorded wd
    action <- deciding Nothing curr
    loop n curr action Nothing Nothing Nothing
  where
    -- A failing 'decide' or probe times the task out, instead of silently
    -- ending the supervision.
    deciding mprev curr = decide mprev curr `E.catch` failed TimedOut
    failed :: x -> E.SomeException -> IO x
    failed x e = case E.fromException e of
        Just (E.SomeAsyncException _) -> E.throwIO e
        Nothing -> return x

    -- Applies the action which 'decide' returned, then waits for the next
    -- event.
    loop _ _ Abort _ _ _ = handOver wd
    -- 'TimedOut' expires the task immediately, without going through
    -- 'wait': a change arriving during that wait would delay the expiry.
    loop _ _ TimedOut budget _ _ = expire budget
    loop n prev action budget0 deadline0 probe0 = do
        (budget, deadline, probe) <- apply action budget0 deadline0 probe0
        wait n prev budget deadline probe

    -- Waits for a change, or for the time of the probe if one is due (it
    -- comes before the deadline), or else for the deadline.
    wait n prev budget deadline probe = do
        ev <- waitFor (Just n) =<< remaining (maybe deadline (Just . fst) probe)
        case ev of
            Stop -> return ()
            Expired -> fire n prev budget deadline probe
            Changed -> do
                -- 'decide' is called at most once per interval, however
                -- often the task records: 'update' only writes a 'TVar',
                -- and 'decide' sees the latest record.  This wait ignores
                -- changes, or the next change would end it immediately.
                quiet <- waitFor Nothing $ Just $ interval budget
                case quiet of
                    Stop -> return ()
                    _ -> do
                        Recorded n' curr <- readTVarIO $ wdRecorded wd
                        action' <- deciding (Just prev) curr
                        let loopAgain = loop n' curr action' budget deadline probe
                        case action' of
                            -- If the time has passed and the change does
                            -- not count, do not wait again.
                            Ignore -> do
                                late <- passed $ maybe deadline (Just . fst) probe
                                if late
                                    then fire n' curr budget deadline probe
                                    else loopAgain
                            _ -> loopAgain

    -- The time has come: runs the probe if one is due, or else times out.
    fire n prev budget deadline (Just (_, run)) = do
        ok <- (True <$ run) `E.catch` failed False
        if ok
            then wait n prev budget deadline Nothing
            else expire budget
    fire _ _ budget _ Nothing = expire budget

    expire budget = do
        atomically $ writeTVar (wdTimedOut wd) True
        -- The task then has the same interval to finish by itself,
        -- whatever it does meanwhile.  At least a tenth of a second, so
        -- that a zero or tiny timeout still leaves it some time.
        quiet <- waitFor Nothing $ Just $ max 100_000 $ interval budget
        case quiet of
            Stop -> return ()
            _ -> lastResort

    passed Nothing = return False
    passed (Just d) = (>= d) <$> getNow

    apply action budget deadline probe = do
        now <- getNow
        return $ case action of
            Ignore -> (budget, deadline, probe)
            Unlimited -> (budget, Nothing, Nothing)
            SetTimeout us -> (Just us, Just $ after now us, Nothing)
            SetTimeoutProbing us run ->
                (Just us, Just $ after now us, Just (after now (us `div` 2), run))
            TimedOut -> (budget, Just now, Nothing)
            Abort -> (budget, deadline, probe)

    -- The time the given microseconds after now, in nanoseconds.  A time
    -- which does not fit is 'maxBound' instead of wrapping around.
    after :: Word64 -> Word64 -> Word64
    after now us
        | us >= (maxBound - now) `div` 1000 = maxBound
        | otherwise = now + us * 1000

    -- A quarter of what is being waited out, capped at one second, and
    -- one second when nothing is.  In microseconds.
    interval :: Maybe Word64 -> Int
    interval = maybe 1_000_000 (fromIntegral . max 1 . min 1_000_000 . (`div` 4))

    -- How long there is left until the deadline, in microseconds.
    remaining :: Maybe Word64 -> IO (Maybe Int)
    remaining Nothing = return Nothing
    remaining (Just d) = do
        now <- getNow
        -- Subtracting 'Word64' wraps, so a deadline already passed is the
        -- shortest wait there is, not the longest.
        return $ Just $ if now >= d then 1 else toMicros (d - now)

    -- If the task moved and the timer expired at the same time, it
    -- moved: a task which turns out to be alive is not given up on.
    waitFor :: Maybe Int -> Maybe Int -> IO Event
    waitFor mseen mt =
        withTimer mt $ \expired ->
            atomically $ stopped <|> handedOver <|> changed <|> timeUp expired
      where
        stopped = readTVar done >>= check >> return Stop
        -- Handed over: this watchdog is finished with the task,
        -- whatever it was about to decide.
        handedOver = readTVar (wdHandedOver wd) >>= check >> return Stop
        -- Changes since the count given, if one is.
        changed = case mseen of
            Nothing -> retry
            Just seen -> do
                Recorded n _ <- readTVar $ wdRecorded wd
                check $ n /= seen
                return Changed
        timeUp expired = expired >> return Expired

-- | Monotonic time in nanoseconds.
getNow :: IO Word64
getNow = getMonotonicTimeNSec

-- | Nanoseconds as the microseconds the timer takes, which is an 'Int'.
--   What does not fit is longer than any timeout worth setting.
toMicros :: Word64 -> Int
toMicros ns = fromIntegral $ max 1 $ min cap $ ns `div` 1000
  where
    cap = fromIntegral (maxBound :: Int)

----------------------------------------------------------------

-- | Running a body with an STM action which succeeds once the time
--   passed. The timer is cancelled when the body finishes.
withTimer :: Maybe Int -> (STM () -> IO a) -> IO a
withTimer Nothing body = body retry
withTimer (Just t) body = do
    var <- newTVarIO False
    mgr <- EV.getSystemTimerManager
    E.bracket
        (EV.registerTimeout mgr t $ atomically $ writeTVar var True)
        (EV.unregisterTimeout mgr)
        $ \_ -> body (readTVar var >>= check)
