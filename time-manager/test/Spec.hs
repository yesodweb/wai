{-# LANGUAGE CPP #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE NoMonoLocalBinds #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Main where

import Test.Hspec

#if defined(mingw32_HOST_OS)
import qualified System.TimeManager.Windows as EV
#else
import qualified GHC.Event as EV
#endif

import Control.Concurrent (
    MVar,
    forkIO,
    killThread,
    myThreadId,
    newEmptyMVar,
    putMVar,
    takeMVar,
    threadDelay,
    tryPutMVar,
    yield,
 )
import Control.Concurrent.STM (atomically, newTVarIO, readTVar, writeTVar)
import qualified Control.Concurrent.STM as STM
import Control.Exception (AssertionFailed (..), finally, throwIO)
import qualified Control.Exception as E
import Control.Monad (forM_, unless, void, when)
import Data.Maybe (isNothing)
import Data.IORef as I (
    IORef,
    atomicModifyIORef',
    newIORef,
    readIORef,
    writeIORef,
 )
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc.Sync (
    getUncaughtExceptionHandler,
    setUncaughtExceptionHandler,
 )
import System.ThreadManager (
    ThreadManager,
    countManaged,
    forkManaged,
    forkManagedFinally,
    forkManagedTimeout,
    forkManagedTimeoutFinally,
    forkManagedUnmaskFinally,
    forkManagedResult,
    ManagedThreadKilled (..),
    ManagedThreadStopped (..),
    managedThreadId,
    newThreadManager,
    pollManagedSTM,
    reserveManaged,
    stopAfter,
    stopGracefullyAfter,
    takeReservation,
    withThreadManager,
    waitManaged,
    waitManagedSTM,
    waitStoppingSTM,
    waitUntilAllGone,
    waitUntilAllGoneFor,
 )
import System.TimeManager
import System.TimeManager.Internal
import System.Watchdog (
    WatchdogFor (..),
    newWatchdog,
    setTimeoutProbing,
    timedOutSTM,
    update,
    withWatchdog,
 )
import qualified System.Timeout as Timeout
import qualified System.Watchdog as W
import Test.HUnit (assertBool)

main :: IO ()
main = hspec $ do
    describe "Watchdog, probing" $ do
        it "keeps a task whose peer answers the probe" $ do
            (r, probes) <- probing True
            r `shouldBe` Nothing
            -- One probe per 0.15 seconds: half of the timeout, then a
            -- quarter before the answer is looked at.  So 6 in a second.
            probes `shouldSatisfy` (>= 5)
        it "times out a task whose probe fails" $ do
            wd <- newWatchdog $ Probed $ throwIO $ userError "probe"
            r <- withWatchdog wd (return ()) $
                Timeout.timeout 1_000_000 $ atomically $ timedOutSTM wd
            r `shouldBe` Just ()

        it "times out a task whose peer does not answer, after one probe" $ do
            (r, probes) <- probing False
            r `shouldBe` Just ()
            probes `shouldBe` 1
    describe "Watchdog, busy" $
        it "times out a task whose changes do not count, however many" $ do
            wd <- newWatchdog Busy
            busy <- forkIO $ forever' $ update id wd
            r <-
                withWatchdog wd (return ()) (Timeout.timeout 2_000_000 $ atomically $ timedOutSTM wd)
                    `finally` killThread busy
            r `shouldBe` Just ()
    describe "ThreadManager, once stopped" $ do
        -- 'setup' refuses to record a thread forked before the stop and
        -- scheduled after it.  That must not escape the fork, and must not
        -- take the cleanup with it.
        it "does not let forkManagedTimeout's refusal escape the fork" $ do
            tm <- newThreadManager
            stopAfter tm (return ()) $ \_ -> return ()
            ran <- freshRef
            escaped <- freshRef
            handler0 <- getUncaughtExceptionHandler
            setUncaughtExceptionHandler $ \_ -> I.writeIORef escaped True
            forkManagedTimeout tm defaultManager "probe" $ \_ -> I.writeIORef ran True
            threadDelay 200_000
            setUncaughtExceptionHandler handler0
            ran `refShouldBe` False
            escaped `refShouldBe` False

        itRunsTheCleanupOf "forkManagedFinally" $
            \tm label -> forkManagedFinally tm label (return ())

        itRunsTheCleanupOf "forkManagedTimeoutFinally" $
            \tm label -> forkManagedTimeoutFinally tm defaultManager label (\_ -> return ())

        itRunsTheCleanupOf "forkManagedUnmaskFinally" $
            \tm label -> forkManagedUnmaskFinally tm label (\_ -> return ())

    describe "ThreadManager, the action of a fork with a cleanup" $ do
        itLetsTheExceptionOutOf "forkManagedFinally" forkManagedFinally

        itLetsTheExceptionOutOf "forkManagedTimeoutFinally" $
            \tm label io -> forkManagedTimeoutFinally tm defaultManager label (\_ -> io)

        itLetsTheExceptionOutOf "forkManagedUnmaskFinally" $
            \tm label io -> forkManagedUnmaskFinally tm label (\unmask -> unmask io)

    describe "ThreadManager, threads with a result" $ do
        it "keeps what the thread returned" $ do
            tm <- newThreadManager
            m <- forkManagedResult tm "probe" $ return (42 :: Int)
            r <- atomically $ waitManagedSTM m
            r `shouldBeRight` 42
            waitUntilAllGoneFor tm 1_000_000 `shouldReturn` True

        it "keeps what the thread threw, and does not throw it on" $ do
            let boom = userError "boom"
            tm <- newThreadManager
            m <- forkManagedResult tm "probe" $ throwIO boom >> return ()
            r <- atomically $ waitManagedSTM m
            case r of
                Left e -> E.fromException e `shouldBe` Just boom
                Right () -> expectationFailure "returned"

        it "gives up waiting for a thread which swallows the kill, after the cap" $ do
            t0 <- getMonotonicTimeNSec
            withThreadManager 200_000 $ \tm ->
                void $ forkManagedResult tm "probe" $
                    E.uninterruptibleMask_ (threadDelay 2_000_000)
            t1 <- getMonotonicTimeNSec
            (t1 - t0) `shouldSatisfy` (< 1_500_000_000)

        it "is stopped with the scope of withThreadManager" $ do
            m <- withThreadManager 1_000_000 $ \tm -> forkManagedResult tm "probe" $ threadDelay 10_000_000
            -- Killed and waited for by then.
            r <- atomically $ pollManagedSTM m
            maybe (expectationFailure "not ended") (`shouldHaveBeenStoppedBy` isStopped) r

        it "hands its waiter someone else's kill as a synchronous exception" $ do
            tm <- newThreadManager
            m <- forkManagedResult tm "probe" $ threadDelay 10_000_000
            threadDelay 50_000
            killThread $ managedThreadId m
            r <- E.try $ waitManaged m
            case r of
                Left e
                    | Just (ManagedThreadKilled k) <- E.fromException e ->
                        E.fromException k `shouldBe` Just E.ThreadKilled
                _ -> expectationFailure "not handed as ManagedThreadKilled"
            waitUntilAllGoneFor tm 1_000_000 `shouldReturn` True

        -- The thread gets 'KilledByThreadManager', but the waiter was not
        -- killed, so it is handed the synchronous 'ManagedThreadStopped'.
        it "does not hand its waiter the kill of the manager's" $ do
            tm <- newThreadManager
            m <- forkManagedResult tm "probe" $ threadDelay 10_000_000
            threadDelay 50_000
            stopAfter tm (return ()) $ \_ -> return ()
            r <- E.try $ waitManaged m
            r `shouldHaveBeenStoppedBy` isStopped

        it "runs the thread in the caller's masking state" $ do
            tm <- newThreadManager
            m0 <- forkManagedResult tm "probe" E.getMaskingState
            m1 <- E.mask_ $ forkManagedResult tm "probe" E.getMaskingState
            r0 <- atomically $ waitManagedSTM m0
            r1 <- atomically $ waitManagedSTM m1
            r0 `shouldBeRight` E.Unmasked
            r1 `shouldBeRight` E.MaskedInterruptible

        it "tells the thread it runs on" $ do
            tm <- newThreadManager
            var <- newEmptyMVar
            m <- forkManagedResult tm "probe" $ myThreadId >>= putMVar var
            takeMVar var `shouldReturn` managedThreadId m

        it "tells nothing before the thread has ended" $ do
            tm <- newThreadManager
            go <- newEmptyMVar
            m <- forkManagedResult tm "probe" $ takeMVar go
            atomically (isNothing <$> pollManagedSTM m) `shouldReturn` True
            putMVar go ()
            r <- atomically $ waitManagedSTM m
            r `shouldBeRight` ()

        it "ends with the kill of the manager stopping" $ do
            tm <- newThreadManager
            m <- forkManagedResult tm "probe" $ threadDelay 10_000_000
            threadDelay 50_000
            stopAfter tm (return ()) $ \_ -> return ()
            r <- Timeout.timeout 1_000_000 $ atomically $ waitManagedSTM m
            maybe (expectationFailure "not ended") (`shouldHaveBeenStoppedBy` isStopped) r

        it "ends a thread the stopped manager does not run" $ do
            tm <- newThreadManager
            stopAfter tm (return ()) $ \_ -> return ()
            m <- forkManagedResult tm "probe" $ return ()
            r <- Timeout.timeout 1_000_000 $ atomically $ waitManagedSTM m
            maybe (expectationFailure "not ended") (`shouldHaveBeenStoppedBy` isStopped) r

    describe "ThreadManager, stopped with a grace" $ do
        it "lets a thread waiting for the stop end by itself" $ do
            tm <- newThreadManager
            ended <- newEmptyMVar
            forkManaged tm "probe" $
                (atomically (waitStoppingSTM tm) >> putMVar ended "itself")
                    `E.catch` \(E.SomeException e) -> putMVar ended (show e)
            threadDelay 50_000
            stopGracefullyAfter tm 1_000_000 (return ()) $ \_ -> return ()
            takeMVar ended `shouldReturn` "itself"
            atomically (countManaged tm) `shouldReturn` 0

        it "kills a thread which does not end within the grace" $ do
            tm <- newThreadManager
            forkManaged tm "probe" $ threadDelay 10_000_000
            threadDelay 50_000
            t0 <- getMonotonicTimeNSec
            stopGracefullyAfter tm 200_000 (return ()) $ \_ -> return ()
            t1 <- getMonotonicTimeNSec
            (t1 - t0) `shouldSatisfy` (>= 200_000_000)
            waitUntilAllGoneFor tm 1_000_000 `shouldReturn` True

        it "runs the cleanup and rethrows when the action throws" $ do
            let action = userError "action"
            tm <- newThreadManager
            cleaned <- newEmptyMVar
            r <-
                E.try $
                    stopGracefullyAfter tm 100_000 (throwIO action >> return ()) $
                        putMVar cleaned
            r `shouldHaveBeenStoppedBy` (== action)
            (>>= E.fromException) <$> takeMVar cleaned `shouldReturn` Just action

        it "is ended by an exception in the grace, killing and cleaning up first" $ do
            tm <- newThreadManager
            started <- newEmptyMVar
            forkManaged tm "probe" $ putMVar started () >> threadDelay 10_000_000
            takeMVar started
            cleaned <- newEmptyMVar
            stopping <- newEmptyMVar
            stopper <- forkIO $ do
                r <- E.try $ stopGracefullyAfter tm 10_000_000 (return ()) $ \_ -> putMVar cleaned ()
                putMVar stopping (either (\e -> show (e :: E.SomeException)) (const "returned") r)
            threadDelay 100_000
            -- Not held off until the grace is over.
            Timeout.timeout 1_000_000 (killThread stopper) `shouldReturn` Just ()
            Timeout.timeout 1_000_000 (takeMVar stopping) `shouldReturn` Just (show E.ThreadKilled)
            takeMVar cleaned `shouldReturn` ()
            waitUntilAllGoneFor tm 1_000_000 `shouldReturn` True

        it "says when the threads are not gone in time" $ do
            tm <- newThreadManager
            forkManaged tm "probe" $ threadDelay 10_000_000
            waitUntilAllGoneFor tm 100_000 `shouldReturn` False
            stopAfter tm (return ()) $ \_ -> return ()

    describe "ThreadManager" $ do
        it "fails loudly when a reservation is taken by another manager" $ do
            a <- newThreadManager
            b <- newThreadManager
            rsv <- reserveManaged a
            takeReservation b rsv (return ())
            atomically (countManaged b)
                `shouldThrow` (\(AssertionFailed _) -> True)

        it "has none left only once their cleanups are done" $ do
            tm <- newThreadManager
            ref <- freshRef
            forkManagedFinally
                tm
                "probe"
                (threadDelay 100_000)
                (threadDelay 300_000 >> I.writeIORef ref True)
            -- The action is over and the cleanup is still running.
            threadDelay 200_000
            waitUntilAllGone tm
            ref `refShouldBe` True

        it "still owns a thread it killed until that thread is gone" $ do
            tm <- newThreadManager
            ref <- freshRef
            started <- newEmptyMVar
            -- The cleanup here is the thread's own, not one the manager
            -- runs for it, so what is tested is an ordinary managed
            -- thread unwinding.
            forkManaged tm "probe" $
                (putMVar started () >> threadDelay 10_000_000)
                    `finally` (threadDelay 300_000 >> I.writeIORef ref True)
            takeMVar started
            threadDelay 50_000
            -- 'throwTo' waits for the exception to be taken, not for the
            -- thread to be gone.
            stopAfter tm (return ()) $ \_ -> return ()
            threadDelay 50_000
            atomically (countManaged tm) `shouldReturn` 1
            waitUntilAllGone tm
            ref `refShouldBe` True

        it "stops immediately, even with a thread which cannot take the kill" $ do
            tm <- newThreadManager
            ready <- newEmptyMVar
            release <- newEmptyMVar
            forkManaged tm "masked" $
                E.uninterruptibleMask_ $ putMVar ready () >> takeMVar release
            takeMVar ready
            m <- forkManagedResult tm "probe" $ threadDelay 10_000_000
            t0 <- getMonotonicTimeNSec
            stopAfter tm (return ()) $ \_ -> return ()
            t1 <- getMonotonicTimeNSec
            (t1 - t0) `shouldSatisfy` (< 500_000_000)
            r <- atomically $ waitManagedSTM m
            r `shouldHaveBeenStoppedBy` isStopped
            putMVar release ()

        it "does not cut a cleanup short with its kill" $ do
            tm <- newThreadManager
            entered <- newEmptyMVar
            ref <- freshRef
            forkManagedFinally tm "probe" (return ()) $ do
                putMVar entered ()
                threadDelay 200_000
                I.writeIORef ref True
            takeMVar entered
            stopAfter tm (return ()) $ \_ -> return ()
            waitUntilAllGone tm
            ref `refShouldBe` True

        it "runs the cleanup of a thread which took the kill only as it ended" $ do
            tm <- newThreadManager
            ready <- newEmptyMVar
            gate <- newEmptyMVar
            ref <- freshRef
            forkManagedFinally
                tm
                "masked"
                (E.uninterruptibleMask_ $ putMVar ready () >> takeMVar gate)
                (I.writeIORef ref True)
            takeMVar ready
            stopAfter tm (return ()) $ \_ -> return ()
            putMVar gate ()
            waitUntilAllGoneFor tm 1_000_000 `shouldReturn` True
            ref `refShouldBe` True

        it "does not kill again a thread a stop inside has killed" $ do
            ref <- freshRef
            withThreadManager 2_000_000 $ \outer ->
                stopGracefullyAfter outer 50_000 (do
                    forkManaged outer "probe" $
                        threadDelay 10_000_000
                            `finally` (threadDelay 300_000 >> I.writeIORef ref True)
                    threadDelay 50_000) $ \_ -> return ()
            ref `refShouldBe` True

        it "does not cut the cleanup of a thread its timeout has killed" $ do
            tm <- newThreadManager
            m <- initialize 10_000
            unwinding <- newEmptyMVar
            ref <- freshRef
            forkManagedTimeout tm m "probe" $ \_ ->
                threadDelay 10_000_000 `finally` do
                    putMVar unwinding ()
                    threadDelay 300_000
                    I.writeIORef ref True
            takeMVar unwinding
            stopAfter tm (return ()) $ \_ -> return ()
            waitUntilAllGoneFor tm 2_000_000 `shouldReturn` True
            ref `refShouldBe` True

        -- A thread timed out while it cannot take the kill must not hold up
        -- the system timer manager, which every 'threadDelay' waits on.
        it "does not stop the timers on a masked thread timing out" $ do
            tm <- newThreadManager
            m <- initialize 10_000
            release <- newEmptyMVar
            forkManagedTimeout tm m "masked" $ \_ ->
                E.uninterruptibleMask_ $ takeMVar release
            -- Released without the timer manager, which may be stuck.
            t0 <- getMonotonicTimeNSec
            _ <- forkIO $ do
                let spin = do
                        now <- getMonotonicTimeNSec
                        unless (now - t0 >= 1_000_000_000) $ yield >> spin
                spin
                putMVar release ()
            threadDelay 100_000
            t1 <- getMonotonicTimeNSec
            (t1 - t0) `shouldSatisfy` (< 500_000_000)

    describe "TimeManager" $ do
        it "defaultManager == no manager" $
            defaultManager `shouldSatisfy` isNoManager

        it "initializes negative manager" $ do
            let check = (`shouldBe` defaultManager)
            initialize (-10) >>= check
            withManager (-5) check

        it "empty handle is correct" $
            handleTimeout emptyHandle `shouldBe` 0

        it "empty handle check is consistent" $ do
            assertBool "emptyHandle not empty" $
                isEmptyHandle emptyHandle

        it "gives emptyHandle when registering defaultManager" $ do
            hndl <- register defaultManager $ pure ()
            assertBool "got non-empty handle" $ isEmptyHandle hndl

        it "throws TimeoutThread exception" $
            throwsTimeoutThread $ do
                mngr <- initialize timeoutAmount
                _hndl <- registerKillThread mngr $ pure ()
                waitLong

        it "defaultManager doesn't kill thread" $ do
            _hndl <- registerKillThread defaultManager $ pure ()
            waitShort

        it "withHandle: registers timeout" $
            withHandleTest mgr1 $ \check _ -> do
                waitShort
                check True

        it "withHandle: doesn't register timeout" $
            withHandleTest defaultManager $ \check _ -> do
                waitShort
                check False

        -- We make a ref on the outside, to check that the ref is indeed
        -- set before the timeout kills the action inside.
        it "withHandleKillThread: registers timeout (and kills)" $ do
            ref <- freshRef
            withHandleKillTest (Just ref) mgr1 $ \_ _ ->
                throwsTimeoutThread waitShort
            ref `refShouldBe` True

        it "withHandleKillThread: doesn't register timeout" $
            withHandleKillTest Nothing defaultManager $ \check _ -> do
                waitShort >> check False

        -- The body ends just as the timeout expires, so that the kill is
        -- decided on while the body is leaving.  It must not land after
        -- 'withHandleKillThread' has returned.
        it "withHandleKillThread: TimeoutThread does not escape" $ do
            m <- initialize 2_000
            escaped <- I.newIORef (0 :: Int)
            forM_ [1 .. 1_000 :: Int] $ \i -> do
                r <- E.try $ do
                    withHandleKillThread m (pure ()) $ \_ ->
                        threadDelay $ 1_900 + i `mod` 200
                    threadDelay 1_000
                case r of
                    Left TimeoutThread -> I.atomicModifyIORef' escaped $ \n -> (n + 1, ())
                    Right () -> pure ()
            I.readIORef escaped `shouldReturn` 0

        -- Nested, each catches only its own timer's kill.
        it "withHandleKillThread: an inner one lets the outer one's kill through" $ do
            outer <- initialize 50_000
            inner <- initialize 1_000_000
            reached <- freshRef
            withHandleKillThread outer (return ()) $ \_ -> do
                withHandleKillThread inner (return ()) $ \_ ->
                    threadDelay 2_000_000
                -- Reached only if the inner one swallowed the outer kill.
                I.writeIORef reached True
            reached `refShouldBe` False

        -- Likewise, the timeout action must not run once
        -- 'withHandleKillThread' has returned.
        it "withHandleKillThread: no timeout action after it returns" $ do
            m <- initialize 2_000
            late <- I.newIORef (0 :: Int)
            forM_ [1 .. 1_000 :: Int] $ \i -> do
                returned <- I.newIORef False
                let onTimeout = do
                        r <- I.readIORef returned
                        when r $ I.atomicModifyIORef' late $ \n -> (n + 1, ())
                withHandleKillThread m onTimeout $ \_ ->
                    threadDelay $ 1_900 + i `mod` 200
                I.writeIORef returned True
                threadDelay 1_000
            I.readIORef late `shouldReturn` 0

        it "cancel/pause works as expected" $ do
            m <- mkTestManager
            let killUnless f = do
                    hndl <- registerKillThread m (pure ())
                    _ <- f hndl
                    waitLong
            throwsTimeoutThread $ killUnless pure
            killUnless cancel
            killUnless pause

        it "tickle works as expected" $ do
            m <- mkTestManager
            withHandleTest m $ \check hndl -> do
                forM_ [(1 :: Int) .. 20] $ \_ -> do
                    waitShort
                    tickle hndl
                check False

        let runAndWaitForTimeout f =
                runIt $ \hndl -> do
                    void $ f hndl
                    waitLong
        it "resume works as expected (nothing)" $ do
            -- Doing nothing kills the thread
            throwsTimeoutThread . runAndWaitForTimeout $ \_ -> pure ()
        it "resume works as expected (pause)" $ do
            -- Pausing stops the kill
            runAndWaitForTimeout $ \hndl -> do
                waitShort >> pause hndl
        it "resume works as expected (pause/resume)" $ do
            -- Resuming kills the thread again
            throwsTimeoutThread . runAndWaitForTimeout $ \hndl -> do
                waitShort >> pause hndl
                waitLong >> resume hndl
        it "resume works as expected (cancel/resume)" $ do
            -- Cancelling is unresumable
            runAndWaitForTimeout $ \hndl -> do
                waitShort >> cancel hndl
                waitLong >> resume hndl
        it "resume works as expected (cancel/pause/resume)" $ do
            -- Cancelling and then pausing is still unresumable
            runAndWaitForTimeout $ \hndl -> do
                waitShort >> cancel hndl
                waitShort >> pause hndl
                waitLong >> resume hndl
            -- Pausing, then cancelling doesn't change anything
            runAndWaitForTimeout $ \hndl -> do
                waitShort >> pause hndl
                waitShort >> cancel hndl
                waitLong >> resume hndl
        it "finished timeout won't resume" $ do
            -- If the timeout action runs, resume shouldn't work
            counter <- I.newIORef (0 :: Int)
            m <- mkTestManager
            let increase = I.atomicModifyIORef' counter $ \i -> (i + 1, ())
            withHandle m increase $ \h -> do
                let checkCount x = do
                        i <- I.readIORef counter
                        i `shouldBe` x
                    timeoutOnlyRanOnce = waitLong >> checkCount 1

                checkCount 0
                -- waiting lets the timeout
                timeoutOnlyRanOnce
                -- resuming should not influence the counter
                resume h
                timeoutOnlyRanOnce
                -- pausing after it runs also doesn't re-arm the timeout
                pause h
                resume h
                timeoutOnlyRanOnce
                -- cancel also doesn't re-arm the timeout
                cancel h
                pause h
                resume h
                timeoutOnlyRanOnce

        it "reschedules an expired callback for the remaining timeout" $ do
            m <- initialize 1_000_000
            fired <- newEmptyMVar
            withHandle m (putMVar fired ()) $ \h -> do
                threadDelay 500_000
                -- Model a renewal after GHC has queued the original callback.
                -- Updating GHC's timer here would remove that stale callback.
                withLock (handleLock h) $ do
                    now <- getMonotonicTimeNSec
                    I.writeIORef (handleLastRenewed h) now
                Timeout.timeout 750_000 (takeMVar fired)
                    `shouldReturn` Nothing
                Timeout.timeout 1_000_000 (takeMVar fired)
                    `shouldReturn` Just ()

        it "tickle renews a timeout without editing GHC's timer queue" $ do
            m <- initialize 1_000_000
            fired <- newEmptyMVar
            withHandle m (putMVar fired ()) $ \h -> do
                threadDelay 500_000
                -- The timer manager is not to be used: only the deadline
                -- moves, and the callback queued at the start finds that out.
                tickle h{handleTimerManager = error "tickle used the manager"}
                Timeout.timeout 750_000 (takeMVar fired)
                    `shouldReturn` Nothing
                Timeout.timeout 1_000_000 (takeMVar fired)
                    `shouldReturn` Just ()

        it "resume also works as tickle" $
            testResume resume

        it "resume also works as tickle with pauses" $
            testResume $ \hndl -> do
                resume hndl
                pause hndl
                resume hndl

        it "old resume did NOT work as tickle" $
            throwsTimeoutThread $
                testResume oldResume
  where
    withHandleTest = withTest withHandle Nothing
    withHandleKillTest = withTest withHandleKillThread
    -- Test that starts with a 'False' IORef and on timeout sets it to true
    withTest withF mRef m f = do
        ref <- maybe freshRef pure mRef
        withF m (I.writeIORef ref True) . f $ refShouldBe ref
    -- run with a 100ms timeout and kill
    runIt f = do
        m <- mkTestManager
        void $ f =<< registerKillThread m (pure ())
    -- Long enough that a short wait does not overrun it on a loaded CI
    -- runner, or with Windows' timer resolution of about 15ms.
    timeoutAmount = 100_000
    mkTestManager = initialize timeoutAmount
    -- Waiting a lot less than the timeout takes
    waitShort = threadDelay $ timeoutAmount `div` 5
    -- Waiting a lot longer than the timeout takes
    waitLong = threadDelay $ timeoutAmount * 5
    -- "resuming" every 2.5ms 20 times
    testResume f = do
        runIt $ \hndl -> do
            forM_ [(1 :: Int) .. 20] $ \_ -> waitShort >> f hndl

mgr1 :: Manager
mgr1 = Manager 1

-- | The cleanup of a fork that takes one runs even when the manager has
--   been stopped and the thread is refused.
itRunsTheCleanupOf
    :: String
    -> (ThreadManager -> String -> IO () -> IO ())
    -- ^ The fork, with its action already given and its cleanup to come
    -> Spec
itRunsTheCleanupOf name fork =
    it ("runs the cleanup of " ++ name) $ do
        tm <- newThreadManager
        stopAfter tm (return ()) $ \_ -> return ()
        done <- newEmptyMVar
        fork tm "probe" $ putMVar done ()
        ranWithin 500_000 done `shouldReturn` True

-- | An exception from the action of a fork that takes a cleanup leaves the
--   thread, after the cleanup has run.
itLetsTheExceptionOutOf
    :: String
    -> (ThreadManager -> String -> IO () -> IO () -> IO ())
    -> Spec
itLetsTheExceptionOutOf name fork =
    it ("lets an exception from the action of " ++ name ++ " out") $ do
        tm <- newThreadManager
        escaped <- newEmptyMVar
        cleaned <- freshRef
        handler0 <- getUncaughtExceptionHandler
        setUncaughtExceptionHandler $ \_ -> void $ tryPutMVar escaped ()
        fork tm "probe" (throwIO $ userError "probe") (I.writeIORef cleaned True)
        out <- ranWithin 500_000 escaped
        setUncaughtExceptionHandler handler0
        out `shouldBe` True
        cleaned `refShouldBe` True

-- | Whether the 'MVar' was filled within the time.
ranWithin :: Int -> MVar () -> IO Bool
ranWithin us var = do
    r <- newEmptyMVar
    void $ forkIO $ takeMVar var >> putMVar r True
    void $ forkIO $ threadDelay us >> putMVar r False
    takeMVar r

freshRef :: IO (IORef Bool)
freshRef = I.newIORef False

refShouldBe :: IORef Bool -> Bool -> IO ()
refShouldBe ref expected =
    I.readIORef ref >>= (`shouldBe` expected)

throwsTimeoutThread :: IO () -> Expectation
throwsTimeoutThread t = t `shouldThrow` (const True :: TimeoutThread -> Bool)

deriving instance Eq Manager
deriving instance Show Manager

-- copied from time-manager-0.3.0 to check it actually is broken
oldResume :: Handle -> IO ()
oldResume h | isEmptyHandle h = return ()
oldResume Handle{..} = do
    key <- EV.registerTimeout handleTimerManager handleTimeout handleAction
    I.writeIORef handleState $ Active key

----------------------------------------------------------------

data Busy

instance WatchdogFor Busy where
    data ContextFor Busy = Busy
    decide Nothing _ = return $ W.setTimeout 200_000
    decide (Just _) _ = return W.ignore

data Probed

instance WatchdogFor Probed where
    data ContextFor Probed = Probed (IO ())
    decide _ (Probed probe) = return $ setTimeoutProbing 200_000 probe

-- | Watching a task for a second, with a timeout of 0.2 seconds whose
--   probe a peer answers, or not: whether it timed out, and how many
--   probes were sent.
probing :: Bool -> IO (Maybe (), Int)
probing answers = do
    probes <- newIORef (0 :: Int)
    pinged <- newTVarIO False
    let probe = do
            atomicModifyIORef' probes $ \n -> (n + 1, ())
            atomically $ writeTVar pinged True
    wd <- newWatchdog $ Probed probe
    when answers $ void $ forkIO $ forever' $ do
        atomically $ readTVar pinged >>= STM.check >> writeTVar pinged False
        update id wd
    r <- withWatchdog wd (return ()) $
        Timeout.timeout 1_000_000 $ atomically $ timedOutSTM wd
    (,) r <$> readIORef probes

-- 'shouldBe' on 'Right', as 'SomeException' has no 'Eq'.
shouldBeRight :: (Eq a, Show a) => Either E.SomeException a -> a -> Expectation
shouldBeRight (Right x) y = x `shouldBe` y
shouldBeRight (Left e) _ = expectationFailure $ show e

-- That the thread ended with an exception which satisfies 'p'.
shouldHaveBeenStoppedBy
    :: (E.Exception e, Show a) => Either E.SomeException a -> (e -> Bool) -> Expectation
shouldHaveBeenStoppedBy (Left se) p | Just e <- E.fromException se, p e = return ()
shouldHaveBeenStoppedBy r _ = expectationFailure $ "not stopped as expected: " ++ show r

isStopped :: ManagedThreadStopped -> Bool
isStopped ManagedThreadStopped = True

forever' :: IO () -> IO ()
forever' io = io >> forever' io
