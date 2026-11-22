{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module ServerStateSpec where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (void)
import Network.Wai.Handler.Warp (getServerState)
import Network.Wai.Handler.Warp.Counter (Counter, forkConnection, threadManager)
import Network.Wai.Handler.Warp.Settings (
    ServerState (..),
    currentOpenConnections,
    currentShuttingDownState,
    defaultSettings,
    makeServerState,
    newServerState,
 )
import Network.Wai.Handler.Warp.ShuttingDown (writeShuttingDown)
import System.ThreadManager (stopAfter)
import System.Timeout (timeout)
import Test.Hspec

main :: IO ()
main = hspec spec

-- | One more connection on the counter, through a fork which makes no
--   thread: the place is kept and never taken, which is all these tests
--   ask of the counter.
countOneMore :: Counter -> IO ()
countOneMore counter = forkConnection counter (\_ -> return ()) (\_ -> return ()) (return ())

spec :: Spec
spec = do
    describe "ServerState" $ do
        it "has the correct initialization" $ do
            ss <- newServerState
            currentOpenConnections ss `shouldReturn` 0
            currentShuttingDownState ss `shouldReturn` False
    describe "makeServerState" $ do
        it "has the same state in settings" $ do
            (outerSS, set) <- makeServerState defaultSettings
            case getServerState set of
                Nothing -> expectationFailure "'makeServerState' should set the 'ServerState'"
                Just innerSS -> do
                    let bothCount i = do
                            a <- currentOpenConnections outerSS
                            b <- currentOpenConnections innerSS
                            (a, b) `shouldBe` (i, i)
                    countOneMore $ serverConnectionCounter outerSS
                    bothCount 1
                    countOneMore $ serverConnectionCounter innerSS
                    bothCount 2
                    let bothDown bool = do
                            a <- currentShuttingDownState outerSS
                            b <- currentShuttingDownState innerSS
                            (a, b) `shouldBe` (bool, bool)
                    writeShuttingDown (serverShuttingDown outerSS) True
                    bothDown True
                    writeShuttingDown (serverShuttingDown innerSS) False
                    bothDown False
        it "is idempotent" $ do
            let incAndCheck ss i = do
                    countOneMore $ serverConnectionCounter ss
                    currentOpenConnections ss `shouldReturn` i
            (ss1, set1) <- makeServerState defaultSettings
            incAndCheck ss1 1
            (ss2, _set2) <- makeServerState set1
            incAndCheck ss2 2
            incAndCheck ss1 3
    describe "forkConnection" $ do
        it "abandons a connection whose thread the stopped manager refuses" $ do
            ss <- newServerState
            let counter = serverConnectionCounter ss
            stopAfter (threadManager counter) (return ()) $ \_ -> return ()
            served <- newEmptyMVar
            abandoned <- newEmptyMVar
            forkConnection
                counter
                (\body -> void $ forkIO $ body id)
                (\_ -> putMVar served ())
                (putMVar abandoned ())
            timeout 1_000_000 (takeMVar abandoned) `shouldReturn` Just ()
            timeout 100_000 (takeMVar served) `shouldReturn` Nothing
