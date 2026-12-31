{-# LANGUAGE CPP #-}

module Control.AutoUpdateSpec (spec) where

import Control.AutoUpdate
import Control.Concurrent
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (when)
import Data.IORef
import Test.Hspec

-- import Control.Monad (replicateM_, forM_)
-- import Test.Hspec.QuickCheck

spec :: Spec
spec = describe "mkAutoUpdate" $ do
    it "does not return an expired value while it is being refreshed" $ do
        count <- newIORef (0 :: Int)
        refreshing <- newEmptyMVar
        finish <- newEmptyMVar
        getValue <-
            mkAutoUpdate
                defaultUpdateSettings
                    { updateFreq = 100000
                    , updateAction = do
                        n <- atomicModifyIORef' count $ \i -> (i + 1, i + 1)
                        when (n == 2) $ putMVar refreshing () >> takeMVar finish
                        return n
                    }
        getValue `shouldReturn` 1
        threadDelay 300000
        _ <- forkIO $ () <$ getValue
        takeMVar refreshing
        result <- newEmptyMVar
        _ <- forkIO $ getValue >>= putMVar result
        threadDelay 50000
        putMVar finish ()
        takeMVar result >>= (`shouldSatisfy` (>= 2))

#ifndef mingw32_HOST_OS
    it "keeps refreshing after the action throws" $ do
        count <- newIORef (0 :: Int)
        getValue <-
            mkAutoUpdate
                defaultUpdateSettings
                    { updateFreq = 100000
                    , updateAction = do
                        n <- atomicModifyIORef' count $ \i -> (i + 1, i + 1)
                        when (n == 2) $ throwIO $ ErrorCall "refresh failed"
                        return n
                    }
        getValue `shouldReturn` 1
        threadDelay 300000
        _ <- (getValue >>= print) `shouldThrow` errorCall "refresh failed"
        threadDelay 300000
        getValue >>= (`shouldSatisfy` (>= 3))
#endif

-- do
--   prop "incrementer" $ \st' -> do
--       let st = abs st' `mod` 10000
--       ref <- newIORef 0
--       next <- mkAutoUpdate defaultUpdateSettings
--           { updateAction = atomicModifyIORef ref $ \i ->
--               let i' = succ i in i' `seq` (i', i')
--           , updateSpawnThreshold = st
--           , updateFreq = 10000
--           }

--       forM_ [1..st + 1] $ \i -> do
--           j <- next
--           j `shouldBe` i

--       replicateM_ 50 $ do
--           i <- next
--           i `shouldBe` st + 2

--       threadDelay 60000
--       last1 <- readIORef ref
--       threadDelay 20000
--       last2 <- readIORef ref
--       last2 `shouldBe` last1
