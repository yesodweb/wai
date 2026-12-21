{-# LANGUAGE OverloadedStrings #-}

module WithApplicationSpec where

import Control.Exception
import qualified Data.ByteString as BS
import Network.HTTP.Types
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai
import System.Environment
import System.Process
import Test.Hspec

import Network.Wai.Handler.Warp (defaultSettings, setOnException)
import Network.Wai.Handler.Warp.WithApplication

-- All these tests assume the "curl" process can be called directly.
spec :: Spec
spec = do
    runIO $ do
        unsetEnv "http_proxy"
        unsetEnv "https_proxy"
    describe "\"curl\" dependency" $
        let msg =
                "All \"WithApplication\" tests assume the \"curl\" process can be called directly."
            underline = replicate (length msg) '^'
         in it (msg ++ "\n    " ++ underline) True
    describe "withApplication" $ do
        it "runs a wai Application while executing the given action" $ do
            let mkApp = return $ \_request respond -> respond $ responseLBS ok200 [] "foo"
            withApplication mkApp $ \port -> do
                output <- readProcess "curl" ["-s", "localhost:" ++ show port] ""
                output `shouldBe` "foo"

        it "does not propagate exceptions from the server to the executing thread" $ do
            let mkApp = return $ \_request _respond -> throwIO $ ErrorCall "foo"
            withApplicationSettings silentSettings mkApp $ \port -> do
                output <- readProcess "curl" ["-s", "localhost:" ++ show port] ""
                output `shouldContain` "Something went wrong"

    describe "testWithApplication" $ do
        it "propagates exceptions from the server to the executing thread" $ do
            let mkApp = return $ \_request _respond -> throwIO $ ErrorCall "foo"
            -- Not curl: with WinIO, readProcess interrupted by the exception
            -- can stay blocked after curl has exited.
            testWithApplicationSettings silentSettings mkApp httpGet
                `shouldThrow` (errorCall "foo")
  where
    httpGet port = bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
        connect sock $
            SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1))
        sendAll sock "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
        let loop acc = do
                bs <- recv sock 4096
                if BS.null bs then return (BS.concat (reverse acc)) else loop (bs : acc)
        loop []
    -- So that we don't muddy the test result screen.
    -- (normally, 'defaultSettings' use 'defaultOnException', sending to 'stderr')
    silentSettings = setOnException (\_ _ -> pure ()) defaultSettings
