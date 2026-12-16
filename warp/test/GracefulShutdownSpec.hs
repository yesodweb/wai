{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module GracefulShutdownSpec (spec) where

import Control.Concurrent
import Control.Concurrent.Async
import qualified Control.Exception as E
import Control.Exception (bracket)
import Control.Monad (void)
import qualified Data.ByteString as S
import Data.IORef
import Data.Maybe (isJust)
import Network.HTTP.Client
import Network.HTTP.Types (ok200, status200)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai (responseLBS)
import Network.Wai.Handler.Warp
import System.ThreadManager (KilledByThreadManager (..))
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "graceful shutdown" $ do
    it "kills what it is still serving when it is killed itself (#1126)" $ do
        -- Warp forks a thread per connection, and nothing in the runtime
        -- makes those the children of the thread running the server.  An
        -- asynchronous exception to that thread used to leave them running.
        servingNow <- newEmptyMVar
        killed <- newEmptyMVar
        let app _ respond =
                ( do
                    putMVar servingNow ()
                    threadDelay 10_000_000
                    respond $ responseLBS status200 [] ""
                )
                    `E.catch` \e -> putMVar killed e >> E.throwIO e
        bracket openFreePort (close . snd) $ \(testPort, sock) -> do
            server <- forkIO $ runSettingsSocket defaultSettings sock app
            client <- openConnection testPort
            sendAll client "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
            -- The application is in the middle of the request.
            timeout 2_000_000 (takeMVar servingNow) `shouldReturn` Just ()
            killThread server
            timeout 2_000_000 (byManager <$> takeMVar killed) `shouldReturn` Just True
            close client

    it "kills what it is still serving once the grace has passed" $ do
        killed <- newEmptyMVar
        stopWhileServing (setOnException (\_ _ -> pure ())) (putMVar killed)
        timeout 1_000_000 (byManager <$> takeMVar killed) `shouldReturn` Just True

    -- The kill is reported once, as the end of the connection, not as the
    -- exception of a request which failed and was closed.
    it "does not report its kill as the request's exception" $ do
        reported <- newIORef []
        let record mreq e = atomicModifyIORef' reported $ \es -> ((isJust mreq, byManager e) : es, ())
        stopWhileServing (setOnException record) (\_ -> pure ())
        readIORef reported `shouldReturn` [(False, True)]

    it "waits for a connection accepted just before it stopped accepting" $ do
        -- The window is between accepting a connection and the thread
        -- serving it being scheduled. Delaying the thread makes it wide
        -- enough to test; in a running server it is however long the RTS
        -- takes to get to the new thread.
        accepted <- newEmptyMVar
        stopSlot <- newEmptyMVar
        closed <- newIORef (0 :: Int)

        let slowFork :: ((forall a. IO a -> IO a) -> IO ()) -> IO ()
            slowFork act = do
                -- A connection has been accepted.  Said here, where the
                -- accept loop still is, rather than in the thread below,
                -- which is the one being kept from running.
                void $ tryPutMVar accepted ()
                void $ forkIOWithUnmask $ \unmask -> do
                    threadDelay 200_000
                    act unmask

            settings =
                setFork slowFork $
                    setInstallShutdownHandler (putMVar stopSlot) $
                        setOnClose (\_ -> atomicModifyIORef' closed $ \n -> (n + 1, ())) $
                            setGracefulShutdownTimeout (Just 5) $
                                setOnException (\_ _ -> pure ()) defaultSettings

            app _ respond = respond $ responseLBS status200 [("Content-Length", "0")] ""

        bracket openFreePort (close . snd) $ \(testPort, sock) -> do
            -- Connect before the server exists. openFreePort has already put
            -- the socket in listen state, so this lands in its accept queue
            -- in the kernel and stays there: closing the client end sends a
            -- FIN but does not take it off the queue, and accept() still
            -- hands it over. Queueing it up front is what makes the accept
            -- loop's first accept() return immediately, rather than racing a
            -- client connecting alongside it, which on a loaded machine it
            -- can lose.
            bracket (openConnection testPort) close $ \_ -> pure ()

            withAsync (runSettingsSocket settings sock app) $ \server -> do
                stopAccepting <- takeMVar stopSlot
                -- The connection is accepted and the thread serving it is
                -- still parked, which is the window this is about.
                takeMVar accepted
                stopAccepting
                timeout 30_000_000 (wait server)
                    >>= maybe (expectationFailure "Timeout waiting for server shutdown") pure
                -- Returning is what lets the process exit, so a connection
                -- still open here is one the client never hears back on.
                connectionsClosed <- readIORef closed
                connectionsClosed `shouldBe` 1

    it "kills a connection forked but not yet scheduled (#1126)" $ do
        -- The thread records itself, so between the accept loop reserving a
        -- place for the thread and the thread being scheduled there is
        -- nothing to kill.  A 'settingsFork' which does not schedule the
        -- thread immediately, such as the one the reporter of #1126 uses,
        -- makes the window wide.
        servingNow <- newEmptyMVar
        forked <- newEmptyMVar
        let app _ respond = do
                putMVar servingNow ()
                threadDelay 10_000_000
                respond $ responseLBS status200 [] ""
            set =
                setFork
                    ( \io -> void $ forkIOWithUnmask $ \unmask -> do
                        -- Forked, with its place kept and not yet taken.
                        putMVar forked ()
                        threadDelay 300_000
                        io unmask
                    )
                    defaultSettings
        bracket openFreePort (close . snd) $ \(testPort, sock) -> do
            server <- forkIO $ runSettingsSocket set sock app
            client <- openConnection testPort
            sendAll client "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
            timeout 2_000_000 (takeMVar forked) `shouldReturn` Just ()
            killThread server
            timeout 2_000_000 (takeMVar servingNow) `shouldReturn` Nothing
            close client

    it "ends a request cut short by the shutdown with no report and no 400" $ do
        stopSlot <- newEmptyMVar
        thrown <- newIORef []
        let settings =
                setInstallShutdownHandler (putMVar stopSlot) $
                    recordingShown thrown defaultSettings
            app _ respond = respond $ responseLBS status200 [] ""
        bracket openFreePort (close . snd) $ \(testPort, sock) ->
            withAsync (runSettingsSocket settings sock app) $ \server -> do
                stopAccepting <- takeMVar stopSlot
                client <- openConnection testPort
                -- Part of the headers: the server reads the part and waits
                -- for the rest.
                sendAll client "GET / HTTP/1.1\r\nHost: loc"
                threadDelay 200_000
                stopAccepting
                timeout 5_000_000 (recvAll client) `shouldReturn` Just ""
                timeout 5_000_000 (wait server) `shouldReturn` Just ()
                readIORef thrown `shouldReturn` []
                close client

    describe "ends the rest of a body cut short by the shutdown with no report" $ do
        let header = "POST / HTTP/1.1\r\nHost: localhost\r\n"
        it "with a content length" $
            bodyCutShort id $ header <> "Content-Length: 100\r\n\r\n0123456789"
        it "chunked" $
            bodyCutShort id $ header <> "Transfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n"
        it "with no limit to what is flushed" $
            bodyCutShort (setMaximumBodyFlush Nothing) $
                header <> "Content-Length: 100\r\n\r\n0123456789"

    it "serves the request in flight, then closes keep-alive connections and exits" $ do
        shutdownSignal <- newEmptyMVar
        allowResponse <- newEmptyMVar
        receivedRequests <- newQSemN 0
        allowSecondRequest <- newEmptyMVar

        let installShutdownHandler closeListenSocket =
                void . forkIO $ do
                    readMVar shutdownSignal
                    closeListenSocket

            settings =
                setInstallShutdownHandler installShutdownHandler defaultSettings

            app _ respond = do
                -- signal 1 received request
                signalQSemN receivedRequests 1
                -- block until signaled
                readMVar allowResponse
                respond $ responseLBS status200 [("Content-Length", "0")] ""

            client sendRequest = do
                -- first request should return OK
                response <- sendRequest
                responseStatus response `shouldBe` ok200
                lookup "Connection" (responseHeaders response) `shouldBe` Just "close"
                -- wait with the second request
                void $ readMVar allowSecondRequest
                -- second request should end with connection refused
                sendRequest `shouldThrow` connectionRefused

        bracket openFreePort (close . snd) $ \(testPort, sock) ->
            withAsync (runSettingsSocket settings sock app) $ \server -> do
                manager <- newManager defaultManagerSettings
                request <- parseRequest ("http://127.0.0.1:" ++ show testPort)
                withAsync
                    -- start all clients
                    ( replicateConcurrently_ numClients $
                        client (httpNoBody request manager)
                    )
                    $ \clients -> do
                        -- wait for all clients to send requests
                        waitQSemN receivedRequests numClients
                        -- shutdown the server before serving requests
                        putMVar shutdownSignal ()
                        -- wait a little - otherwise some requests might not get
                        -- Connection: close response header
                        threadDelay 100_000
                        -- let requests be handled
                        putMVar allowResponse ()
                        -- server should exit
                        timeout 5_000_000 (wait server)
                            >>= maybe (expectationFailure "Timeout waiting for server shutdown") pure
                        -- let clients proceed with the second request
                        putMVar allowSecondRequest ()
                        -- wait for all clients and propagate any exceptions
                        wait clients
  where
    -- Serves one request, which the application holds for ten seconds,
    -- and stops the server, with a grace of one second, while the request
    -- is being served.  The application is told what it is killed with.
    stopWhileServing :: (Settings -> Settings) -> (E.SomeException -> IO ()) -> IO ()
    stopWhileServing modify onKilled = do
        servingNow <- newEmptyMVar
        stopSlot <- newEmptyMVar
        let settings =
                modify $
                    setInstallShutdownHandler (putMVar stopSlot) $
                        setGracefulShutdownTimeout (Just 1) defaultSettings
            app _ respond =
                ( do
                    putMVar servingNow ()
                    threadDelay 10_000_000
                    respond $ responseLBS status200 [] ""
                )
                    `E.catch` \e -> onKilled e >> E.throwIO e
        bracket openFreePort (close . snd) $ \(testPort, sock) ->
            withAsync (runSettingsSocket settings sock app) $ \server -> do
                stopAccepting <- takeMVar stopSlot
                client <- openConnection testPort
                sendAll client "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
                timeout 2_000_000 (takeMVar servingNow) `shouldReturn` Just ()
                stopAccepting
                timeout 5_000_000 (wait server) `shouldReturn` Just ()
                close client
    openConnection testPort = do
        client <- socket AF_INET Stream defaultProtocol
        connect client $
            SockAddrInet (fromIntegral testPort) (tupleToHostAddress (127, 0, 0, 1))
        pure client
    -- Settings which record the 'show' of each exception reported.
    recordingShown thrown =
        setOnException $ \_ e -> atomicModifyIORef' thrown $ \es -> (show e : es, ())
    -- The application answers without reading the body.  warp then reads
    -- the body to the end to keep the connection alive, until the
    -- shutdown.
    bodyCutShort modify request = do
        stopSlot <- newEmptyMVar
        thrown <- newIORef []
        let settings =
                modify $
                    setInstallShutdownHandler (putMVar stopSlot) $
                        recordingShown thrown defaultSettings
            app _ respond = respond $ responseLBS status200 [("Content-Length", "2")] "ok"
        bracket openFreePort (close . snd) $ \(testPort, sock) ->
            withAsync (runSettingsSocket settings sock app) $ \server -> do
                stopAccepting <- takeMVar stopSlot
                client <- openConnection testPort
                sendAll client request
                timeout 5_000_000 (recvUntilBody client "") >>= (`shouldSatisfy` maybe False (S.isSuffixOf "\r\n\r\nok"))
                -- The server waits for the rest of the body.
                threadDelay 200_000
                stopAccepting
                timeout 5_000_000 (recvAll client) `shouldReturn` Just ""
                timeout 5_000_000 (wait server) `shouldReturn` Just ()
                readIORef thrown `shouldReturn` []
                close client
    recvUntilBody s acc
        | "\r\n\r\nok" `S.isSuffixOf` acc = return acc
        | otherwise = do
            bs <- recv s 4096
            if S.null bs then return acc else recvUntilBody s (acc <> bs)
    recvAll s = do
        bs <- recv s 4096
        if S.null bs then return bs else (bs <>) <$> recvAll s
    -- set number of clients to the number of keep-alive connections
    numClients = managerConnCount defaultManagerSettings
    connectionRefused = \case
        (HttpExceptionRequest _ (ConnectionFailure _)) -> True
        _ -> False
-- | Whether the exception is the one the thread manager kills a thread with.
byManager :: E.SomeException -> Bool
byManager e = case E.fromException e of
    Just (KilledByThreadManager _) -> True
    Nothing -> False
