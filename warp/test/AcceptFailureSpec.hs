{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module AcceptFailureSpec (spec) where

import Control.Concurrent
import Control.Exception
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Foreign.C.Error (
    Errno (..),
    eNETDOWN,
    eNFILE,
    eOPNOTSUPP,
    errnoToIOError,
 )
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import HTTP (responseBody, sendGET)
import Network.HTTP.Types (status200)
import Network.Socket
import Network.Wai (Application, responseLBS)
import Network.Wai.Handler.Warp
import Network.Wai.Handler.Warp.Internal (
    makeServerState,
    runSettingsConnectionMaker,
    socketConnection,
 )
import System.Timeout (timeout)
import Test.Hspec

-- Did this come out of accept() failing with this errno?
--
-- Worth checking rather than taking any exception: a test that accepts
-- whatever it is given would still pass if the accept loop started throwing
-- something else entirely.
failedWith :: Errno -> SomeException -> Bool
failedWith (Errno wanted) e = case fromException e of
    Just ioe -> ioe_errno ioe == Just wanted
    Nothing -> False

-- Run a server on an ephemeral port and report how runSettingsSocket ended.
runServerUntil
    :: (Socket -> IO () -> IO ())
    -> IO (Either SomeException ())
runServerUntil end = do
    shutdownSlot <- newEmptyMVar
    let settings =
            setOnException (\_ _ -> return ()) $
                setInstallShutdownHandler (putMVar shutdownSlot) defaultSettings
    bracket openListenSocket close $ \sock -> do
        outcome <- newEmptyMVar
        _ <- forkIO $ do
            r <- try (runSettingsSocket settings sock application)
            putMVar outcome r
        closeListenSocket <- takeMVar shutdownSlot
        threadDelay 200_000
        end sock closeListenSocket
        takeMVar outcome

-- Runs a server whose connections come from an accept action given by the
-- caller, following the documentation of 'setAccept', so that a test can
-- make accept() fail with any errno.  Returns how the server ended.
runAcceptUntil
    :: (Socket -> IO (Socket, SockAddr))
    -> (Socket -> IO ())
    -> IO (Either SomeException ())
runAcceptUntil accept' end = do
    (_, settings) <- makeServerState $ setOnException (\_ _ -> return ()) defaultSettings
    let getConnMaker sock = do
            (s, sa) <- accept' sock
            return (\cc -> socketConnection settings cc s, sa)
    bracket openListenSocket close $ \sock -> do
        outcome <- newEmptyMVar
        _ <- forkIO $ do
            r <- try (runSettingsConnectionMaker settings (getConnMaker sock) application)
            putMVar outcome r
        threadDelay 200_000
        end sock
        takeMVar outcome

application :: Application
application _ respond = respond (responseLBS status200 [] "ok")

openListenSocket :: IO Socket
openListenSocket = do
    sock <- socket AF_INET Stream defaultProtocol
    setSocketOption sock ReuseAddr 1
    bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
    listen sock 5
    return sock

spec :: Spec
spec = do
    describe "a socket which is not listening" $
        it "is refused where network can tell" $
            if not (isSupportedSocketOption AcceptConn)
                then pendingWith "network cannot tell a listening socket here"
                else bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
                    bind sock $ SockAddrInet 0 $ tupleToHostAddress (127, 0, 0, 1)
                    r <- timeout 5_000_000 $ try $ runSettingsSocket defaultSettings sock application
                    case r of
                        Just (Left e) -> ioe_type e `shouldBe` IllegalOperation
                        Just (Right ()) -> expectationFailure "the server returned normally"
                        Nothing -> expectationFailure "the server was not refused within 5 seconds"

    describe "a listener that goes away" $ do
        it "ends the accept loop without an exception when the socket is closed on purpose" $ do
            r <- runServerUntil $ \_ closeListenSocket -> closeListenSocket
            case r of
                Right () -> return ()
                Left e -> expectationFailure $ "graceful shutdown threw: " <> show e

        -- The old way to stop a server, and still how some of them do it:
        -- mighttpd2 4.0.10 closes its listening sockets rather than running
        -- what 'setInstallShutdownHandler' hands it.  Waiting on a closed
        -- descriptor means the same thing as being told to stop.
        it "ends the accept loop without an exception when the caller closes the socket itself" $ do
            r <- runServerUntil $ \sock _ -> close sock
            case r of
                Right () -> return ()
                Left e -> expectationFailure $ "closing the listener threw: " <> show e

        -- Without this, accept() failing leaves the caller with a plain (),
        -- which is exactly what a graceful shutdown returns. A server that can
        -- no longer accept is then indistinguishable from one that was asked
        -- to stop, so whatever supervises it never learns that it is dead.
        it "rethrows when accept fails for a reason nobody asked for" $ do
            let failingAccept _ = ioError (errnoToIOError "accept" eNFILE Nothing Nothing)
            r <- runAcceptUntil failingAccept $ \_ -> return ()
            case r of
                Left e
                    | failedWith eNFILE e -> return ()
                    | otherwise ->
                        expectationFailure $ "expected the ENFILE from accept(), got: " <> show e
                Right () ->
                    expectationFailure $
                        unwords
                            [ "the server returned normally after accept() failed,"
                            , "so a lost listener looks just like a clean shutdown"
                            ]

        -- Not a reason to stop: the socket is fine and the connection that
        -- failed is already off the queue, so serving continues.
        it "keeps accepting when one queued connection fails" $ do
            failuresLeft <- newIORef (3 :: Int)
            let flakyAccept sock = do
                    left <- atomicModifyIORef' failuresLeft $ \n -> (max 0 (n - 1), n)
                    if left > 0
                        then ioError (errnoToIOError "accept" eNETDOWN Nothing Nothing)
                        else accept sock
            served <- newIORef Nothing
            -- Well before the 30 seconds of the watchdog: the keep-alive
            -- connection left open has to see the shutdown.
            r <- timeout 5_000_000 $ runAcceptUntil flakyAccept $ \sock -> do
                port <- socketPort sock
                body <-
                    try $
                        responseBody
                            <$> sendGET ("http://127.0.0.1:" ++ show port ++ "/")
                writeIORef served (Just (body :: Either SomeException BL.ByteString))
                -- Ends the server, which has no shutdown handler.
                close sock
            outcome <- readIORef served
            case outcome of
                Just (Right body) -> body `shouldBe` "ok"
                Just (Left e) ->
                    expectationFailure $
                        unwords
                            [ "the server stopped accepting after a queued connection failed,"
                            , "so the next request went unanswered:"
                            , show e
                            ]
                Nothing -> expectationFailure "the request was never made"
            case r of
                Just (Right ()) -> return ()
                Just (Left e) -> expectationFailure $ "graceful shutdown threw: " <> show e
                Nothing -> expectationFailure "the keep-alive connection held the shutdown up"

        -- eOPNOTSUPP is a queued-connection error in accept(2) and also what a
        -- listening socket that is not SOCK_STREAM answers. The two are
        -- indistinguishable here, and retrying the second spins forever, so it
        -- is thrown rather than retried.
        it "rethrows rather than spinning when the socket cannot accept" $ do
            let unsupportedAccept _ =
                    ioError (errnoToIOError "accept" eOPNOTSUPP Nothing Nothing)
            r <- timeout 5_000_000 $ runAcceptUntil unsupportedAccept $ \_ -> return ()
            case r of
                Nothing -> expectationFailure "the accept loop spun instead of giving up"
                Just (Left e)
                    | failedWith eOPNOTSUPP e -> return ()
                    | otherwise ->
                        expectationFailure $ "expected the EOPNOTSUPP from accept(), got: " <> show e
                Just (Right ()) ->
                    expectationFailure
                        "the server returned normally on a socket that cannot accept"
