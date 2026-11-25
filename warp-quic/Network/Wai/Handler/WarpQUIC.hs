{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | WAI handler for HTTP/3 based on QUIC.
module Network.Wai.Handler.WarpQUIC (
    QUICSettings,
    runQUIC,
    runQUICSocket,
    runQUICSockets,
) where

import Control.Concurrent.STM
import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Network.HQ.Server as HQ
import qualified Network.HTTP3.Server as H3
import Network.QUIC hiding (retry)
import Network.QUIC.Server as Q
import qualified Control.Exception as E
import Network.Socket (Socket, close)
import Network.TLS (cipherID)
import Network.Wai
import Network.Wai.Handler.Warp hiding (run)
import Network.Wai.Handler.Warp.Internal hiding (Connection)
import qualified System.ThreadManager as T

-- | QUIC server settings.
type QUICSettings = ServerConfig

runQUICSocket :: QUICSettings -> Settings -> Socket -> Application -> IO ()
runQUICSocket quicsettings settings sock app = runQUICSockets quicsettings settings [sock] app

-- | The sockets are closed when the server has stopped, as
--   'Network.Wai.Handler.Warp.runSettingsSocket' closes the one it is given:
--   by then the peers have been told the server is going and the ports are a
--   successor's to take.
runQUICSockets :: QUICSettings -> Settings -> [Socket] -> Application -> IO ()
runQUICSockets quicsettings settings ss app =
    ( do
        drn <- newDraining
        drainingBy settings drn $ withII settings $ \ii ->
            Q.runWithSockets ss (stoppableBy settings drn quicsettings) $
                quicApp settings drn app ii
    )
        `E.finally` mapM_ close ss

-- | Running warp with HTTP/3 on QUIC.
runQUIC :: QUICSettings -> Settings -> Application -> IO ()
runQUIC quicsettings settings app = do
    drn <- newDraining
    drainingBy settings drn $ withII settings $ \ii ->
        Q.run (stoppableBy settings drn quicsettings) $ quicApp settings drn app ii

-- | Whether the server is stopping, and how many HTTP/3 connections are
--   still answering what they have taken.
data Draining = Draining
    { drainingVar :: TVar Bool
    , activeVar :: TVar Int
    , stopVar :: TVar (Maybe (IO ()))
    -- ^ What stops the server, once a stop is asked for.
    }

newDraining :: IO Draining
newDraining = Draining <$> newTVarIO False <*> newTVarIO 0 <*> newTVarIO Nothing

-- | Running the server with a thread which stops it once a stop is asked
--   for and the HTTP/3 connections are gone, or the graceful timeout has
--   passed.  The thread ends with the server, by itself.
drainingBy :: Settings -> Draining -> IO a -> IO a
drainingBy settings drn server = do
    mgr <- T.newThreadManager
    let ended = T.waitStoppingSTM mgr
        drain = do
            mstop <- atomically $ (Just <$> (readTVar (stopVar drn) >>= maybe retry return))
                `orElse` (Nothing <$ ended)
            case mstop of
                Nothing -> return ()
                Just stopServer -> do
                    late <- case settingsGracefulShutdownTimeout settings of
                        Nothing -> newTVarIO False
                        Just sec -> registerDelay $ toMicros sec
                    -- A server ended some other way has nothing left to stop.
                    gone <-
                        atomically $
                            (False <$ (readTVar (activeVar drn) >>= check . (== 0)))
                                `orElse` (False <$ (readTVar late >>= check))
                                `orElse` (True <$ ended)
                    unless gone stopServer
    T.stopGracefullyAfter mgr 1000000 (T.forkManaged mgr "WarpQUIC draining" drain >> server) $
        \_ -> return ()

-- | Seconds in microseconds, kept from overflowing on 32 bits.
toMicros :: Int -> Int
toMicros sec
    | sec <= 0 = 0
    | sec >= maxBound `div` 1000000 = maxBound
    | otherwise = sec * 1000000

-- | Handing the action that stops the QUIC server to whoever installs
--   shutdown handlers for this warp.
--
-- The two hooks are the same hook: each is handed the action that stops its
-- server, once, as the server starts, and keeping it is what lets a caller
-- stop a server that has no connection to stop it through.  So an
-- 'Application' served over TCP and over QUIC is stopped the same way on
-- both, by a caller that need not know which it is holding.
--
-- A caller that installs nothing is left as it was: the QUIC server is
-- stopped by whatever its sockets are, being closed.
--
-- Stopping first tells every HTTP/3 connection to go away: GOAWAY, and the
-- requests it has taken are answered.  The server is stopped once they are
-- done, or once 'settingsGracefulShutdownTimeout' has passed, and closes
-- what is left.  The wait is in a thread of its own ('drainingBy'), so that
-- the caller, which may be stopping other servers too, is not held up.
stoppableBy :: Settings -> Draining -> QUICSettings -> QUICSettings
#if MIN_VERSION_quic(0,3,15)
stoppableBy settings drn quicsettings =
    quicsettings
        { Q.scInstallShutdownHandler = settingsInstallShutdownHandler settings . drainThen
        , Q.scCloseReason = (h3NoError, "server is closing")
#if MIN_VERSION_quic(0,4,0)
        , -- The draining is done here, so a stop closes what is left at once.
          Q.scShutdownGrace = 0
#endif
        }
  where
    -- The draining thread takes it from here.
    drainThen stopServer = atomically $ do
        writeTVar (drainingVar drn) True
        writeTVar (stopVar drn) $ Just stopServer

-- | H3_NO_ERROR (RFC 9114 Sec 8.1): the connection is being closed and
--   nothing went wrong.  What a stopping server tells its peers, and said in
--   the application protocol because the transport's own NO_ERROR is what a
--   connection whose application has finished normally says.
h3NoError :: ApplicationProtocolError
h3NoError = ApplicationProtocolError 0x100
#else
-- quic before 0.3.15 has no hook to install this on, and no way to stop a
-- server from out here at all.
stoppableBy _ _ quicsettings = quicsettings
#endif

quicApp
    :: Settings
    -> Draining
    -> Application
    -> InternalInfo
    -> Connection
    -> IO ()
-- Counted from its start, so that a stop does not take one still setting up
-- for gone and close it without GOAWAY.
quicApp settings drn app ii conn = E.bracket_ (counting 1) (counting (-1)) $ do
    info <- getConnectionInfo conn
    mccc <- clientCertificateChain conn
    let addr = remoteSockAddr info
        malpn = alpn info
        transport =
            QUIC
                { quicNegotiatedProtocol = malpn
                , quicChiperID = cipherID $ cipher info
                , quicClientCertificate = mccc
                }
        pread = pReadMaker ii
#if !MIN_VERSION_http3(0,1,0)
        conf = H3.Config H3.defaultHooks pread $ timeoutManager ii
#elif MIN_VERSION_http3(0,2,0)
        -- http3 0.2 takes no time manager: quic's idle timeout supervises.
        conf = H3.defaultConfig{H3.confPositionReadMaker = pread}
#else
        conf =
            H3.defaultConfig
                { H3.confPositionReadMaker = pread
                , H3.confTimeoutManager = timeoutManager ii
                }
#endif
        server label = http2server label settings ii transport addr app
    case malpn of
        Nothing -> return ()
        Just appProto
            | "h3" `BS.isPrefixOf` appProto ->
                runH3 conn conf $ server "Warp HTTP/3"
            -- HTTP/0.9 has no GOAWAY: not waited for, and closed when the
            -- server stops.
            | otherwise ->
                E.bracket_ (counting (-1)) (counting 1) $ HQ.run conn conf $ server "Warp HQ"
  where
    counting n = atomically $ modifyTVar' (activeVar drn) (+ n)
#if MIN_VERSION_http3(0,2,0)
    -- GOAWAY once the server is stopping, then the requests taken are
    -- answered and the connection ends.
    runH3 c f s = H3.runGracefully c f s $ readTVar (drainingVar drn) >>= check
#elif MIN_VERSION_http3(0,1,10)
    runH3 = H3.runWith $ readTVar (drainingVar drn) >>= check
#else
    runH3 = H3.run
#endif
