{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Network.Wai.Handler.Warp.HTTP2 (
    http2,
    http2server,
) where

import Control.Concurrent.STM (
    atomically,
    check,
    newTMVarIO,
    orElse,
    putTMVar,
    readTVarIO,
    takeTMVar,
    writeTVar,
 )
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import Data.IORef (readIORef)
import qualified Data.IORef as I
import GHC.Conc.Sync (labelThread, myThreadId)
import qualified Network.HTTP2.Frame as H2
import qualified Network.HTTP2.Server as H2
import Network.Socket (SockAddr)
import Network.Socket.BufferPool
import Network.Wai
import Network.Wai.Internal (ResponseReceived (..))
import qualified System.TimeManager as T

import Network.Wai.Handler.Warp.HTTP2.File
import Network.Wai.Handler.Warp.HTTP2.PushPromise
import Network.Wai.Handler.Warp.HTTP2.Request
import Network.Wai.Handler.Warp.HTTP2.Response
import Network.Wai.Handler.Warp.Imports
import qualified Network.Wai.Handler.Warp.Settings as S
import Network.Wai.Handler.Warp.Types
import Network.Wai.Handler.Warp.Watchdog (handOver)

-- Early Hints wiring needs both the http-semantics 'auxSendInformational' field
-- (0.4.1) and the http2 sender support that actually emits it (5.4.2).
#define HAS_EARLY_HINTS_SUPPORT (MIN_VERSION_http_semantics(0,4,1) && MIN_VERSION_http2(5,4,2))

#if HAS_EARLY_HINTS_SUPPORT
import qualified Network.HTTP.Types as H
#endif

----------------------------------------------------------------

-- | Serve an HTTP/2 connection. Match TLS fields on their constructor so the
-- version check stays total as transports are added; QUIC uses the separate
-- HTTP/3 entry point and establishes TLS 1.3 in that transport.
http2
    :: S.Settings
    -> InternalInfo
    -> Connection
    -> ConnContext
    -> Transport
    -> Application
    -> SockAddr
    -> T.Handle
    -> ByteString
    -> IO ()
http2 settings ii conn cc transport app peersa _th bs = do
    rawRecvN <- makeRecvN bs $ connRecv conn
    writeBuffer <- readIORef $ connWriteBuffer conn
    -- Held during a send: the sender thread and a GOAWAY from the receiver
    -- thread may send at the same time, and each send must give up on the
    -- 'STM' action of the send.
    sendLock <- newTMVarIO ()
    -- This thread becomes the sender in http2 library.
    --
    -- Warp has read the preface and has nothing more to say about this
    -- connection: what it is doing from here, and what counts as too
    -- long, are the http2 library's to decide. So warp's watchdog (see
    -- 'Run.fork') is handed over just below, rather than shared, and
    -- http2 supervises what follows. Time managers are not used.
    let recvN = wrappedRecvN rawRecvN
        sendBS = connSendAll conn
        -- The http2 library says what to give up on through
        -- 'connSendGiveUp', which the sends of the connection read.
        sendBSWith frame giveUp = do
            gotLock <- atomically $ (True <$ takeTMVar sendLock) `orElse` (False <$ giveUp)
            if not gotLock
                then return $ Left ()
                else (`E.finally` atomically (putTMVar sendLock ())) $ do
                    -- Replaces 'connSendGiveUp' for this send only, and
                    -- restores the old value for later sends (a TLS alert,
                    -- for example).
                    let var = connSendGiveUp cc
                    old <- readTVarIO var
                    atomically $ writeTVar var giveUp
                    ((Right <$> sendBS frame) `E.catch` \T.TimeoutThread -> return (Left ()))
                        `E.finally` atomically (writeTVar var old)
        -- The http2 library also sets the 'STM' action of a read through
        -- 'connRecvGiveUp', so that the receiver thread stops without an
        -- interruption.  A short read means giving up if the action has
        -- fired, and otherwise the end of input, returned as the empty
        -- string: the bytes of a short read would be taken for a whole
        -- frame header.
        recvNWith n giveUp = do
            atomically $ writeTVar (connRecvGiveUp cc) giveUp
            r <- recvN n
            if BS.length r == n
                then return $ Right r
                else do
                    gaveUp <- atomically $ (True <$ giveUp) `orElse` return False
                    return $ if gaveUp then Left () else Right BS.empty
        conf =
            H2.defaultConfig
                { H2.confWriteBuffer = bufBuffer writeBuffer
                , H2.confBufferSize = bufSize writeBuffer
                , H2.confSendAll = sendBS
                , H2.confSendAllWith = Just sendBSWith
                , H2.confReadN = recvN
                , H2.confReadNWith = Just recvNWith
                , H2.confPositionReadMaker = pReadMaker ii
                , H2.confMySockAddr = connMySockAddr conn
                , H2.confPeerSockAddr = peersa
                , -- How long warp would have given it, for the library to
                  -- supervise the connection with from here.
                  H2.confTimeout = S.secondsToMicros $ S.settingsTimeout settings
                }
    ok <- checkTLS
    setConnHTTP2 conn True
    when ok $ do
        -- The connection is the http2 library's from here.
        handOver $ connWatchdog cc
        -- From here, the http2 library drains the connection with GOAWAY
        -- when the server shuts down.
        atomically $ writeTVar (connHandedOver cc) True
        runH2 settings conf $
            http2server "Warp HTTP/2" settings ii transport peersa app
  where
    -- A GOAWAY ends the connection, so there is nothing left to serve
    -- on it.
    checkTLS = case transport of
        TCP -> return True -- direct
        TLS{tlsMajorVersion = major, tlsMinorVersion = minor}
            | major == 3 && minor >= 3 -> return True
            | otherwise -> do
                goaway conn H2.InadequateSecurity "Weak TLS"
                return False
        -- QUIC establishes TLS 1.3 itself and calls http2server through HTTP/3.
        QUIC{} -> return True

-- | Once the server is shutting down, the client is told so with GOAWAY
-- and the streams it has opened are served before the connection ends.
runH2 :: S.Settings -> H2.Config -> H2.Server -> IO ()
runH2 settings conf server = case S.settingsServerState settings of
    Just ss ->
        H2.runGracefully H2.defaultServerConfig conf server $
            check =<< S.currentShuttingDownStateSTM ss
    Nothing -> H2.run H2.defaultServerConfig conf server

-- | Converting WAI application to the server type of http2 library.
--
-- @since 3.3.11
http2server
    :: String
    -> S.Settings
    -> InternalInfo
    -> Transport
    -> SockAddr
    -> Application
    -> H2.Server
http2server label settings ii transport addr app h2req0 aux0 response = do
    tid <- myThreadId
    labelThread tid (label ++ " http2server " ++ show addr)
    req0 <- toWAIRequest h2req0
#if HAS_EARLY_HINTS_SUPPORT
    let req = req0{requestSendEarlyHints = H2.auxSendInformational aux0 (H.mkStatus 103 "Early Hints")}
#else
    let req = req0
#endif
    ref <- I.newIORef Nothing
    eResponseReceived <- E.try $ app req $ \rsp -> do
        (h2rsp, st, hasBody) <- fromResponse settings ii req rsp
        pps <- if hasBody then fromPushPromises ii req else return []
        I.writeIORef ref $ Just (h2rsp, pps, st)
        _ <- response h2rsp pps
        return ResponseReceived
    msent <- I.readIORef ref
    let logSent (h2rsp, pps, st) = do
            let msiz = fromIntegral <$> H2.responseBodySize h2rsp
            logResponse req st msiz
            mapM_ (logPushPromise req) pps
    case eResponseReceived of
        Right ResponseReceived -> case msent of
            Just sent -> logSent sent
            -- Reachable only through Network.Wai.Internal: the
            -- application said it had answered without answering.
            Nothing -> E.throwIO $ userError "no response from the application"
        Left e
            | isAsyncException e -> E.throwIO e
            | otherwise -> do
                S.settingsOnException settings (Just req) e
                case msent of
                    -- The response has gone out, so this exception
                    -- cannot replace it, which is what istatus keeps
                    -- HTTP/1 from doing.
                    Just sent -> logSent sent
                    Nothing -> do
                        let ersp = S.settingsOnExceptionResponse settings e
                        (h2rsp, _, _) <- fromResponse settings ii req ersp
                        _ <- response h2rsp []
                        logSent (h2rsp, [], responseStatus ersp)
    return ()
  where
    toWAIRequest h2req = toRequest ii settings addr hdr bdylen bdy th transport
      where
        !hdr = H2.requestHeaders h2req
        !bdy = H2.getRequestBodyChunk h2req
        !bdylen = H2.requestBodySize h2req
        -- The http2 library supervises the connection, not each request.
        !th = T.emptyHandle

    logResponse = S.settingsLogger settings

    logPushPromise req pp = logger req path siz
      where
        !logger = S.settingsServerPushLogger settings
        !path = H2.promiseRequestPath pp
        !siz = case H2.responseBodySize $ H2.promiseResponse pp of
            Nothing -> 0
            Just s -> fromIntegral s

-- | The http2 library tells the watchdog of every frame which arrives.
wrappedRecvN :: (BufSize -> IO ByteString) -> (BufSize -> IO ByteString)
wrappedRecvN readN bufsize = E.handle handler $ readN bufsize
  where
    handler :: E.SomeException -> IO ByteString
    handler = throughAsync (return "")

-- connClose must not be called here since Run:fork calls it
--
-- The SETTINGS frame is this server's half of the connection preface,
-- which RFC 9113 has it send before anything else, GOAWAY included.
goaway :: Connection -> H2.ErrorCode -> ByteString -> IO ()
goaway Connection{..} etype debugmsg = connSendAll $ preface <> bytestream
  where
    einfo = H2.encodeInfo id 0
    preface = H2.encodeFrame einfo $ H2.SettingsFrame []
    frame = H2.GoAwayFrame 0 etype debugmsg
    bytestream = H2.encodeFrame einfo frame
