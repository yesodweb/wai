{-# LANGUAGE CPP #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

-- | HTTP over TLS support for Warp via the TLS package.
--
--   If HTTP\/2 is negotiated by ALPN, HTTP\/2 over TLS is used.
--   Otherwise HTTP\/1.1 over TLS is used.
--
--   Support for SSL is now obsoleted.
module Network.Wai.Handler.WarpTLS (
    -- * Runner
    runTLS,
    runTLSSocket,

    -- * Settings
    TLSSettings,
    defaultTlsSettings,

    -- * Smart constructors

    -- ** From files
    tlsSettings,
    tlsSettingsChain,

    -- ** From memory
    tlsSettingsMemory,
    tlsSettingsChainMemory,

    -- ** From references
    tlsSettingsRef,
    tlsSettingsChainRef,
    CertSettings,

    -- ** Dynamically retrieved
    tlsSettingsSni,

    -- * Accessors
    tlsCredentials,
    tlsLogging,
    tlsAllowedVersions,
    tlsCiphers,
    tlsWantClientCert,
    tlsServerHooks,
    tlsServerDHEParams,
    tlsSessionManagerConfig,
    tlsSessionManager,
    tlsEarlyDataSize,
    onInsecure,
    OnInsecure (..),

    -- * Exception
    WarpTLSException (..),

    -- * Low-level
    attachConn
) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Exception (
    Exception,
    IOException,
    SomeException (..),
    bracket,
    finally,
    fromException,
    handle,
    handleJust,
    onException,
    throwIO,
    try,
 )
import qualified Control.Exception as E
import Control.Monad (guard, void)
#if !MIN_VERSION_warp(3,5,0)
import Data.Bits (shiftR)
#endif
import qualified Data.ByteString as S
import qualified Data.ByteString.Lazy as L
import qualified Data.IORef as I
import Data.Streaming.Network (bindPortTCP)
import GHC.IO.Exception (IOErrorType (..))
import Network.Socket (
    SockAddr,
    Socket,
    close,
    getSocketName,
#if MIN_VERSION_network(3,1,1)
    gracefulClose,
#endif
    unsafeClose,
    withSocketsDo,
 )
#if MIN_VERSION_warp(3,4,21)
import Network.Socket (unsafeGracefulClose)
#endif
#if !MIN_VERSION_warp(3,5,0) || !MIN_VERSION_tls(2,6,4)
import Network.Socket.BufferPool
#endif
import Network.Socket.ByteString (recvWith, sendAllWith)
#if !MIN_VERSION_warp(3,5,0)
import Network.Socket.ByteString (sendAll)
#endif
import qualified Network.TLS as TLS
import qualified Network.TLS.SessionManager as SM
import Network.Wai (Application)
import Network.Wai.Handler.Warp
import Network.Wai.Handler.Warp.Internal
import Network.Wai.Handler.WarpTLS.Internal
import System.IO.Error (ioeGetErrorType, isEOFError)
#if !MIN_VERSION_warp(3,5,0) || !MIN_VERSION_tls(2,6,4)
import System.Timeout (timeout)
#endif

----------------------------------------------------------------

-- | A smart constructor for 'TLSSettings' based on 'defaultTlsSettings'.
tlsSettings
    :: FilePath
    -- ^ Certificate file
    -> FilePath
    -- ^ Key file
    -> TLSSettings
tlsSettings cert key =
    defaultTlsSettings
        { certSettings = CertFromFile cert [] key
        }

-- | A smart constructor for 'TLSSettings' that allows specifying
-- chain certificates based on 'defaultTlsSettings'.
--
-- Since 3.0.3
tlsSettingsChain
    :: FilePath
    -- ^ Certificate file
    -> [FilePath]
    -- ^ Chain certificate files
    -> FilePath
    -- ^ Key file
    -> TLSSettings
tlsSettingsChain cert chainCerts key =
    defaultTlsSettings
        { certSettings = CertFromFile cert chainCerts key
        }

-- | A smart constructor for 'TLSSettings', but uses in-memory representations
-- of the certificate and key based on 'defaultTlsSettings'.
--
-- Since 3.0.1
tlsSettingsMemory
    :: S.ByteString
    -- ^ Certificate bytes
    -> S.ByteString
    -- ^ Key bytes
    -> TLSSettings
tlsSettingsMemory cert key =
    defaultTlsSettings
        { certSettings = CertFromMemory cert [] key
        }

-- | A smart constructor for 'TLSSettings', but uses in-memory representations
-- of the certificate and key based on 'defaultTlsSettings'.
--
-- Since 3.0.3
tlsSettingsChainMemory
    :: S.ByteString
    -- ^ Certificate bytes
    -> [S.ByteString]
    -- ^ Chain certificate bytes
    -> S.ByteString
    -- ^ Key bytes
    -> TLSSettings
tlsSettingsChainMemory cert chainCerts key =
    defaultTlsSettings
        { certSettings = CertFromMemory cert chainCerts key
        }

-- | Smart constructor for TLS settings that obtains its credentials during
-- Server Name Indication. Can be used to return different credentials
-- depending on the hostname but also to retrieve dynamically updated
-- credentials from an IORef. Credentials can be loaded from PEM-encoded chain
-- and key files using 'TLS.credentialLoadX509'.
--
-- @since 3.4.13
tlsSettingsSni :: (Maybe TLS.HostName -> IO TLS.Credentials) -> TLSSettings
tlsSettingsSni onServerNameIndicationHook =
  defaultTlsSettings
    { tlsCredentials = Just (TLS.Credentials [])
    , tlsServerHooks = (tlsServerHooks defaultTlsSettings)
      { TLS.onServerNameIndication =  onServerNameIndicationHook
      }
    }

-- | A smart constructor for 'TLSSettings', but uses references to in-memory
-- representations of the certificate and key based on 'defaultTlsSettings'.
--
-- @since 3.3.0
tlsSettingsRef
    :: I.IORef S.ByteString
    -- ^ Reference to certificate bytes
    -> I.IORef S.ByteString
    -- ^ Reference to key bytes
    -> TLSSettings
tlsSettingsRef cert key =
    defaultTlsSettings
        { certSettings = CertFromRef cert [] key
        }

{-# DEPRECATED tlsSettingsRef "This function was added to allow Warp to serve new certificates without restarting, but it has always behaved the same as 'tlsSettingsMemory'. It will be removed in the next major release. To retain existing behavior, swich to 'tlsSettingsMemory'. To dynamically update credentials, see 'tlsSettingsSni'." #-}

-- | A smart constructor for 'TLSSettings', but uses references to in-memory
-- representations of the certificate and key based on 'defaultTlsSettings'.
--
-- @since 3.3.0
tlsSettingsChainRef
    :: I.IORef S.ByteString
    -- ^ Reference to certificate bytes
    -> [I.IORef S.ByteString]
    -- ^ Reference to chain certificate bytes
    -> I.IORef S.ByteString
    -- ^ Reference to key bytes
    -> TLSSettings
tlsSettingsChainRef cert chainCerts key =
    defaultTlsSettings
        { certSettings = CertFromRef cert chainCerts key
        }

{-# DEPRECATED tlsSettingsChainRef "This function was added to allow Warp to serve new certificates without restarting, but it has always behaved the same as 'tlsSettingsChainMemory'. It will be removed in the next major release. To retain existing behavior, swich to 'tlsSettingsChainMemory'. To dynamically update credentials, see 'tlsSettingsSni'." #-}

----------------------------------------------------------------

-- | Running 'Application' with 'TLSSettings' and 'Settings'.
runTLS :: TLSSettings -> Settings -> Application -> IO ()
runTLS tset set app =
    withSocketsDo $
        bracket
            (bindPortTCP (getPort set) (getHost set))
            unsafeClose
            ( \sock -> do
                setSocketCloseOnExec sock
                runTLSSocket tset set sock app
            )

----------------------------------------------------------------

loadCredentials :: TLSSettings -> IO TLS.Credentials
loadCredentials TLSSettings{tlsCredentials = Just creds} = return creds
loadCredentials TLSSettings{..} = case certSettings of
    CertFromFile cert chainFiles key -> do
        cred <- either error id <$> TLS.credentialLoadX509Chain cert chainFiles key
        return $ TLS.Credentials [cred]
    CertFromRef certRef chainCertsRef keyRef -> do
        cert <- I.readIORef certRef
        chainCerts <- mapM I.readIORef chainCertsRef
        key <- I.readIORef keyRef
        cred <-
            either error return $ TLS.credentialLoadX509ChainFromMemory cert chainCerts key
        return $ TLS.Credentials [cred]
    CertFromMemory certMemory chainCertsMemory keyMemory -> do
        cred <-
            either error return $
                TLS.credentialLoadX509ChainFromMemory certMemory chainCertsMemory keyMemory
        return $ TLS.Credentials [cred]

getSessionManager :: TLSSettings -> IO TLS.SessionManager
getSessionManager TLSSettings{tlsSessionManager = Just mgr} = return mgr
getSessionManager TLSSettings{..} = case tlsSessionManagerConfig of
    Nothing -> return TLS.noSessionManager
    Just config -> SM.newSessionManager config

-- | Running 'Application' with 'TLSSettings' and 'Settings' using
--   specified 'Socket', which has to be listening, like the 'Socket' of
--   'runSettingsSocket'.
runTLSSocket :: TLSSettings -> Settings -> Socket -> Application -> IO ()
runTLSSocket tlsset set sock app = do
#if MIN_VERSION_warp(3,4,18)
    -- The accept loop is stopped by being told, not by having this socket
    -- closed under it; the socket is closed once the loop has ended.  See
    -- 'Network.Wai.Handler.Warp.Internal.Listener'.
    listener <- makeListener set sock
#else
    settingsInstallShutdownHandler set (close sock)
#endif
    credentials <- loadCredentials tlsset
    mgr <- getSessionManager tlsset
#if MIN_VERSION_warp(3,4,18)
    runTLSSocket' tlsset set listener credentials mgr sock app
#else
    runTLSSocket' tlsset set credentials mgr sock app
#endif

runTLSSocket'
    :: TLSSettings
    -> Settings
#if MIN_VERSION_warp(3,4,18)
    -> Listener
#endif
    -> TLS.Credentials
    -> TLS.SessionManager
    -> Socket
    -> Application
    -> IO ()
#if MIN_VERSION_warp(3,4,18)
runTLSSocket' tlsset@TLSSettings{..} set listener credentials mgr sock app = do
    (_, newSettings) <- makeServerState set
    let get = getter tlsset newSettings listener sock params
    runSettingsConnectionMakerSecureWith newSettings listener get app
#elif MIN_VERSION_warp(3,4,13)
runTLSSocket' tlsset@TLSSettings{..} set credentials mgr sock app = do
    (_, newSettings) <- makeServerState set
    let get = getter tlsset newSettings sock params
    runSettingsConnectionMakerSecure newSettings get app
#else
runTLSSocket' tlsset@TLSSettings{..} set credentials mgr sock app = do
    let get = getter tlsset set sock params
    runSettingsConnectionMakerSecure set get app
#endif
  where
    params =
        TLS.defaultParamsServer
            { TLS.serverWantClientCert = tlsWantClientCert
            , TLS.serverCACertificates = []
            , TLS.serverDHEParams = tlsServerDHEParams
            , TLS.serverHooks = hooks
            , TLS.serverShared = shared
            , TLS.serverSupported = supported
#if MIN_VERSION_tls(1,5,0)
            , TLS.serverEarlyDataSize = fromIntegral tlsEarlyDataSize
#endif
            }
    -- Adding alpn to user's tlsServerHooks.
    hooks =
        tlsServerHooks
            { TLS.onALPNClientSuggest =
                TLS.onALPNClientSuggest tlsServerHooks
                    <|> (if settingsHTTP2Enabled set then Just alpn else Nothing)
            }
    shared =
        TLS.defaultShared
            { TLS.sharedCredentials = credentials
            , TLS.sharedSessionManager = mgr
            }
    supported =
        TLS.defaultSupported
            { TLS.supportedVersions = tlsAllowedVersions
            , TLS.supportedCiphers = tlsCiphers
            , TLS.supportedCompressions = [TLS.nullCompression]
            , TLS.supportedSecureRenegotiation = True
            , TLS.supportedClientInitiatedRenegotiation = False
            , TLS.supportedSession = True
            , TLS.supportedFallbackScsv = True
            , TLS.supportedHashSignatures = tlsSupportedHashSignatures
#if MIN_VERSION_tls(1,5,0)
            , TLS.supportedGroups = [TLS.X25519,TLS.P256,TLS.P384]
#endif
            }

alpn :: [S.ByteString] -> IO S.ByteString
alpn xs
    | "h2" `elem` xs = return "h2"
    | otherwise = return "http/1.1"

----------------------------------------------------------------

getter
    :: TLS.TLSParams params
    => TLSSettings
    -> Settings
#if MIN_VERSION_warp(3,4,18)
    -> Listener
#endif
    -> Socket
    -> params
#if MIN_VERSION_warp(3,5,0)
    -> IO (ConnMaker, SockAddr)
#else
    -> IO (IO (Connection, Transport), SockAddr)
#endif
#if MIN_VERSION_warp(3,4,18)
getter tlsset set listener _sock params = do
    macc <- acceptOrStop listener
    (s, sa) <- maybe (throwIO AcceptStopped) return macc
#if MIN_VERSION_warp(3,5,0)
    setSocketCloseOnExec s `onException` unsafeClose s
    -- Closed without a handshake if warp never makes the connection.
    return (ConnMaker (\cc -> mkConn tlsset set cc s params) (unsafeClose s), sa)
#else
    setSocketCloseOnExec s
    return (mkConn tlsset set s params, sa)
#endif
#else
getter tlsset set@Settings{settingsAccept = accept'} sock params = do
    (s, sa) <- accept' sock
    setSocketCloseOnExec s
    return (mkConn tlsset set s params, sa)
#endif

mkConn
    :: TLS.TLSParams params
    => TLSSettings
    -> Settings
#if MIN_VERSION_warp(3,5,0)
    -> ConnContext
#endif
    -> Socket
    -> params
    -> IO (Connection, Transport)
#if MIN_VERSION_warp(3,5,0)
-- Warp starts this connection's watchdog before it calls this, so the
-- handshake is supervised like the rest of the connection, and the first
-- read gives up by itself once the watchdog decides it timed out.
mkConn tlsset set cc s params = (`E.onException` unsafeClose s) $ do
    -- The socket is closed on any way out but a connection: Warp's
    -- bracket does not have it until this has returned.  A client that
    -- connected and sent nothing used to leave it open until GC.
    -- Like warp's reads, the first read gives up on the timeout or on the
    -- shutdown.  In the shutdown case, a client which connected and said
    -- nothing is not waited for.  Either way 'TimeoutThread' is thrown,
    -- which warp does not display by default.
    ebs <- recvFirstBS $ timedOutSTM (connWatchdog cc) <|> shuttingDown
    case ebs of
      Left () -> throwIO TimeoutThread
      Right bs -> switch bs
#else
mkConn tlsset set s params = do
    -- The first read is given up on when the deadline passes, rather than
    -- interrupted by 'timeout': an asynchronous exception does not reach a
    -- thread blocked in a socket call on Windows.
    expired <- registerDelay $ timeoutMicros set
    ebs <- recvFirstBS (check =<< readTVar expired)
    case ebs of
      Left () -> throwIO IncompleteHeaders
      Right bs -> switch bs
#endif
  where
#if MIN_VERSION_warp(3,5,0)
    shuttingDown = maybe retry (\ss -> currentShuttingDownStateSTM ss >>= check) $ getServerState set
#endif
    recvFirstBS giveUp =
        (recvWith s 4096 giveUp `E.catch` resetIsEOF)
            `onException` unsafeClose s
    -- What streaming-commons' safeRecv did for us: a connection reset is
    -- the end of the connection, not an error to report.
    resetIsEOF e
        | ioeGetErrorType e == ResourceVanished = return $ Right ""
        | otherwise = E.throwIO (e :: E.IOException)
    switch firstBS
        -- A probe which connects and closes: warp does not display this.
        | S.null firstBS = unsafeClose s >> throwIO ConnectionClosedByPeer
#if MIN_VERSION_warp(3,5,0)
        | S.head firstBS == 0x16 = httpOverTls tlsset set cc s firstBS params
        | otherwise = plainHTTP tlsset set cc s firstBS
#else
        | S.head firstBS == 0x16 = httpOverTls tlsset set s firstBS params
        | otherwise = plainHTTP tlsset set s firstBS
#endif

----------------------------------------------------------------

isAsyncException :: Exception e => e -> Bool
isAsyncException e =
    case E.fromException (E.toException e) of
        Just (E.SomeAsyncException _) -> True
        Nothing -> False

-- | A peer closing in the middle of the handshake is closing early, as
--   one closing before it is, rather than a TLS failure to display.
closedEarly :: IO a -> IO a
closedEarly = handleJust eof (\_ -> throwIO ConnectionClosedByPeer)
  where
    eof (TLS.HandshakeFailed TLS.Error_EOF) = Just ()
    eof _ = Nothing

throughAsync :: IO a -> SomeException -> IO a
throughAsync action (SomeException e)
  | isAsyncException e = E.throwIO e
  | otherwise          = action

httpOverTls
    :: TLS.TLSParams params
    => TLSSettings
    -> Settings
#if MIN_VERSION_warp(3,5,0)
    -> ConnContext
#endif
    -> Socket
    -> S.ByteString
    -> params
    -> IO (Connection, Transport)
#if MIN_VERSION_warp(3,5,0) && MIN_VERSION_tls(2,6,4)
-- tls gives up its handshake, receives, sends and close_notify on what
-- warp's own reads and writes give up on, taken as 'STM' actions.
httpOverTls TLSSettings{..} set cc s bs0 params =
    makeConn `onException` unsafeClose s
  where
    makeConn = do
        (ss, _) <- makeServerState set
        leftover <- I.newIORef bs0
        -- Whether ALPN chose HTTP/2, for how long a close waits for FIN.
        h2 <- I.newIORef False
        let withBackend =
                WithBackend
                    (backend h2 leftover)
                    (TLS.RecvWith $ recvNWith leftover)
                    (TLS.SendWith sendWith')
        ctx <- TLS.contextNew withBackend params
        TLS.contextHookSetLogging ctx tlsLogging
        -- Given up on by the watchdog or the shutdown: a quiet end, as a
        -- first read ended by them is.
        let shuttingDown = currentShuttingDownStateSTM ss >>= check
        closedEarly (TLS.handshakeWith ctx (timedOutSTM (connWatchdog cc) <|> shuttingDown))
            >>= either (\_ -> throwIO TimeoutThread) return
        TLS.getNegotiatedProtocol ctx >>= I.writeIORef h2 . (== Just "h2")
        mysa <- getSocketName s
        attachConnGivingUp ss cc mysa ctx
    backend h2 leftover =
        TLS.Backend
            { TLS.backendFlush = return ()
            , TLS.backendClose = do
                -- As a plain connection waits for a peer's FIN: by the
                -- protocol, and not at all for 0.
                isH2 <- I.readIORef h2
                let tm
                        | isH2 = settingsGracefulCloseTimeout2 set
                        | otherwise = settingsGracefulCloseTimeout1 set
                if tm <= 0
                    then closer s
                    else gracefulCloser s tm `E.catch` throughAsync (return ())
            , -- tls sends through this what a receive provokes (a KeyUpdate
              -- answer, an alert), with no give-up of its own.
              TLS.backendSend = \bs -> do
                giveUp <- readTVarIO $ connSendGiveUp cc
                sendWith' bs giveUp >>= either (\_ -> throwIO TimeoutThread) return
            , -- Unused while tls receives with 'TLS.RecvWith'; gives up as
              -- warp's reads do, and on the timeout.
              TLS.backendRecv = \n -> do
                giveUp <- readTVarIO $ connRecvGiveUp cc
                recvNWith leftover n (giveUp <|> timedOutSTM (connWatchdog cc))
                    >>= either (\_ -> throwIO RecvGivenUp) return
            }
    gracefulCloser
        | settingsUnsafeClose set = unsafeGracefulClose
        | otherwise = gracefulClose
    closer
        | settingsUnsafeClose set = unsafeClose
        | otherwise = close
    -- The bytes asked for, the first of them those warp read to tell TLS
    -- from plain HTTP.  What arrived before a give-up is answered, and a
    -- reset or EOF ends it short.
    recvNWith :: I.IORef S.ByteString -> Int -> STM g -> IO (Either g S.ByteString)
    recvNWith leftover n giveUp = do
        buf <- I.atomicModifyIORef' leftover $ \b -> let (h, t) = S.splitAt n b in (t, h)
        loop (S.length buf) [buf]
      where
        loop have acc
            | have >= n = done acc
            | otherwise = do
                r <- resetIsEOF $ recvWith s (n - have) giveUp
                case r of
                    Left g
                        | have == 0 -> return $ Left g
                        | otherwise -> done acc
                    Right bs
                        | S.null bs -> done acc
                        | otherwise -> loop (have + S.length bs) (bs : acc)
        done = return . Right . S.concat . reverse
    resetIsEOF =
        E.handleJust
            (\e -> if ioeGetErrorType e == ResourceVanished then Just () else Nothing)
            (\_ -> return $ Right S.empty)
    sendWith' :: S.ByteString -> STM g -> IO (Either g ())
    sendWith' bs giveUp =
        E.handleJust
            ( \e ->
                if ioeGetErrorType e == ResourceVanished
                    then Just ConnectionClosedByPeer
                    else Nothing
            )
            throwIO
            (sendAllWith s bs giveUp)

-- | A 'TLS.Backend' with a receive and a send which can be given up on.
data WithBackend = WithBackend TLS.Backend TLS.RecvWith TLS.SendWith

instance TLS.HasBackend WithBackend where
    initializeBackend _ = return ()
    getBackend (WithBackend b _ _) = b
    getBackendRecvWith (WithBackend _ r _) = Just r
    getBackendSendWith (WithBackend _ _ w) = Just w

-- | 'attachConn' whose receives, sends and close_notify give up as warp's
--   plain ones do: receives on 'watchedGiveUp', sends and close_notify on
--   'connSendGiveUp'.
attachConnGivingUp
    :: ServerState -> ConnContext -> SockAddr -> TLS.Context -> IO (Connection, Transport)
attachConnGivingUp ss cc mysa ctx = do
    h2 <- (== Just "h2") <$> TLS.getNegotiatedProtocol ctx
    isH2 <- I.newIORef h2
    writeBuffer <- createWriteBuffer 16384
    writeBufferRef <- I.newIORef writeBuffer
    tls <- getTLSinfo ctx
    return (conn writeBufferRef isH2, tls)
  where
    conn writeBufferRef isH2 =
        Connection
            { connSendMany = sendData . L.fromChunks
            , connSendAll = sendall
            , connSendFile = sendfile
            , connClose = close'
            , connRecv = recv
            , connRecvBuf = \_ _ -> return True -- obsoleted
            , connWriteBuffer = writeBufferRef
            , connHTTP2 = isH2
            , connMySockAddr = mysa
            }
      where
        sendall = sendData . L.fromChunks . return
        sendData lbs = afterCloseNotify $ do
            giveUp <- readTVarIO $ connSendGiveUp cc
            TLS.sendDataWith ctx lbs giveUp >>= either (\_ -> throwIO TimeoutThread) return
        -- tls answers the peer's close_notify with its own, so a send after
        -- it has nowhere to go: dropped, as the GOAWAY which ends an HTTP/2
        -- connection the peer has closed.
#if MIN_VERSION_tls(2,7,0)
        -- Only then: a context closed any other way is an error.
        afterCloseNotify = TLS.respectingGracefulClose ctx ()
#else
        afterCloseNotify = handle $ \e -> case E.fromException e of
            Just (TLS.PostHandshake TLS.Error_EOF) -> return ()
            _ -> throwIO (e :: SomeException)
#endif
        -- Given up on by the shutdown: the end of input to warp, while tls
        -- can still send close_notify.
        recv = handle onEOF $ do
            giveUp <- watchedGiveUp ss cc
            r <- TLS.recvDataWith ctx giveUp
            case r of
                Left ShuttingDown -> return S.empty
                Left TimedOut -> throwIO TimeoutThread
                Right bs -> return bs
          where
            onEOF e
                | Just (TLS.PostHandshake TLS.Error_EOF) <- E.fromException e = return S.empty
                | Just ioe <- fromException e, isEOFError ioe = return S.empty
                | otherwise = throwIO e
        sendfile fid offset len hook headers = do
            writeBuffer <- I.readIORef writeBufferRef
            readSendFile writeBuffer sendall fid offset len hook headers
        close' = void (tryIO sendBye) `finally` TLS.contextClose ctx
        -- warp bounds what 'connClose' sends through 'connSendGiveUp'.
        sendBye = do
            giveUp <- readTVarIO $ connSendGiveUp cc
            -- It's fine if the connection was closed by the other side before
            -- receiving close_notify, see RFC 5246 section 7.2.1.
            handleJust
                (\e -> guard (e == ConnectionClosedByPeer) >> return e)
                (const (return ()))
                (TLS.byeWith ctx $ giveUp <|> timedOutSTM (connWatchdog cc))
#else
#if MIN_VERSION_warp(3,5,0)
httpOverTls TLSSettings{..} set cc s bs0 params =
#else
httpOverTls TLSSettings{..} set s bs0 params =
#endif
    makeConn `onException` unsafeClose s
  where
    makeConn = do
        -- A full TLS record fits in one fresh buffer, so 'recvN' does
        -- not have to join pieces: a 5-byte header and at most
        -- 16 KiB + 2048 bytes of ciphertext in TLS 1.2 (RFC 5246),
        -- 16 KiB + 256 in TLS 1.3 (RFC 8446).
        pool <- newBufferPool 2048 (16384 + 2048 + 5)
#if MIN_VERSION_warp(3,5,0)
        (ss, _) <- makeServerState set
        let recv = makeWatchedRecv s pool ss cc
#elif MIN_VERSION_warp(3,4,13)
        appsInProgress <- newTVarIO 0
        (ss, _) <- makeServerState set
        let recv = makeGracefulRecv s pool ss appsInProgress
#else
        let recv = receive s pool
#endif
#if MIN_VERSION_warp(3,5,0)
        let send = sendAllGivingUp s
#else
        let send = sendAll' s
#endif
        rawRecvN <- makeRecvN bs0 recv
        let recvN = wrappedRecvN rawRecvN
        -- Whether ALPN chose HTTP/2, for how long a close waits for FIN.
        h2 <- I.newIORef False
#if MIN_VERSION_warp(3,5,0) && MIN_VERSION_tls(2,6,0)
        ctx <- TLS.contextNew (GivingUpBackend (backend h2 send recvN) (recvNWith recvN)) params
#else
        ctx <- TLS.contextNew (backend h2 send recvN) params
#endif
        TLS.contextHookSetLogging ctx tlsLogging
#if MIN_VERSION_warp(3,5,0)
        -- No timeout here: warp's watchdog is already watching this
        -- connection, and a read that has to give up does so by itself.
        do
#else
        mconn <- timeout (timeoutMicros set) $ do
#endif
#if MIN_VERSION_warp(3,5,0)
            -- tls reports a handshake ended by the shutdown as a failed
            -- handshake.  Throw 'TimeoutThread' instead, like the first read
            -- above, so that warp does not display it by default.
            closedEarly $ TLS.handshake ctx `E.catch` \e -> do
                down <- atomically $ currentShuttingDownStateSTM ss
                if down then throwIO TimeoutThread else throwIO (e :: TLS.TLSException)
#else
            closedEarly $ TLS.handshake ctx
#endif
            TLS.getNegotiatedProtocol ctx >>= I.writeIORef h2 . (== Just "h2")
            mysa <- getSocketName s
#if MIN_VERSION_warp(3,5,0)
            -- The backend gives up by itself, so close_notify needs no bound.
            attachConnWith Nothing mysa ctx
#elif MIN_VERSION_warp(3,4,13)
            attachConnWith (Just byeTimeout) mysa ctx appsInProgress
#else
            attachConnWith (Just byeTimeout) mysa ctx
#endif
#if !MIN_VERSION_warp(3,5,0)
        case mconn of
          Nothing -> throwIO IncompleteHeaders
          Just conn -> return conn
#endif
    wrappedRecvN recvN n = recvN n `E.catch` \e ->
#if MIN_VERSION_warp(3,5,0)
        -- A receive given up on reaches tls as an exception, not as the
        -- peer's EOF, so that close_notify can still be sent.
        case E.fromException e of
            Just RecvGivenUp -> throwIO e
            Nothing -> throughAsync (return "") e
#else
        throughAsync (return "") e
#endif
#if !MIN_VERSION_warp(3,5,0)
    -- A peer which does not read is why a timed-out connection is
    -- closed, so close_notify is given a quarter of the timeout, at most
    -- a second, rather than waiting for that peer for ever.
    byeTimeout
        | settingsTimeout set <= 0 = 1_000_000
        | otherwise = min 1_000_000 $ timeoutMicros set `shiftR` 2
#endif
    gracefulCloser
#if MIN_VERSION_warp(3,4,21)
        | settingsUnsafeClose set = unsafeGracefulClose
#endif
        | otherwise = gracefulClose
    closer
#if MIN_VERSION_warp(3,4,21)
        | settingsUnsafeClose set = unsafeClose
#endif
        | otherwise = close
    backend h2 send recvN =
        TLS.Backend
            { TLS.backendFlush = return ()
#if MIN_VERSION_network(3,1,1)
            , TLS.backendClose = do
                -- Waits for a peer's FIN like a plain connection: for the
                -- graceful close timeout of HTTP/1 or HTTP/2, and not at all
                -- for 0.
                isH2 <- I.readIORef h2
                let tm
                        | isH2 = settingsGracefulCloseTimeout2 set
                        | otherwise = settingsGracefulCloseTimeout1 set
                if tm <= 0
                    then closer s
                    else gracefulCloser s tm `E.catch` throughAsync (return ())
#else
            , TLS.backendClose = close s
#endif
            , TLS.backendSend = send
            , TLS.backendRecv = recvN
            }
#if MIN_VERSION_warp(3,5,0) && MIN_VERSION_tls(2,6,0)
    -- A receive which 'bye' gives up on too, through what warp's recv
    -- gives up on: answered then with bye's own give-up.
    recvNWith recvN = TLS.RecvWith $ \n stop -> do
        given <- newTVarIO Nothing
        let var = connRecvGiveUp cc
        -- Only this receive's give-up: one the http2 library left may
        -- have fired already, and bye's read would give up immediately.
        old <- readTVarIO var
        -- A timed-out connection gives up here too, rather than throwing
        -- TimeoutThread past bye, which would then send no close_notify.
        atomically $ writeTVar var $
            (stop >>= writeTVar given . Just) <|> timedOutSTM (connWatchdog cc)
        r <- E.try (recvN n) `E.finally` atomically (writeTVar var old)
        -- Given up on by the shutdown or the timeout: tls 2.6.3 takes a
        -- non-IO exception as a give-up too; an older one, only bye's own.
#if MIN_VERSION_tls(2,6,3)
        let gaveUpItself = throwIO RecvGivenUp
#else
        let gaveUpItself = Left <$> atomically stop
#endif
        case r of
            Right bs -> return $ Right bs
            -- Given up on by bye: bye's own give-up is what it is told.
            Left RecvGivenUp -> readTVarIO given >>= maybe gaveUpItself (return . Left)
#endif
#if MIN_VERSION_warp(3,5,0)
    -- Giving up on what warp says through 'connSendGiveUp', as its own
    -- sends do, rather than waiting for the last resort, which does not
    -- reach a send on Windows.
    sendAllGivingUp sock bs = do
        giveUp <- readTVarIO $ connSendGiveUp cc
        vanished (sendAllWith sock bs giveUp)
            >>= either (\_ -> throwIO TimeoutThread) return
#else
    -- A plain send is a foreign call no asynchronous exception
    -- reaches on Windows; this one waits in STM, so the timeout can.
    sendAll' sock bs = vanished $ void (sendAllWith sock bs (retry :: STM ()))
#endif
    vanished =
        E.handleJust
            ( \e ->
                if ioeGetErrorType e == ResourceVanished
                    then Just ConnectionClosedByPeer
                    else Nothing
            )
            throwIO

#endif
#if !MIN_VERSION_warp(3,5,0)
-- | 'settingsTimeout' in microseconds, clamped not to overflow.
timeoutMicros :: Settings -> Int
timeoutMicros set = min (maxBound `div` 1_000_000) (settingsTimeout set) * 1_000_000
#endif

#if MIN_VERSION_warp(3,5,0) && MIN_VERSION_tls(2,6,0) && !MIN_VERSION_tls(2,6,4)
-- | A 'TLS.Backend' whose receive can also be given up on.
data GivingUpBackend = GivingUpBackend TLS.Backend TLS.RecvWith

instance TLS.HasBackend GivingUpBackend where
    initializeBackend _ = return ()
    getBackend (GivingUpBackend b _) = b
    getBackendRecvWith (GivingUpBackend _ r) = Just r

#endif
-- | Get "Connection" and "Transport" for a TLS connection that is already did the handshake.
--   close_notify is given a second.  warp cannot give up on this
--   context's receives and sends: with warp 3.5.0 and later, its backend
--   may end them by throwing 'RecvGivenUp', and warp kills the
--   connection's thread otherwise.
--
-- @since 3.4.7
attachConn
    :: SockAddr
    -> TLS.Context
#if MIN_VERSION_warp(3,4,13) && !MIN_VERSION_warp(3,5,0)
    -> TVar Int
#endif
    -- Since Warp 3.5.0, it keeps what it needs for a connection beside the
    -- 'Connection', so there is nothing of warp's to hand in here any more.
    -> IO (Connection, Transport)
attachConn = attachConnWith (Just 1_000_000)

-- | 'attachConn' giving close_notify the microseconds given, or no
--   bound when the backend gives up by itself.
attachConnWith
    :: Maybe Int
    -> SockAddr
    -> TLS.Context
#if MIN_VERSION_warp(3,4,13) && !MIN_VERSION_warp(3,5,0)
    -> TVar Int
#endif
    -> IO (Connection, Transport)
#if MIN_VERSION_warp(3,4,13) && !MIN_VERSION_warp(3,5,0)
attachConnWith byeTimeout mysa ctx appsInProgress = do
#else
attachConnWith byeTimeout mysa ctx = do
#endif
    h2 <- (== Just "h2") <$> TLS.getNegotiatedProtocol ctx
    isH2 <- I.newIORef h2
    writeBuffer <- createWriteBuffer 16384
    writeBufferRef <- I.newIORef writeBuffer
    -- Creating a cache for leftover input data.
    tls <- getTLSinfo ctx
    return (conn writeBufferRef isH2, tls)
  where
    conn writeBufferRef isH2 =
        Connection
            { connSendMany = afterCloseNotify . TLS.sendData ctx . L.fromChunks
            , connSendAll = sendall
            , connSendFile = sendfile
            , connClose = close'
            , connRecv = recv
            , connRecvBuf = \_ _ -> return True -- obsoleted
            , connWriteBuffer = writeBufferRef
            , connHTTP2 = isH2
            , connMySockAddr = mysa
#if MIN_VERSION_warp(3,4,13) && !MIN_VERSION_warp(3,5,0)
            , connAppsInProgress = appsInProgress
#endif
            }
      where
        sendall = afterCloseNotify . TLS.sendData ctx . L.fromChunks . return
        -- tls answers the peer's close_notify with its own, so a send after
        -- it has nowhere to go: dropped, as the GOAWAY which ends an HTTP/2
        -- connection the peer has closed.
#if MIN_VERSION_tls(2,7,0)
        -- Only then: a context closed any other way is an error.
        afterCloseNotify = TLS.respectingGracefulClose ctx ()
#else
        afterCloseNotify = handle $ \e -> case E.fromException e of
            Just (TLS.PostHandshake TLS.Error_EOF) -> return ()
            _ -> throwIO (e :: SomeException)
#endif
        recv = handle onEOF $ TLS.recvData ctx
          where
            onEOF e
#if MIN_VERSION_warp(3,5,0)
                -- Given up on: the end of input to warp, while tls, which
                -- did not take it for EOF, can still send close_notify.
                | Just RecvGivenUp <- E.fromException e = return S.empty
#endif
#if MIN_VERSION_tls(1,8,0)
                | Just (TLS.PostHandshake TLS.Error_EOF) <- E.fromException e = return S.empty
#else
                | Just TLS.Error_EOF <- fromException e = return S.empty
#endif
                | Just ioe <- fromException e, isEOFError ioe = return S.empty
                | otherwise = throwIO e
        sendfile fid offset len hook headers = do
            writeBuffer <- I.readIORef writeBufferRef
            readSendFile
-- readSendFile takes the WriteBuffer itself from 3.5.0, not from 3.4.18:
-- the Listener work went out as 3.4.18 and this did not.
#if MIN_VERSION_warp(3,5,0)
                writeBuffer
#else
                (bufBuffer writeBuffer)
                (bufSize writeBuffer)
#endif
                sendall
                fid
                offset
                len
                hook
                headers

        close' =
            void (tryIO sendBye)
                `finally` TLS.contextClose ctx

        sendBye = case byeTimeout of
            Nothing -> closedByPeer $ TLS.bye ctx
#if MIN_VERSION_warp(3,5,0) && MIN_VERSION_tls(2,6,4)
            Just us -> do
                late <- registerDelay us
                closedByPeer $ TLS.byeWith ctx (readTVar late >>= check)
#else
            Just us -> void $ timeout us $ closedByPeer $ TLS.bye ctx
#endif
        -- It's fine if the connection was closed by the other side before
        -- receiving close_notify, see RFC 5246 section 7.2.1.
        closedByPeer =
            handleJust
                (\e -> guard (e == ConnectionClosedByPeer) >> return e)
                (const (return ()))

getTLSinfo :: TLS.Context -> IO Transport
getTLSinfo ctx = do
    proto <- TLS.getNegotiatedProtocol ctx
    minfo <- TLS.contextGetInformation ctx
    case minfo of
        Nothing -> return TCP
        Just info -> do
            let (major, minor) = case TLS.infoVersion info of
                    TLS.SSL2 -> (2, 0)
                    TLS.SSL3 -> (3, 0)
                    TLS.TLS10 -> (3, 1)
                    TLS.TLS11 -> (3, 2)
                    TLS.TLS12 -> (3, 3)
                    _ -> (3,4)
            clientCert <- TLS.getClientCertificateChain ctx
            return
                TLS
                    { tlsMajorVersion = major
                    , tlsMinorVersion = minor
                    , tlsNegotiatedProtocol = proto
                    , tlsChiperID = TLS.cipherID $ TLS.infoCipher info
                    , tlsClientCertificate = clientCert
                    }

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

----------------------------------------------------------------

plainHTTP
    :: TLSSettings
    -> Settings
#if MIN_VERSION_warp(3,5,0)
    -> ConnContext
#endif
    -> Socket
    -> S.ByteString
    -> IO (Connection, Transport)
#if MIN_VERSION_warp(3,5,0)
plainHTTP TLSSettings{..} set cc s bs0 = case onInsecure of
    AllowInsecure -> do
        conn' <- socketConnection set cc s
#else
plainHTTP TLSSettings{..} set s bs0 = case onInsecure of
    AllowInsecure -> do
        conn' <- socketConnection set s
#endif
        cachedRef <- I.newIORef bs0
        let conn'' =
                conn'
                    { connRecv = recvPlain cachedRef (connRecv conn')
                    }
        return (conn'', TCP)
    DenyInsecure lbs -> do
        -- Listening port 443 but TLS records do not arrive.
        -- We want to let the browser know that TLS is required.
        -- So, we use 426.
        --     http://tools.ietf.org/html/rfc2817#section-4.2
        --     https://tools.ietf.org/html/rfc7231#section-6.5.15
        -- FIXME: should we distinguish HTTP/1.1 and HTTP/2?
        --        In the case of HTTP/2, should we send
        --        GOAWAY + INADEQUATE_SECURITY?
        -- FIXME: Content-Length:
        -- FIXME: TLS/<version>
#if MIN_VERSION_warp(3,5,0)
        -- Gives up like warp's sends.
        giveUp <- readTVarIO $ connSendGiveUp cc
        let send bs = sendAllWith s bs giveUp >>= either (\_ -> throwIO TimeoutThread) return
#else
        let send = sendAll s
#endif
        send
            "HTTP/1.1 426 Upgrade Required\
            \\r\nUpgrade: TLS/1.0, HTTP/1.1\
            \\r\nConnection: Upgrade\
            \\r\nContent-Type: text/plain\r\n\r\n"
        mapM_ send $ L.toChunks lbs
        unsafeClose s
        throwIO InsecureConnectionDenied

----------------------------------------------------------------

-- | Modify the given receive function to first check the given @IORef@ for a
-- chunk of data. If present, takes the chunk of data from the @IORef@ and
-- empties out the @IORef@. Otherwise, calls the supplied receive function.
recvPlain :: I.IORef S.ByteString -> IO S.ByteString -> IO S.ByteString
recvPlain ref fallback = do
    bs <- I.readIORef ref
    if S.null bs
        then fallback
        else do
            I.writeIORef ref S.empty
            return bs

----------------------------------------------------------------

data WarpTLSException
    = InsecureConnectionDenied
    | -- | No longer thrown: warp's 'ConnectionClosedByPeer' is thrown
      -- instead.
      ClientClosedConnectionPrematurely
    deriving (Show)
{-# DEPRECATED ClientClosedConnectionPrematurely "No longer thrown: catch warp's ConnectionClosedByPeer instead" #-}
instance Exception WarpTLSException
