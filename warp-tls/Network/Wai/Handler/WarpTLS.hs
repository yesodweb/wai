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
-- specified 'Socket', which has to be listening, like the 'Socket' of
-- 'runSettingsSocket'.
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
    -- warp closes the socket without a handshake if warp never makes the
    -- connection.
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
-- Warp starts the watchdog of the connection before calling 'mkConn', so
-- the watchdog supervises the handshake like the rest of the connection,
-- and the first read gives up when the watchdog times the connection out.
mkConn tlsset set cc s params = (`E.onException` unsafeClose s) $ do
    -- 'mkConn' closes the socket on every exit except a successful return,
    -- because warp's bracket takes the socket only after 'mkConn' returns.
    -- Like warp's reads, the first read gives up on the timeout or on the
    -- shutdown.  In the shutdown case, a client which connected and said
    -- nothing is not waited for.  Either way 'TimeoutThread' is thrown,
    -- which warp does not display by default.
    -- 'runTLSSocket'' has put the server state in the settings, so
    -- 'makeServerState' returns that state and makes no new one.
    (ss, _) <- makeServerState set
    ebs <- recvFirstBS $ timedOutSTM (connWatchdog cc) <|> shuttingDownSTM ss
    case ebs of
      Left () -> throwIO TimeoutThread
      Right bs -> switch bs
#else
mkConn tlsset set s params = do
    -- The first read gives up when the deadline passes, instead of being
    -- interrupted by 'timeout': an asynchronous exception does not reach a
    -- thread blocked in a socket call on Windows.
    expired <- registerDelay $ timeoutMicros set
    ebs <- recvFirstBS (check =<< readTVar expired)
    case ebs of
      Left () -> throwIO IncompleteHeaders
      Right bs -> switch bs
#endif
  where
    recvFirstBS giveUp =
        resetIsEOF (recvWith s 4096 giveUp)
            `onException` unsafeClose s
    switch firstBS
        -- A client which connects and closes without sending anything,
        -- such as a probe.  warp does not display 'ConnectionClosedByPeer'.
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

#if MIN_VERSION_warp(3,5,0)
-- | Throws v'TimeoutThread' for 'Left', which a function ending with
-- "With" returns when the watchdog or the shutdown stops the call.
timedOutOnLeft :: Either a b -> IO b
timedOutOnLeft = either (\_ -> throwIO TimeoutThread) return

-- | Succeeds when the server is shutting down.
shuttingDownSTM :: ServerState -> STM ()
shuttingDownSTM ss = currentShuttingDownStateSTM ss >>= check

#endif
-- | Turns a connection reset into the end of input, the way
-- streaming-commons' safeRecv did: the reset is not an error to report.
resetIsEOF :: IO (Either a S.ByteString) -> IO (Either a S.ByteString)
resetIsEOF =
    E.handleJust
        (\e -> if ioeGetErrorType e == ResourceVanished then Just () else Nothing)
        (\_ -> return $ Right S.empty)

-- | Throws 'ConnectionClosedByPeer' for a send to a peer which has reset
-- the connection.
vanishedIsClosed :: IO a -> IO a
vanishedIsClosed =
    E.handleJust
        ( \e ->
            if ioeGetErrorType e == ResourceVanished
                then Just ConnectionClosedByPeer
                else Nothing
        )
        throwIO

#if MIN_VERSION_network(3,1,1)
-- | Closes the socket under TLS like a plain connection of warp: waits
-- for the peer's FIN for 'settingsGracefulCloseTimeout2' with HTTP/2,
-- or 'settingsGracefulCloseTimeout1' otherwise.  With a timeout of 0, it
-- closes without waiting.
closeWaitingForFIN :: Settings -> I.IORef Bool -> Socket -> IO ()
closeWaitingForFIN set h2 s = do
    isH2 <- I.readIORef h2
    let tm
            | isH2 = settingsGracefulCloseTimeout2 set
            | otherwise = settingsGracefulCloseTimeout1 set
    if tm <= 0
        then closer s
        else gracefulCloser s tm `E.catch` throughAsync (return ())
  where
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

#endif

-- | Throws 'ConnectionClosedByPeer' when the peer closes during the
-- handshake, the way warp does when the peer closes before the handshake,
-- instead of a handshake failure, which warp would display.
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
-- The handshake, the receives, the sends and close_notify of tls give up
-- on the same 'STM' actions as warp's own reads and writes.
httpOverTls TLSSettings{..} set cc s bs0 params =
    makeConn `onException` unsafeClose s
  where
    makeConn = do
        -- The server state which 'runTLSSocket'' has put in the settings.
        (ss, _) <- makeServerState set
        leftover <- I.newIORef bs0
        -- Whether ALPN chose HTTP/2.  'closeWaitingForFIN' reads it to decide
        -- how long to wait for FIN.  The backend needs this before 'tlsConnection' makes the
        -- 'connHTTP2' of the 'Connection'.
        h2 <- I.newIORef False
        let withBackend =
                WithBackend
                    (backend h2 leftover)
                    (TLS.RecvWith $ recvNWith leftover)
                    (TLS.SendWith sendWith')
        ctx <- TLS.contextNew withBackend params
        TLS.contextHookSetLogging ctx tlsLogging
        -- A handshake which the watchdog or the shutdown stops is not
        -- displayed, like a stopped first read.
        closedEarly (TLS.handshakeWith ctx (timedOutSTM (connWatchdog cc) <|> shuttingDownSTM ss))
            >>= timedOutOnLeft
        TLS.getNegotiatedProtocol ctx >>= I.writeIORef h2 . (== Just "h2")
        mysa <- getSocketName s
        attachConnGivingUp ss cc mysa ctx
    backend h2 leftover =
        TLS.Backend
            { TLS.backendFlush = return ()
            , TLS.backendClose = closeWaitingForFIN set h2 s
            , -- tls sends through 'TLS.backendSend' what a receive
              -- provokes (a KeyUpdate answer, an alert), without an 'STM'
              -- action to give up on.
              TLS.backendSend = \bs -> do
                giveUp <- readTVarIO $ connSendGiveUp cc
                sendWith' bs giveUp >>= timedOutOnLeft
            , -- tls does not use this while it receives with
              -- 'TLS.RecvWith'.  It gives up like warp's reads, and also on
              -- the timeout.
              TLS.backendRecv = \n -> do
                giveUp <- readTVarIO $ connRecvGiveUp cc
                recvNWith leftover n (giveUp <|> timedOutSTM (connWatchdog cc))
                    >>= either (\_ -> throwIO RecvGivenUp) return
            }
    -- Receives the bytes asked for, starting with the bytes warp read to
    -- tell TLS from plain HTTP.  When the receive gives up, the bytes
    -- already received are returned; a reset or EOF returns fewer bytes.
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
    sendWith' :: S.ByteString -> STM g -> IO (Either g ())
    sendWith' bs giveUp = vanishedIsClosed $ sendAllWith s bs giveUp

-- | A 'TLS.Backend' with a receive and a send which give up on an 'STM'
-- action.
data WithBackend = WithBackend TLS.Backend TLS.RecvWith TLS.SendWith

instance TLS.HasBackend WithBackend where
    initializeBackend _ = return ()
    getBackend (WithBackend b _ _) = b
    getBackendRecvWith (WithBackend _ r _) = Just r
    getBackendSendWith (WithBackend _ _ w) = Just w

-- | Makes a 'Connection' like 'attachConn', whose receives and sends give
-- up like warp's plain ones: receives on 'watchedGiveUp', and sends on
-- 'connSendGiveUp'.  close_notify gives up on the timeout too.
attachConnGivingUp
    :: ServerState -> ConnContext -> SockAddr -> TLS.Context -> IO (Connection, Transport)
attachConnGivingUp ss cc mysa ctx = tlsConnection mysa ctx sendData recv sendBye
  where
    sendData lbs = do
        giveUp <- readTVarIO $ connSendGiveUp cc
        TLS.sendDataWith ctx lbs giveUp >>= timedOutOnLeft
    -- A receive stopped by the shutdown is the end of input to warp, and
    -- tls can still send close_notify.
    recv = do
        giveUp <- watchedGiveUp ss cc
        r <- TLS.recvDataWith ctx giveUp
        case r of
            Left ShuttingDown -> return S.empty
            Left TimedOut -> throwIO TimeoutThread
            Right bs -> return bs
    -- A timed-out connection still tries to send close_notify, but gives
    -- up as soon as the send would block.
    sendBye = do
        giveUp <- readTVarIO $ connSendGiveUp cc
        TLS.byeWith ctx $ giveUp <|> timedOutSTM (connWatchdog cc)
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
            -- The backend gives up by itself, so close_notify needs no
            -- time limit.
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
        -- 'RecvGivenUp' reaches tls as an exception, not as the peer's EOF,
        -- so that tls can still send close_notify.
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
    backend h2 send recvN =
        TLS.Backend
            { TLS.backendFlush = return ()
#if MIN_VERSION_network(3,1,1)
            , TLS.backendClose = closeWaitingForFIN set h2 s
#else
            , TLS.backendClose = close s
#endif
            , TLS.backendSend = send
            , TLS.backendRecv = recvN
            }
#if MIN_VERSION_warp(3,5,0) && MIN_VERSION_tls(2,6,0)
    -- A receive which also gives up on the 'STM' action of 'bye', through
    -- 'connRecvGiveUp'.  When 'bye' stops the receive, the result is the
    -- value of the 'STM' action of 'bye'.
    recvNWith recvN = TLS.RecvWith $ \n stop -> do
        given <- newTVarIO Nothing
        let var = connRecvGiveUp cc
        -- Only this receive's give-up: one the http2 library left may
        -- have fired already, and bye's read would give up immediately.
        old <- readTVarIO var
        -- A timed-out connection also gives up here, instead of throwing
        -- 'TimeoutThread' through 'bye', which would then send no
        -- close_notify.
        atomically $ writeTVar var $
            (stop >>= writeTVar given . Just) <|> timedOutSTM (connWatchdog cc)
        r <- E.try (recvN n) `E.finally` atomically (writeTVar var old)
        -- Stopped by the shutdown or the timeout: tls 2.6.3 and later also
        -- take an exception other than 'IOException' as giving up, and
        -- older versions take only the action of 'bye'.
#if MIN_VERSION_tls(2,6,3)
        let gaveUpItself = throwIO RecvGivenUp
#else
        let gaveUpItself = Left <$> atomically stop
#endif
        case r of
            Right bs -> return $ Right bs
            -- Stopped by 'bye': 'bye' receives the value of its own action.
            Left RecvGivenUp -> readTVarIO given >>= maybe gaveUpItself (return . Left)
#endif
#if MIN_VERSION_warp(3,5,0)
    -- Gives up on 'connSendGiveUp' like warp's own sends, instead of
    -- waiting for warp to kill the thread, which does not stop a send on
    -- Windows.
    sendAllGivingUp sock bs = do
        giveUp <- readTVarIO $ connSendGiveUp cc
        vanishedIsClosed (sendAllWith sock bs giveUp) >>= timedOutOnLeft
#else
    -- On Windows, no asynchronous exception reaches a plain send, which
    -- is a foreign call.  'sendAllWith' waits in STM, so the timeout
    -- reaches the send.
    sendAll' sock bs = vanishedIsClosed $ void (sendAllWith sock bs (retry :: STM ()))
#endif

#endif
#if !MIN_VERSION_warp(3,5,0)
-- | 'settingsTimeout' in microseconds, clamped not to overflow.
timeoutMicros :: Settings -> Int
timeoutMicros set = min (maxBound `div` 1_000_000) (settingsTimeout set) * 1_000_000
#endif

#if MIN_VERSION_warp(3,5,0) && MIN_VERSION_tls(2,6,0) && !MIN_VERSION_tls(2,6,4)
-- | A 'TLS.Backend' whose receive also gives up on an 'STM' action.
data GivingUpBackend = GivingUpBackend TLS.Backend TLS.RecvWith

instance TLS.HasBackend GivingUpBackend where
    initializeBackend _ = return ()
    getBackend (GivingUpBackend b _) = b
    getBackendRecvWith (GivingUpBackend _ r) = Just r

#endif
-- | Get "Connection" and "Transport" for a TLS connection that has already
-- done the handshake.  Sending close_notify takes at most one second.
-- The receives and sends of the 'TLS.Context' do not give up on warp's
-- 'STM' actions: a receive ends when the backend throws 'RecvGivenUp'
-- (warp 3.5.0 and later), and otherwise when warp kills the thread.
--
-- @since 3.4.7
attachConn
    :: SockAddr
    -> TLS.Context
#if MIN_VERSION_warp(3,4,13) && !MIN_VERSION_warp(3,5,0)
    -> TVar Int
#endif
    -- Since Warp 3.5.0, warp keeps the state of a connection beside the
    -- 'Connection', so 'attachConn' takes nothing of warp's any more.
    -> IO (Connection, Transport)
attachConn = attachConnWith (Just defaultByeTimeout)

-- | Microseconds which 'attachConn' gives close_notify: a peer which does
-- not read could otherwise hold the close forever.
defaultByeTimeout :: Int
defaultByeTimeout = 1_000_000

-- | Makes a 'Connection' like 'attachConn', giving close_notify the
-- microseconds specified, or no time limit with 'Nothing', for a backend
-- which gives up by itself.
attachConnWith
    :: Maybe Int
    -> SockAddr
    -> TLS.Context
#if MIN_VERSION_warp(3,4,13) && !MIN_VERSION_warp(3,5,0)
    -> TVar Int
#endif
    -> IO (Connection, Transport)
-- With warp 3.4.13 up to 3.5.0, 'attachConnWith' also takes the apps in
-- progress.
attachConnWith byeTimeout mysa ctx =
    tlsConnection mysa ctx (TLS.sendData ctx) (TLS.recvData ctx) sendBye
  where
    sendBye = case byeTimeout of
        Nothing -> TLS.bye ctx
#if MIN_VERSION_warp(3,5,0) && MIN_VERSION_tls(2,6,4)
        Just us -> do
            late <- registerDelay us
            TLS.byeWith ctx (readTVar late >>= check)
#else
        Just us -> void $ timeout us $ TLS.bye ctx
#endif

-- | Makes the 'Connection' of a 'TLS.Context' which has done the
-- handshake, with the functions specified for sending, receiving and
-- sending close_notify.
tlsConnection
    :: SockAddr
    -> TLS.Context
    -> (L.ByteString -> IO ())
    -> IO S.ByteString
    -> IO ()
#if MIN_VERSION_warp(3,4,13) && !MIN_VERSION_warp(3,5,0)
    -> TVar Int
#endif
    -> IO (Connection, Transport)
#if MIN_VERSION_warp(3,4,13) && !MIN_VERSION_warp(3,5,0)
tlsConnection mysa ctx sendData recvData sendBye appsInProgress = do
#else
tlsConnection mysa ctx sendData recvData sendBye = do
#endif
    h2 <- (== Just "h2") <$> TLS.getNegotiatedProtocol ctx
    isH2 <- I.newIORef h2
    writeBuffer <- createWriteBuffer 16384
    writeBufferRef <- I.newIORef writeBuffer
    tls <- getTLSinfo ctx
    return (conn writeBufferRef isH2, tls)
  where
    conn writeBufferRef isH2 =
        Connection
            { connSendMany = afterCloseNotify . sendData . L.fromChunks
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
        sendall = afterCloseNotify . sendData . L.fromChunks . return
        -- tls answers the peer's close_notify with close_notify, so a send
        -- after that has nowhere to go.  The send is dropped.  So is the
        -- GOAWAY which ends an HTTP/2 connection closed by the peer.
#if MIN_VERSION_tls(2,7,0)
        -- 'respectingGracefulClose' drops the send only after close_notify.
        -- A send on a context closed in another way still throws.
        afterCloseNotify = TLS.respectingGracefulClose ctx ()
#else
        afterCloseNotify = handle $ \e -> case E.fromException e of
            Just (TLS.PostHandshake TLS.Error_EOF) -> return ()
            _ -> throwIO (e :: SomeException)
#endif
        recv = handle onEOF recvData
          where
            onEOF e
#if MIN_VERSION_warp(3,5,0)
                -- A stopped receive is the end of input to warp, and tls,
                -- which did not take 'RecvGivenUp' for EOF, can still send
                -- close_notify.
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
            void (tryIO $ closedByPeer sendBye)
                `finally` TLS.contextClose ctx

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
        let send bs = sendAllWith s bs giveUp >>= timedOutOnLeft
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
