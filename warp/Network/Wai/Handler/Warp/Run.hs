{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -fno-warn-deprecations #-}

module Network.Wai.Handler.Warp.Run where

import Control.Arrow (first)
import Control.Concurrent.STM (
    STM,
    TVar,
    atomically,
    check,
    modifyTVar',
    newTVarIO,
    readTVar,
    readTVarIO,
    registerDelay,
    writeTVar,
    retry,
 )
import qualified Control.Exception as E
import qualified Data.ByteString as S
import Data.Functor (($>))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Streaming.Network (bindPortTCP)
import Foreign.C.Error (Errno (..), eBADF, eMFILE)
import GHC.Conc.Sync (labelThread, myThreadId)
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import Network.Socket (
    SockAddr,
    Socket,
    SocketOption (..),
    close,
#if !WINDOWS
    fdSocket,
#endif
    getSocketName,
    getSocketOption,
    isClosedSocketError,
    isSupportedSocketOption,
    isTransientAcceptError,
    unsafeClose,
    acceptWith,
    setSocketOption,
    withSocketsDo,
 )
#if MIN_VERSION_network(3,1,1)
import Network.Socket (gracefulClose, unsafeGracefulClose)
#endif
import Network.Socket.BufferPool
import qualified Network.Socket.ByteString as Sock
import Network.Wai
import System.Environment (lookupEnv)
import System.IO.Error (ioeGetErrorType)
import qualified System.ThreadManager as T
import qualified System.TimeManager as T

import Network.Wai.Handler.Warp.Buffer (createWriteBuffer)
import Network.Wai.Handler.Warp.Counter
import qualified Network.Wai.Handler.Warp.Date as D
import qualified Network.Wai.Handler.Warp.FdCache as F
import qualified Network.Wai.Handler.Warp.FileInfoCache as I
import Network.Wai.Handler.Warp.HTTP1 (http1)
import Network.Wai.Handler.Warp.HTTP2 (http2)
import Network.Wai.Handler.Warp.HTTP2.Types (isHTTP2)
import Network.Wai.Handler.Warp.Imports hiding (readInt)
import Network.Wai.Handler.Warp.SendFile (sendFileWith)
import Network.Wai.Handler.Warp.Settings
import Network.Wai.Handler.Warp.ShuttingDown (writeShuttingDown)
import Network.Wai.Handler.Warp.Types
import Network.Wai.Handler.Warp.Watchdog

-- | Creating 'Connection' for plain HTTP based on a given socket.
--
-- (N.B. make sure the 'Settings' have an initialized 'ServerState' to guarantee
-- a graceful shutdown)
socketConnection :: Settings -> ConnContext -> Socket -> IO Connection
socketConnection set cc s = (`E.onException` close s) $ do
    (ss, _) <- makeServerState set
    -- A full HTTP/2 frame (16 KiB of payload and a 9-byte header) fits
    -- in one fresh buffer, so 'recvN' does not have to join pieces.
    bufferPool <- newBufferPool 2048 (16384 + 9)
    writeBuffer <- createWriteBuffer 16384
    writeBufferRef <- newIORef writeBuffer
    isH2 <- newIORef False -- HTTP/1.x
    mysa <- getSocketName s
    return
        Connection
            { connSendMany = sendmany
            , connSendAll = sendall
            , connSendFile = sendfile writeBufferRef
#if MIN_VERSION_network(3,1,1)
            , connClose = do
                h2 <- readIORef isH2
                let tm =
                        if h2
                            then settingsGracefulCloseTimeout2 set
                            else settingsGracefulCloseTimeout1 set
                    (closer, gracefulCloser)
                        | settingsUnsafeClose set = (unsafeClose, unsafeGracefulClose)
                        | otherwise = (close, gracefulClose)
                if tm <= 0
                    then closer s
                    else gracefulCloser s tm `E.catch` throughAsync (return ())
#else
            , connClose = close s
#endif
            , connRecv = receive' bufferPool ss
            , connRecvBuf = \_ _ -> return True -- obsoleted
            , connWriteBuffer = writeBufferRef
            , connHTTP2 = isH2
            , connMySockAddr = mysa
            }
  where
    receive' bufferPool ss =
        makeWatchedRecv s bufferPool ss cc
            `E.catches` [ E.Handler handler
                        , E.Handler $ \RecvGivenUp -> return ""
                        ]
      where
        handler :: E.IOException -> IO ByteString
        handler e
            | ioeGetErrorType e == InvalidArgument = return ""
            | otherwise = E.throwIO e

    -- sendfile() gives up on 'connSendGiveUp', like 'sendall' and
    -- 'sendmany'.
    sendfile writeBufferRef fid offset len hook headers = do
        writeBuffer <- readIORef writeBufferRef
        giving $ sendFileWith s writeBuffer sendall fid offset len hook headers

    -- A send gives up on 'connSendGiveUp' rather than waiting for the
    -- last resort, which does not reach a send on Windows.
    sendall bs = giving $ Sock.sendAllWith s bs
    sendmany bss = giving $ Sock.sendManyWith s bss
    giving send = do
        giveUp <- readTVarIO $ connSendGiveUp cc
        E.handleJust
            ( \e ->
                if ioeGetErrorType e == ResourceVanished
                    then Just ConnectionClosedByPeer
                    else Nothing
            )
            E.throwIO
            (send giveUp)
            >>= either (\_ -> E.throwIO T.TimeoutThread) return

-- | The state warp keeps for one connection.  It is made before the
--   connection maker runs, so that a maker which talks to the peer -- one
--   that performs a TLS handshake, say -- is supervised like the rest of
--   the connection.
--
-- @since 3.5.0
newConnContext :: Settings -> IO ConnContext
newConnContext set = do
    wd <- newConnWatchdog $ secondsToMicros $ settingsTimeout set
    appsInProgress <- newTVarIO 0
    sendGiveUp <- newTVarIO $ timedOutSTM wd
    recvGiveUp <- newTVarIO retry
    handedOver <- newTVarIO False
    return
        ConnContext
            { connWatchdog = wd
            , connAppsInProgress = appsInProgress
            , connSendGiveUp = sendGiveUp
            , connRecvGiveUp = recvGiveUp
            , connHandedOver = handedOver
            }

-- | Create a 'Recv' which stops receiving when the server is shutting down
-- and no 'Application' is still using this 'Socket'.
--
-- The 'Recv' returns without closing anything or interrupting a thread:
-- 'receiveWith' waits for the read and for the shutdown at the same time.
makeGracefulRecv :: Socket -> BufferPool -> ServerState -> TVar Int -> Recv
makeGracefulRecv sock pool ss appsInProgress =
    makeGracefulRecvWith sock pool ss appsInProgress retry (return ()) retry (return "")

-- | Creates a 'Recv' like 'makeGracefulRecv' which also throws
-- 'T.TimeoutThread' when the 'Watchdog' times the connection out.  When the
-- shutdown or 'connRecvGiveUp' stops a receive, the 'Recv' throws
-- 'RecvGivenUp' instead of returning the end of input: a TLS backend would
-- take @""@ for the peer's EOF and not send close_notify.  The 'connRecv'
-- of a plain connection turns 'RecvGivenUp' into @""@.
--
-- The timeout is composed with the socket readiness in a single STM
-- transaction, so a receiving thread is never killed from outside
-- while it waits for the peer.
--
-- @since 3.5.0
makeWatchedRecv :: Socket -> BufferPool -> ServerState -> ConnContext -> Recv
makeWatchedRecv sock pool ss cc = do
    giveUp <- readTVarIO $ connRecvGiveUp cc
    makeGracefulRecvWith
        sock
        pool
        ss
        (connAppsInProgress cc)
        (timedOutSTM $ connWatchdog cc)
        (readTVar (connHandedOver cc) >>= check . not)
        giveUp
        (E.throwIO RecvGivenUp)

-- | Why a receive on a connection gave up.
--
-- @since 3.5.0
data GiveUp
    = -- | The server is shutting down, or 'connRecvGiveUp' fired.
      --   'makeGracefulRecv' then returns the end of input, and
      --   'makeWatchedRecv' throws 'RecvGivenUp'.
      ShuttingDown
    | -- | The watchdog timed the connection out.
      TimedOut

-- | Returns the 'STM' action which a receive gives up on, the one which
-- 'makeWatchedRecv' uses, for a connection which receives in another
-- way, for example with TLS's @recvDataWith@.  Call 'watchedGiveUp' for
-- each receive, because 'connRecvGiveUp' changes.
--
-- @since 3.5.0
watchedGiveUp :: ServerState -> ConnContext -> IO (STM GiveUp)
watchedGiveUp ss cc = do
    giveUp <- readTVarIO $ connRecvGiveUp cc
    return $
        gracefulGiveUp
            ss
            (connAppsInProgress cc)
            (timedOutSTM $ connWatchdog cc)
            (readTVar (connHandedOver cc) >>= check . not)
            giveUp

-- | The arguments are those of 'makeGracefulRecvWith'.
gracefulGiveUp
    :: ServerState -> TVar Int -> STM () -> STM () -> STM () -> STM GiveUp
gracefulGiveUp ss appsInProgress timedOut notHandedOver giveUp =
    -- when shutting down or when 'connRecvGiveUp' fires
    ((checkShutdown <|> giveUp) $> ShuttingDown)
        <|>
        -- when the watchdog times the connection out
        (timedOut $> TimedOut)
  where
    checkShutdown = do
        notHandedOver
        check =<< currentShuttingDownStateSTM ss
        check . (<= 0) =<< readTVar appsInProgress

makeGracefulRecvWith
    :: Socket
    -> BufferPool
    -> ServerState
    -> TVar Int
    -- ^ The number of applications in progress on the connection: the
    -- shutdown stops the receive only when there is none
    -> STM ()
    -- ^ Succeeds when the watchdog times the connection out
    -> STM ()
    -- ^ Succeeds while the connection is not handed over to the http2
    -- library: the shutdown stops the receive only then
    -> STM ()
    -- ^ Succeeds when the receive has to give up ('connRecvGiveUp')
    -> Recv
    -- ^ Run when the shutdown or the give-up stops the receive
    -> Recv
makeGracefulRecvWith sock pool ss appsInProgress timedOut notHandedOver giveUp givenUp = do
    r <- receiveWith sock pool $ gracefulGiveUp ss appsInProgress timedOut notHandedOver giveUp
    case r of
        Left ShuttingDown -> givenUp
        Left TimedOut -> E.throwIO T.TimeoutThread
        Right bs -> return bs

-- | Run an 'Application' on the given port.
-- This calls 'runSettings' with 'defaultSettings'.
run :: Port -> Application -> IO ()
run p = runSettings defaultSettings{settingsPort = p}

-- | Run an 'Application' on the port present in the @PORT@
-- environment variable. Uses the 'Port' given when the variable is unset.
-- This calls 'runSettings' with 'defaultSettings'.
--
-- @since 3.0.9
runEnv :: Port -> Application -> IO ()
runEnv p app = do
    mp <- lookupEnv "PORT"

    maybe (run p app) runReadPort mp
  where
    runReadPort :: String -> IO ()
    runReadPort sp = case reads sp of
        ((p', _) : _) -> run p' app
        _ -> fail $ "Invalid value in $PORT: " ++ sp

-- | Run an 'Application' with the given 'Settings'.
-- This opens a listen socket on the port defined in 'Settings' and
-- calls 'runSettingsSocket'.
runSettings :: Settings -> Application -> IO ()
runSettings set app =
    withSocketsDo $
        E.bracket
            (bindPortTCP (settingsPort set) (settingsHost set))
            close
            ( \socket -> do
                setSocketCloseOnExec socket
                runSettingsSocket set socket app
            )

-- | What the accept loop waits on at the top of each turn, and what it
--   leaves behind when it stops.
--
-- A server used to be stopped by closing the listening socket under the
-- thread waiting in @accept@ on it.  That takes an IO manager that can wake
-- a thread out of a wait by closing the file descriptor under it, which is
-- what 'GHC.Conc.closeFdWith' is for, and the IO manager that provides it
-- is not the only one there will be.  So the loop waits for the socket and
-- for the shutdown at the same time and ends on whichever comes first; the
-- socket is closed after the loop, when nothing waits on the socket.
data Listener = Listener
    { acceptOrStop :: IO (Maybe (Socket, SockAddr))
    -- ^ Accepts a connection.  'Nothing' instead once the server has been
    -- asked to stop: giving up has to be composed with the accept itself,
    -- so the accept belongs here rather than beside it.
    , closeListener :: IO ()
    -- ^ Run once the accept loop has ended and before the connections are
    -- waited for: the port is a successor's to take, and a successor should
    -- not have to wait out someone else's drain for it.
    }

-- | For a caller that handed warp a connection maker and no socket.  There
--   is nothing here to accept and nothing to close, and such a server ends
--   the way it always did: by whatever its maker accepts on being closed.
noListener :: Listener
noListener = Listener{acceptOrStop = return Nothing, closeListener = return ()}

-- | Thrown by a connection maker which was told to stop rather than handed
--   a connection, and caught by the accept loop.  A maker has to return a
--   connection or throw, so this is how it says that there will not be one.
data AcceptStopped = AcceptStopped deriving (Show)

instance E.Exception AcceptStopped

makeListener :: Settings -> Socket -> IO Listener
makeListener set socket = do
    listening <- isListening
    unless listening $
        E.throwIO $
            -- Not 'InvalidArgument', which network takes for a closed socket.
            IOError Nothing IllegalOperation "Warp" "the socket is not listening" Nothing Nothing
    stopping <- newTVarIO False
    settingsInstallShutdownHandler set $ atomically $ writeTVar stopping True
    return
        Listener
            { acceptOrStop = closedAsStopped $ do
                r <- acceptWith socket (told stopping)
                return $ either (const Nothing) Just r
            , closeListener = unsafeClose socket
            }
  where
    -- Checked where network supports AcceptConn, that is, everywhere but
    -- macOS.  A closed socket is left to the accept loop, which ends
    -- without an exception on a closed socket.
    isListening
        | isSupportedSocketOption AcceptConn =
            ((/= 0) <$> getSocketOption socket AcceptConn) `E.catch` \e ->
                if isClosedSocketError e then return True else E.throwIO e
        | otherwise = return True
    told stopping = check =<< readTVar stopping
    -- Closing the listening socket is how a server was stopped before there
    -- was anything to tell, and callers that do it are still out there. It
    -- means the same thing the shutdown handler means: stop accepting.
    -- Ending the loop without an exception is what happened before, and
    -- 'closeListener' closing an already-closed socket is no error.
    closedAsStopped = E.handle $ \e ->
        if isClosedSocketError e then return Nothing else E.throwIO e

-- | This installs a shutdown handler for the given socket and runs the
-- default connection setup action, which handles plain (non-cipher) HTTP.
-- Calling the action handed to the handler stops the server accepting,
-- closes the listening socket, and gracefully shuts the live connections
-- down.
--
-- The supplied socket can be a Unix named socket, which
-- can be used when reverse HTTP proxying into your application.
--
-- Note that the 'settingsPort' will still be passed to 'Application's via the
-- 'serverPort' record.
--
-- The socket has to be listening.  Except on macOS, a socket which is not
-- listening is refused with an 'IOError'.  On macOS, network cannot tell,
-- and the server waits on the socket for ever.
runSettingsSocket :: Settings -> Socket -> Application -> IO ()
runSettingsSocket oldSettings socket app = do
    listener <- makeListener oldSettings socket
    (_, newSettings) <- makeServerState oldSettings
    runSettingsConnectionMakerSecureWith
        newSettings
        listener
        (getConnMaker listener newSettings)
        app
  where
    getConnMaker listener set = do
        macc <- acceptOrStop listener
        (s, sa) <- maybe (E.throwIO AcceptStopped) return macc
        (`E.onException` close s) $ do
            setSocketCloseOnExec s
            -- NoDelay causes an error for AF_UNIX.
            setSocketOption s NoDelay 1 `E.catch` throughAsync (return ())
        let mk cc = (,TCP) <$> socketConnection set cc s
        return (ConnMaker mk (close s), sa)

-- | The connection setup action would be expensive. A good example
-- is initialization of TLS.
-- So, this converts the connection setup action to the connection maker
-- which will be executed after forking a new worker thread.
-- Then this calls 'runSettingsConnectionMaker' with the connection maker.
-- This allows the expensive computations to be performed
-- in a separate worker thread instead of the main server loop.
--
-- @since 1.3.5
runSettingsConnection
    :: Settings -> IO (Connection, SockAddr) -> Application -> IO ()
runSettingsConnection set getConn app = runSettingsConnectionMakerSecure set getConnMaker app
  where
    getConnMaker = do
        (conn, sa) <- getConn
        -- Already made, so there is nothing for the context to be used by.
        let abandon = connClose conn `E.finally` (readIORef (connWriteBuffer conn) >>= bufFree)
        return (ConnMaker (const $ return (conn, TCP)) abandon, sa)

-- | This modifies the connection maker so that it returns 'TCP' for 'Transport'
-- (i.e. plain HTTP) then calls 'runSettingsConnectionMakerSecure'.  A
-- connection maker which throws must close what it accepted itself.
runSettingsConnectionMaker
    :: Settings
    -> IO (ConnContext -> IO Connection, SockAddr)
    -> Application
    -> IO ()
runSettingsConnectionMaker x y =
    runSettingsConnectionMakerSecure x (toTCP <$> y)
  where
    -- A connection maker of this type gives warp nothing to close when
    -- warp never makes the connection, so the garbage collector closes
    -- the socket, as before.
    toTCP = first (\mk -> ConnMaker (\cc -> (,TCP) <$> mk cc) (return ()))

----------------------------------------------------------------

-- | The core run function which takes 'Settings',
-- a connection maker and 'Application'.
-- The connection maker can return a connection of either plain HTTP
-- or HTTP over TLS.
--
-- The connection maker runs on the connection's own thread, under its
-- watchdog.  A connection maker which throws must close what it accepted
-- itself, since warp has no connection to close then.
--
-- @since 2.1.4
runSettingsConnectionMakerSecure
    :: Settings
    -> IO (ConnMaker, SockAddr)
    -> Application
    -> IO ()
runSettingsConnectionMakerSecure set = runSettingsConnectionMakerSecureWith set noListener
{-# DEPRECATED
    runSettingsConnectionMakerSecure
    "use runSettingsConnectionMakerSecureWith instead"
    #-}

-- | 'runSettingsConnectionMakerSecure' for a caller that has the listening
--   socket, and so can say how the accept loop waits on it and what becomes
--   of it when the loop stops.  A connection maker which throws must close
--   what it accepted itself, as with 'runSettingsConnectionMakerSecure'.
runSettingsConnectionMakerSecureWith
    :: Settings
    -> Listener
    -> IO (ConnMaker, SockAddr)
    -> Application
    -> IO ()
runSettingsConnectionMakerSecureWith oldSettings listener getConnMaker app = do
    settingsBeforeMainLoop oldSettings
    (ServerState{serverConnectionCounter}, newSettings) <- makeServerState oldSettings
    withII newSettings $ \ii ->
        initFdExhaustionRef >>=
            acceptConnection newSettings listener getConnMaker app serverConnectionCounter ii

-- | Running an action with internal info.
--
-- @since 3.3.11
withII :: Settings -> (InternalInfo -> IO a) -> IO a
withII set action =
    withTimeoutManager $ \tm ->
        D.withDateCache $ \dc ->
            F.withFdCache fdCacheDurationInMicroseconds $ \fdc ->
                I.withFileInfoCache fdFileInfoDurationInMicroseconds $ \fic -> do
                    let ii = InternalInfo tm dc fdc fic
                    action ii
  where
    !fdCacheDurationInMicroseconds = secondsToMicros $ settingsFdCacheDuration set
    !fdFileInfoDurationInMicroseconds = secondsToMicros $ settingsFileInfoCacheDuration set
    !timeoutInMicroseconds = secondsToMicros $ settingsTimeout set
    withTimeoutManager f = case settingsManager set of
        Just tm -> f tm
        Nothing ->
            E.bracket
                (T.initialize timeoutInMicroseconds)
                T.stopManager
                f

-- Note that there is a thorough discussion of the exception safety of the
-- following code at: https://github.com/yesodweb/wai/issues/146
--
-- We need to make sure of two things:
--
-- 1. Asynchronous exceptions are not blocked entirely in the main loop.
--    Doing so would make it impossible to kill the Warp thread.
--
-- 2. Once a connection maker is received via acceptNewConnection, the
--    connection is guaranteed to be closed, even in the presence of
--    async exceptions.
--
-- Our approach is explained in the comments below.
acceptConnection
    :: Settings
    -> Listener
    -> IO (ConnMaker, SockAddr)
    -> Application
    -> Counter
    -> InternalInfo
    -> IORef FdExhaustion
        -- ^ This ref will be used to "debounce" the call to 'settingsOnException'
        -- when we hit an 'IOError' with 'eMFILE' in the case that Warp is not
        -- the reason the file descriptors are exhausted.
    -> IO ()
acceptConnection set listener getConnMaker app counter ii fdRef = do
    -- First mask all exceptions in acceptLoop. This is necessary to
    -- ensure that no async exception is throw between the call to
    -- acceptNewConnection and the registering of connClose.
    --
    -- acceptLoop ends when the listener says the server has been asked to
    -- stop, or, for a caller that gave us no socket to wait on, when the
    -- socket it does accept on is closed.
    -- Whatever ends the loop, the connections being served do not outlive
    -- it: 'stopAfter' kills what the manager still owns and rethrows.
    -- Warp forks a thread per connection and nothing else owns them, so
    -- without this they go on running after the caller of 'runSettings'
    -- has been handed its exception back.  See #1126.
    -- 'stopAfter' only sends the kills, so the killed threads get
    -- 'killedThreadsGrace' to finish before the caches which the threads
    -- may use are torn down.  A connection which takes longer, such as an
    -- HTTP/2 connection which http2 may drain for 5 seconds, is not waited
    -- for; warp never waited for an application resisting a kill either.
    flip (T.stopAfter (threadManager counter)) (\_ -> void $ waitForZeroFor counter killedThreadsGrace) $ do
        void $ E.mask_ acceptLoop
        -- Nothing is waiting on the listening socket any more, so it can be
        -- closed and the port left to a successor rather than held for as
        -- long as the connections below take to finish.
        closeListener listener
        -- In some cases, we want to stop Warp here without graceful
        -- shutdown.  So, async exceptions are allowed here.
        -- That's why `finally` is not used.
        gracefulShutdown set counter
  where
    acceptLoop = do
        -- Allow async exceptions before receiving the next connection maker.
        E.allowInterrupt

        -- acceptNewConnection will try to receive the next incoming
        -- request. It returns a /connection maker/, not a connection,
        -- since in some circumstances creating a working connection
        -- from a raw socket may be an expensive operation, and this
        -- expensive work should not be performed in the main event
        -- loop. An example of something expensive would be TLS
        -- negotiation.
        mx <- acceptNewConnection
        case mx of
            Nothing -> return ()
            Just (maker, addr) -> do
                fork set maker addr app counter ii
                acceptLoop

    -- The maker throws this when the server has been asked to stop, which
    -- is not a failure to report.
    acceptNewConnection =
        acceptNewConnection' `E.catch` \AcceptStopped -> return Nothing

    acceptNewConnection' = do
        ex <- E.try getConnMaker
        case ex of
            Right x -> do
                -- Important to mark the exhaustion issue to be resolved
                -- when we get connections again.
                resetFdExhaustion fdRef
                return $ Just x
            Left e -> do
                let getErrno (Errno cInt) = cInt
                    isErrno err = ioe_errno e == Just (getErrno err)
                    isFdExhaustion = isErrno eMFILE
#if WINDOWS
                    -- closesocket() gives an accept() blocked on the socket
                    -- WSAEINTR, which network takes for a closed socket.
                    isIntentionallyClosedSocket = isErrno eBADF || isClosedSocketError e
#else
                    isIntentionallyClosedSocket = isErrno eBADF
#endif
                -- isTransientAcceptError is about one queued connection
                -- rather than about the listening socket, and says which
                -- errno those are. The connection has left the queue by
                -- then, so the retry blocks for a new one rather than
                -- spinning on the same failure.
                if | isTransientAcceptError e -> do
                        -- Important to mark the exhaustion issue to be resolved
                        resetFdExhaustion fdRef
                        acceptNewConnection'
                     -- Keep in mind to reset the ref when anything other
                     -- than this branch runs
                   | isFdExhaustion -> do
                        handleFdExhaustion e
                        acceptNewConnection'
                     -- A connection maker without a listener
                     -- ('noListener') stops when the caller closes the
                     -- accepting socket, which arrives here as EBADF:
                     -- 'close' replaces the descriptor with -1 before
                     -- closing the descriptor, so every later accept()
                     -- gets -1 and fails with EBADF (on Windows, also as
                     -- WSAEINTR).  The socket of a 'Listener' ends in
                     -- 'closedAsStopped' instead.
                   | isIntentionallyClosedSocket -> do
                        resetFdExhaustion fdRef
                        settingsOnException set Nothing $ E.toException e
                        return Nothing
                     -- Everything left is something the listening socket will
                     -- keep giving: descriptors exhausted system-wide, no
                     -- memory for a socket, a socket that cannot accept.
                     -- Ending the loop for those would return the same () a
                     -- graceful shutdown returns, so a server that died and a
                     -- server that was asked to stop would be reported
                     -- identically and the caller could not tell which had
                     -- happened. Throw instead, so it can.
                   | otherwise -> do
                        -- Maybe not important to mark the exhaustion issue
                        -- as resolved here, but just for completeness' sake.
                        resetFdExhaustion fdRef
                        settingsOnException set Nothing $ E.toException e
                        E.throwIO e

    handleFdExhaustion e = do
        fdExhaustion <- readIORef fdRef
        -- If file descriptors are exhausted while Warp has
        -- no current connections, 'settingsOnException' would
        -- get called an enormous amount of times per second.
        when (fdExhaustion /= FdExhausted) $
            settingsOnException set Nothing $ E.toException e
        hasDecreased <- waitForDecreased counter
        -- Unless a connection ended, the exhaustion goes on: caused
        -- outside of warp ('NoConnections'), or by warp's connections still
        -- open after a second ('StillOpen').  The flag keeps
        -- 'settingsOnException' from being called again until the
        -- exhaustion is resolved.
        when (hasDecreased /= HasDecreased) $ setFdExhaustion fdRef

-- | Microseconds for which the connection threads killed by 'T.stopAfter'
-- are waited for.  The bound is arbitrary: a killed thread normally ends
-- immediately, and the bound only keeps a thread which resists the kill
-- from holding the server up.
killedThreadsGrace :: Int
killedThreadsGrace = 2_000_000

-- Fork a new worker thread for this connection maker, and ask for a
-- function to unmask (i.e., allow async exceptions to be thrown).
fork
    :: Settings
    -> ConnMaker
    -> SockAddr
    -> Application
    -> Counter
    -> InternalInfo
    -> IO ()
fork set ConnMaker{makeConnection, abandonConnection} addr app counter ii = do
    -- The connection is counted from here rather than from the thread
    -- below.  The accept loop does not wait for that thread to be
    -- scheduled, so counting there leaves a window in which the connection
    -- is accepted and not counted, and 'gracefulShutdown' waits on this
    -- counter.
    -- Eta-expanded so that GHC 9.0, which lacks deep subsumption, accepts
    -- 'runConnection' at the rank-2 type.
    -- 'abandonConnection' closes the accepted socket when the thread never
    -- runs: when the fork fails, or when the server stops first.
    forkConnection counter (settingsFork set) (\unmask -> runConnection unmask) abandonConnection
  where
    runConnection unmask = do
        tid <- myThreadId
        cc <- newConnContext set `E.onException` abandonConnection
        -- Call the user-supplied on exception code if any
        -- exceptions are thrown.
        --
        -- Intentionally using Control.Exception.handle, since we want to
        -- catch all exceptions and avoid them from propagating, even
        -- async exceptions. See:
        -- https://github.com/yesodweb/wai/issues/850
        E.handle (onConnectionException set addr) $
            -- 'T.TimeoutThread', whether thrown by 'connRecv' or as the
            -- last resort, does not escape: 'withWatchdog' returns only
            -- once its thread, which throws the last resort, has ended.
            E.handle ignoreTimeout $
                -- The watchdog is started before the connection maker
                -- runs.  A maker which talks to the peer -- one that
                -- performs a TLS handshake, say -- is then supervised
                -- like the rest of the connection, rather than having to
                -- protect itself.  A read on the way gives up by itself,
                -- see 'makeWatchedRecv'; the throw is the last resort.
                --
                -- A connection maker which throws must close what it
                -- accepted itself: there is no connection here to close.
                withWatchdog (connWatchdog cc) (E.throwTo tid T.TimeoutThread) $
                    E.bracket (makeConnection cc) (cleanUp cc) (serve unmask cc)

    -- What is said while closing, close_notify say, waits no longer than
    -- the watchdog gives a timed-out connection to finish by itself.
    cleanUp cc (conn, _) = do
        late <- registerDelay closeTimeout
        atomically $ writeTVar (connSendGiveUp cc) $ readTVar late >>= check
        (connClose conn `E.catch` \T.TimeoutThread -> return ()) `E.finally` do
            writeBuffer <- readIORef $ connWriteBuffer conn
            bufFree writeBuffer

    -- A quarter of the timeout, at most a second, and a second for none.
    closeTimeout
        | settingsTimeout set <= 0 = 1_000_000
        | otherwise = min 1_000_000 $ secondsToMicros (settingsTimeout set) `shiftR` 2

    -- An HTTP/2 connection is handed on to the http2 library, which
    -- supervises it from there ('Warp.HTTP2.http2'), so what is watched
    -- here is warp's own part of the connection. Writes are wrapped here
    -- so that every protocol reports them in the same way. The time
    -- handle is a dummy, kept for the signatures only.
    serve unmask cc (conn0, transport) = do
        let conn = watchSend (connWatchdog cc) conn0
            th = T.emptyHandle
        -- We now have fully registered a connection close handler in
        -- the case of all exceptions, so it is safe to once again
        -- allow async exceptions.
        unmask
            .
            -- Call the user-supplied code for connection open and
            -- close events
            E.bracket (onOpen addr) (onClose addr)
            $ \goingon ->
                -- Actually serve this connection.  bracket with closeConn
                -- above ensures the connection is closed.
                when goingon $ serveConnection conn cc ii th addr transport set app

    ignoreTimeout T.TimeoutThread = return ()

    onOpen adr = settingsOnOpen set adr
    onClose adr _ = settingsOnClose set adr

serveConnection
    :: Connection
    -> ConnContext
    -> InternalInfo
    -> T.Handle
    -> SockAddr
    -> Transport
    -> Settings
    -> Application
    -> IO ()
serveConnection conn cc ii th origAddr transport settings app = do
    -- fixme: Upgrading to HTTP/2 should be supported.
    tid <- myThreadId
    (h2, bs) <-
        if isHTTP2 transport
            then return (True, "")
            else do
                bs0 <- recv4 ""
                if "PRI " `S.isPrefixOf` bs0
                    then return (True, bs0)
                    else return (False, bs0)
    let appsInProgress = connAppsInProgress cc
        app' req rsp =
            E.bracket_
                (atomically $ modifyTVar' appsInProgress $ (+ 1))
                (atomically $ modifyTVar' appsInProgress $ \i -> (i - 1))
                $ app req rsp
    if settingsHTTP2Enabled settings && h2
        then do
            labelThread tid ("Warp HTTP/2 " ++ show origAddr)
            http2 settings ii conn cc transport app' origAddr th bs
        else do
            labelThread tid ("Warp HTTP/1.1 " ++ show origAddr)
            -- HTTP/2 does not come here: its watchdog is the http2
            -- library's, and it is the one told that applications run.
            let app'' req rsp = runningApp (connWatchdog cc) $ app' req rsp
            http1 settings ii conn cc transport app'' origAddr th bs
  where
    recv4 bs0 = do
        bs1 <- connRecv conn
        if S.null bs1 then
            return bs0
          else do
            -- In the case where bs0 is "", (<>) is called unnecessarily.
            -- But we adopt this logic for simplicity.
            let bs2 = bs0 <> bs1
            if S.length bs2 >= 4
                 then return bs2
                 else recv4 bs2

-- | Reporting writes to the watchdog of the connection.
watchSend :: ConnWatchdog -> Connection -> Connection
watchSend wd conn =
    conn
        { connSendAll = sending wd . connSendAll conn
        , connSendMany = sending wd . connSendMany conn
        , connSendFile = \fid off len hook hdrs ->
            sending wd $ connSendFile conn fid off len (hook >> txTick wd) hdrs
        }

-- | Set flag FileCloseOnExec flag on a socket (on Unix)
--
-- Copied from: https://github.com/mzero/plush/blob/master/src/Plush/Server/Warp.hs
--
-- @since 3.2.17
setSocketCloseOnExec :: Socket -> IO ()
#if WINDOWS
setSocketCloseOnExec _ = return ()
#else
setSocketCloseOnExec socket = do
#if MIN_VERSION_network(3,0,0)
    fd <- fdSocket socket
#else
    let fd = fdSocket socket
#endif
    F.setFileCloseOnExec $ fromIntegral fd
#endif

gracefulShutdown :: Settings -> Counter -> IO ()
gracefulShutdown set counter = do
    setShuttingDown
    case settingsGracefulShutdownTimeout set of
        Nothing ->
            waitForZero counter
        (Just seconds) ->
            void $ waitForZeroFor counter $ secondsToMicros seconds
  where
    setShuttingDown =
        case settingsServerState set of
            Nothing -> pure ()
            Just ServerState{serverShuttingDown} ->
                writeShuttingDown serverShuttingDown True

data FdExhaustion = NoFdIssue | FdExhausted
    deriving (Eq, Show)

initFdExhaustionRef :: IO (IORef FdExhaustion)
initFdExhaustionRef = newIORef NoFdIssue

-- [FD_EXHAUSTION]
-- No need for "atomic" variants, since this is only used in a tight loop in
-- 'acceptConnection'.
resetFdExhaustion :: IORef FdExhaustion -> IO ()
resetFdExhaustion = flip writeIORef NoFdIssue

setFdExhaustion :: IORef FdExhaustion -> IO ()
setFdExhaustion = flip writeIORef FdExhausted -- [FD_EXHAUSTION]
