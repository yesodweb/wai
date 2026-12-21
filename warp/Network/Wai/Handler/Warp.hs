{-# LANGUAGE CPP #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -fno-warn-deprecations #-}

---------------------------------------------------------
--
-- Module        : Network.Wai.Handler.Warp
-- Copyright     : Michael Snoyman
-- License       : BSD3
--
-- Maintainer    : Michael Snoyman <michael@snoyman.com>
-- Stability     : Stable
-- Portability   : portable
--
-- A fast, light-weight HTTP server handler for WAI.
--
---------------------------------------------------------

-- | A fast, light-weight HTTP server handler for WAI.
--
-- HTTP\/1.0, HTTP\/1.1 and HTTP\/2 are supported. For HTTP\/2,
-- Warp supports direct and ALPN (in TLS) but not upgrade.
--
-- Note on slowloris timeouts: a watchdog supervises each connection.  The
-- watchdog times out a peer which stops sending a request or stops reading
-- a response, but never an application which is slow to answer.  An
-- application which reads only part of a request body needs to do nothing
-- more; 'pauseTimeout' does nothing and is kept for compatibility.
module Network.Wai.Handler.Warp (
    -- * Run a Warp server

    -- | All of these automatically serve the same 'Application' over HTTP\/1,
    -- HTTP\/1.1, and HTTP\/2.
    run,
    runEnv,
    runSettings,
    runSettingsSocket,

    -- * Settings
    Settings,
    defaultSettings,

    -- ** Setters
    setPort,
    setHost,
    setOnException,
    setOnConnectionException,
    setOnExceptionResponse,
    setOnOpen,
    setOnClose,
    setTimeout,
    setManager,
    setFdCacheDuration,
    setFileInfoCacheDuration,
    setBeforeMainLoop,
    setNoParsePath,
    setInstallShutdownHandler,
    setServerName,
    setMaximumBodyFlush,
    setFork,
    setAccept,
    setProxyProtocolNone,
    setProxyProtocolRequired,
    setProxyProtocolOptional,
    setSlowlorisSize,
    setHTTP2Disabled,
    setLogger,
    setServerPushLogger,
    setGracefulShutdownTimeout,
    setGracefulCloseTimeout1,
    setGracefulCloseTimeout2,
    setMaxTotalHeaderLength,
    setAltSvc,
    setMaxBuilderResponseBufferSize,
    setUnsafeClose,

    -- ** Getters
    getPort,
    getHost,
    getOnOpen,
    getOnClose,
    getOnException,
    getOnConnectionException,
    getGracefulShutdownTimeout,
    getGracefulCloseTimeout1,
    getGracefulCloseTimeout2,
    getOpenConnectionCounter,
    getServerState,
    getUnsafeClose,

    -- ** Internal server state
    --
    -- Creating 'Settings' with insight into the internal state of the server.
    --
    -- When using 'makeSettingsAndServerState', you will receive the 'ServerState'
    -- that will be used by @warp@ so that you can query things like the
    -- 'currentOpenConnections', and 'currentShuttingDownState'.
    ServerState,
    makeSettingsAndServerState,
    currentOpenConnections,
    currentShuttingDownState,

    -- *** STM versions
    currentOpenConnectionsSTM,
    currentShuttingDownStateSTM,

    -- ** Connection counter
    --
    -- /Deprecated in favor of 'ServerState'/
    makeSettingsAndCounter,
    Counter,
    getCount,

    -- ** Exception handler
    defaultOnException,
    defaultShouldDisplayException,

    -- ** Exception response handler
    defaultOnExceptionResponse,
    exceptionResponseForDebug,

    -- * Data types
    HostPreference,
    Port,
    InvalidRequest (..),

    -- * Utilities
    pauseTimeout,
    FileInfo (..),
    getFileInfo,
#ifdef MIN_VERSION_crypton_x509
    clientCertificate,
#endif
    withApplication,
    withApplicationSettings,
    testWithApplication,
    testWithApplicationSettings,
    openFreePort,

    -- * Version
    warpVersion,

    -- * HTTP/2

    -- ** HTTP2 data
    HTTP2Data,
    http2dataPushPromise,
    http2dataTrailers,
    defaultHTTP2Data,
    getHTTP2Data,
    setHTTP2Data,
    modifyHTTP2Data,

    -- ** Push promise
    PushPromise,
    promisedPath,
    promisedFile,
    promisedResponseHeaders,
    promisedWeight,
    defaultPushPromise,
) where

import Data.Streaming.Network (HostPreference)
import qualified Data.Vault.Lazy as Vault
import Control.Exception (SomeException, throwIO)
#ifdef MIN_VERSION_crypton_x509
import Data.X509
#endif
import qualified Network.HTTP.Types as H
import Network.Socket (SockAddr, Socket)
import Network.Wai (Request, Response, vault)
import System.TimeManager

import Network.Wai.Handler.Warp.Counter (Counter, getCount)
import Network.Wai.Handler.Warp.FileInfoCache
import Network.Wai.Handler.Warp.HTTP2.Request (
    getHTTP2Data,
    modifyHTTP2Data,
    setHTTP2Data,
 )
import Network.Wai.Handler.Warp.HTTP2.Types
import Network.Wai.Handler.Warp.Imports
import Network.Wai.Handler.Warp.Request
import Network.Wai.Handler.Warp.Run
import Network.Wai.Handler.Warp.Settings
import Network.Wai.Handler.Warp.Types hiding (getFileInfo)
import Network.Wai.Handler.Warp.WithApplication

-- | Port to listen on. Default value: 3000
--
-- @since 2.1.0
setPort :: Port -> Settings -> Settings
setPort x y = y{settingsPort = x}

-- | Interface to bind to. Default value: HostIPv4
--
-- @since 2.1.0
setHost :: HostPreference -> Settings -> Settings
setHost x y = y{settingsHost = x}

-- | What to do with exceptions thrown by either the application or server.
-- Default: 'defaultOnException'
--
-- @since 2.1.0
setOnException
    :: (Maybe Request -> SomeException -> IO ()) -> Settings -> Settings
setOnException x y = y{settingsOnException = x}

-- | Handle exceptions escaping a connection worker, with the address supplied
-- by its connection source. This includes connection creation (such as a TLS
-- handshake) and cleanup failures, even when no 'Request' exists. For socket
-- listeners this is the accepted TCP peer, before any PROXY protocol rewriting.
--
-- When installed, this handler receives these exceptions instead of the
-- handler configured with 'setOnException'. Request-specific exceptions and
-- accept-loop failures still use that handler. By default, worker exceptions
-- go to that handler too, with 'Nothing' as its @Maybe Request@ argument
-- because no request context is available at this boundary.
--
-- @since 3.4.16
setOnConnectionException :: (SockAddr -> SomeException -> IO ()) -> Settings -> Settings
setOnConnectionException report settings = settings{settingsOnConnectionException = Just report}

-- | A function to create a `Response` when an exception occurs.
-- Default: 'defaultOnExceptionResponse'
--
-- Note that an application can handle its own exceptions without interfering with Warp:
--
-- > myApp :: Application
-- > myApp request respond = innerApp `catch` onError
-- >   where
-- >     onError = respond . response500 request
-- >
-- > response500 :: Request -> SomeException -> Response
-- > response500 req someEx = responseLBS status500 -- ...
--
-- @since 2.1.0
setOnExceptionResponse :: (SomeException -> Response) -> Settings -> Settings
setOnExceptionResponse x y = y{settingsOnExceptionResponse = x}

-- | What to do when a connection is opened. When 'False' is returned, the
-- connection is closed immediately. Otherwise, the connection is going on.
-- Default: always returns 'True'.
--
-- @since 2.1.0
setOnOpen :: (SockAddr -> IO Bool) -> Settings -> Settings
setOnOpen x y = y{settingsOnOpen = x}

-- | What to do when a connection is closed. Default: do nothing.
--
-- @since 2.1.0
setOnClose :: (SockAddr -> IO ()) -> Settings -> Settings
setOnClose x y = y{settingsOnClose = x}

-- | "Slow-loris" timeout in seconds.  warp closes a connection which makes
-- no network progress for the timeout.  The watchdog may notice the
-- timeout up to a quarter of the timeout (at most a second) late.  The
-- timeout applies only to network progress, not to application code.  Zero
-- or less disables the timeout.
--
-- Default value: 30
--
-- @since 2.1.0
setTimeout :: Int -> Settings -> Settings
setTimeout x y = y{settingsTimeout = x}

-- | Deprecated since version 3.5.0: only 'settingsTimeout' is used for
-- time-outs. A manager given here is only passed on in 'InternalInfo'.
--
-- @since 2.1.0
setManager :: Manager -> Settings -> Settings
setManager x y = y{settingsManager = Just x}
{-# DEPRECATED setManager "warp ignores the manager; use setTimeout instead" #-}

-- | Cache duration time of file descriptors in seconds. 0 means that the cache mechanism is not used.
--
-- The FD cache is an optimization that is useful for servers dealing with
-- static files. However, if files are being modified, it can cause incorrect
-- results in some cases. Therefore, we disable it by default. If you know that
-- your files will be static or you prefer performance to file consistency,
-- it's recommended to turn this on; a reasonable value for those cases is 10.
-- Enabling this cache results in drastic performance improvement for file
-- transfers.
--
-- Default value: 0, was previously 10
--
-- @since 3.0.13
setFdCacheDuration :: Int -> Settings -> Settings
setFdCacheDuration x y = y{settingsFdCacheDuration = x}

-- | Cache duration time of file information in seconds. 0 means that the cache mechanism is not used.
--
-- The file information cache is an optimization that is useful for servers dealing with
-- static files. However, if files are being modified, it can cause incorrect
-- results in some cases. Therefore, we disable it by default. If you know that
-- your files will be static or you prefer performance to file consistency,
-- it's recommended to turn this on; a reasonable value for those cases is 10.
-- Enabling this cache results in drastic performance improvement for file
-- transfers.
--
-- Default value: 0
setFileInfoCacheDuration :: Int -> Settings -> Settings
setFileInfoCacheDuration x y = y{settingsFileInfoCacheDuration = x}

-- | Code to run after the listening socket is ready but before entering
-- the main event loop. Useful for signaling to tests that they can start
-- running, or to drop permissions after binding to a restricted port.
--
-- Default: do nothing.
--
-- @since 2.1.0
setBeforeMainLoop :: IO () -> Settings -> Settings
setBeforeMainLoop x y = y{settingsBeforeMainLoop = x}

-- | Perform no parsing on the rawPathInfo.
--
-- This is useful for writing HTTP proxies.
--
-- Default: False
--
-- @since 2.1.0
setNoParsePath :: Bool -> Settings -> Settings
setNoParsePath x y = y{settingsNoParsePath = x}

-- | Get the listening port.
--
-- @since 2.1.1
getPort :: Settings -> Port
getPort = settingsPort

-- | Get the interface to bind to.
--
-- @since 2.1.1
getHost :: Settings -> HostPreference
getHost = settingsHost

-- | Get the action on opening connection.
getOnOpen :: Settings -> SockAddr -> IO Bool
getOnOpen = settingsOnOpen

-- | Get the action on closeing connection.
getOnClose :: Settings -> SockAddr -> IO ()
getOnClose = settingsOnClose

-- | Get the exception handler.
getOnException :: Settings -> Maybe Request -> SomeException -> IO ()
getOnException = settingsOnException

-- | Get the handler installed with 'setOnConnectionException'.
-- If none was installed, the returned function ignores the peer address and
-- calls the handler configured with 'setOnException', passing 'Nothing' as
-- its @Maybe Request@ argument and forwarding the exception.
--
-- @since 3.4.16
getOnConnectionException :: Settings -> SockAddr -> SomeException -> IO ()
getOnConnectionException = onConnectionException

-- | Get the graceful shutdown timeout, in seconds.
--
-- @since 3.2.8
getGracefulShutdownTimeout :: Settings -> Maybe Int
getGracefulShutdownTimeout = settingsGracefulShutdownTimeout

-- | A code to install shutdown handler.
--
-- For instance, this code should set up a UNIX signal
-- handler. The handler should call the first argument,
-- which stops the server, at shutdown.
--
-- What the first argument does is stop the server accepting. Warp then
-- closes the listening socket itself -- so that the port is free for a
-- successor rather than held for as long as the connections take to finish
-- -- and shuts the live connections down gracefully. It is not a \"close the
-- socket\" action and should not be used as one: closing the socket is
-- warp's to do, and when it does it is part of what stopping means.
--
-- Example usage:
--
-- @
-- settings :: IO () -> 'Settings'
-- settings shutdownAction = 'setInstallShutdownHandler' shutdownHandler 'defaultSettings'
--   __where__
--     shutdownHandler stopServer =
--       void $ 'System.Posix.Signals.installHandler' 'System.Posix.Signals.sigTERM' ('System.Posix.Signals.Catch' $ shutdownAction >> stopServer) 'Nothing'
-- @
--
-- Note that by default, the graceful shutdown mode lasts indefinitely
-- (see 'setGracefulShutdownTimeout'). If you install a signal handler as above,
-- upon receiving that signal, the custom shutdown action will run /and/ the
-- requests already being served will be allowed to finish; warp closes idle
-- connections and connections that still need to (further) read the request,
-- when they try to do so.
--
-- You may instead prefer to do one or both of the following:
--
-- * Only wait a finite amount of time for outstanding requests to complete,
--   using 'setGracefulShutdownTimeout'.
-- * Only catch one signal, so the second hard-kills the Warp server, using
--   'System.Posix.Signals.CatchOnce'.
--
-- Default: does not install any code.
--
-- @since 3.0.1
setInstallShutdownHandler :: (IO () -> IO ()) -> Settings -> Settings
setInstallShutdownHandler x y = y{settingsInstallShutdownHandler = x}

-- | Default server name to be sent as the \"Server:\" header
--   if an application does not set one.
--   If an empty string is set, the \"Server:\" header is not sent.
--   This is true even if an application set one.
--
-- @since 3.0.2
setServerName :: ByteString -> Settings -> Settings
setServerName x y = y{settingsServerName = x}

-- | The maximum number of bytes to flush from an unconsumed request body.
--
-- By default, Warp does not flush the request body so that, if a large body is
-- present, the connection is simply terminated instead of wasting time and
-- bandwidth on transmitting it. However, some clients do not deal with that
-- situation well. You can either change this setting to @Nothing@ to flush the
-- entire body in all cases, or in your application ensure that you always
-- consume the entire request body.
--
-- Default: 8192 bytes.
--
-- @since 3.0.3
setMaximumBodyFlush :: Maybe Int -> Settings -> Settings
setMaximumBodyFlush x y
    | Just x' <- x, x' < 0 = error "setMaximumBodyFlush: must be positive"
    | otherwise = y{settingsMaximumBodyFlush = x}

-- | Code to fork a new thread to accept a connection.
--
-- This may be useful if you need OS bound threads, or if
-- you wish to develop an alternative threading model.
--
-- Default: void . forkIOWithUnmask
--
-- @since 3.0.4
setFork
    :: (((forall a. IO a -> IO a) -> IO ()) -> IO ()) -> Settings -> Settings
setFork fork' s = s{settingsFork = fork'}

-- | Code to accept a new connection.
--
-- Ignored since 3.5.0, a breaking change: warp accepts with network's
-- @acceptWith@, which the shutdown can stop while @acceptWith@ waits.  To
-- make connections in another way, run the server with
-- 'runSettingsConnectionMaker' and a connection maker of your own, all
-- from "Network.Wai.Handler.Warp.Internal".  Make the server state first, so
-- that the connections see the shutdown:
--
-- @
-- serve :: Settings -> Socket -> Application -> IO ()
-- serve settings0 listenSock app = do
--     (_, settings) <- 'makeServerState' settings0
--     let getConnMaker = do
--             (s, sa) <- 'Network.Socket.accept' listenSock -- or connect out
--             -- per-connection setup, e.g. setSocketOption s NoDelay 1
--             return (\\cc -> 'socketConnection' settings cc s, sa)
--     'runSettingsConnectionMaker' settings getConnMaker app
-- @
--
-- @serve@ installs no shutdown handler, and stops when the connection
-- maker throws, for example when the listening socket is closed.
--
-- @since 3.3.24
setAccept :: (Socket -> IO (Socket, SockAddr)) -> Settings -> Settings
setAccept accept' s = s{settingsAccept = accept'}
{-# DEPRECATED setAccept "warp ignores the accept action; use runSettingsConnectionMaker or runSettingsConnectionMakerSecureWith instead (see the documentation of setAccept)" #-}

-- | Do not use the PROXY protocol.
--
-- @since 3.0.5
setProxyProtocolNone :: Settings -> Settings
setProxyProtocolNone y = y{settingsProxyProtocol = ProxyProtocolNone}

-- | Require PROXY header.
--
-- This is for cases where a "dumb" TCP/SSL proxy is being used, which cannot
-- add an @X-Forwarded-For@ HTTP header field but has enabled support for the
-- PROXY protocol.
--
-- See <http://www.haproxy.org/download/1.5/doc/proxy-protocol.txt> and
-- <http://docs.aws.amazon.com/ElasticLoadBalancing/latest/DeveloperGuide/TerminologyandKeyConcepts.html#proxy-protocol>.
--
-- Only the human-readable header format (version 1) is supported. The binary
-- header format (version 2) is /not/ supported.
--
-- @since 3.0.5
setProxyProtocolRequired :: Settings -> Settings
setProxyProtocolRequired y = y{settingsProxyProtocol = ProxyProtocolRequired}

-- | Use the PROXY header if it exists, but also accept
-- connections without the header.  See 'setProxyProtocolRequired'.
--
-- WARNING: This is contrary to the PROXY protocol specification and
-- using it can indicate a security problem with your
-- architecture if the web server is directly accessible
-- to the public, since it would allow easy IP address
-- spoofing.  However, it can be useful in some cases,
-- such as if a load balancer health check uses regular
-- HTTP without the PROXY header, but proxied
-- connections /do/ include the PROXY header.
--
-- @since 3.0.5
setProxyProtocolOptional :: Settings -> Settings
setProxyProtocolOptional y = y{settingsProxyProtocol = ProxyProtocolOptional}

-- | Size in bytes read to prevent Slowloris attacks. Default value: 2048
--
-- @since 3.1.2
setSlowlorisSize :: Int -> Settings -> Settings
setSlowlorisSize x y = y{settingsSlowlorisSize = x}

-- | Disable HTTP2.
--
-- @since 3.1.7
setHTTP2Disabled :: Settings -> Settings
setHTTP2Disabled y = y{settingsHTTP2Enabled = False}

-- | Setting a log function.
--
-- @since 3.X.X
setLogger
    :: (Request -> H.Status -> Maybe Integer -> IO ())
    -- ^ request, status, maybe file-size
    -> Settings
    -> Settings
setLogger lgr y = y{settingsLogger = lgr}

-- | Setting a log function for HTTP/2 server push.
--
--   Since: 3.2.7
setServerPushLogger
    :: (Request -> ByteString -> Integer -> IO ())
    -- ^ request, path, file-size
    -> Settings
    -> Settings
setServerPushLogger lgr y = y{settingsServerPushLogger = lgr}

-- | Set the graceful shutdown timeout. A timeout of `Nothing' will
-- wait indefinitely, and a number, if provided, will be treated as seconds
-- to wait for requests to finish.  After the timeout, warp kills the
-- remaining connections and waits up to two more seconds for the killed
-- threads to finish.
--
-- Graceful shutdown mode starts when the action passed to the shutdown
-- handler is called, or when the listening socket is closed; see
-- 'setInstallShutdownHandler' for an example of how this could be done in
-- response to a UNIX signal.  'runSettingsConnection' and the like install
-- no handler: with those functions, graceful shutdown mode starts when the
-- connection maker fails because the socket of the connection maker was
-- closed.
--
-- @since 3.2.8
setGracefulShutdownTimeout
    :: Maybe Int
    -> Settings
    -> Settings
setGracefulShutdownTimeout time y = y{settingsGracefulShutdownTimeout = time}

-- | Set the maximum header size that Warp will tolerate when using HTTP/1.x.
--
-- @since 3.3.8
setMaxTotalHeaderLength :: Int -> Settings -> Settings
setMaxTotalHeaderLength maxTotalHeaderLength settings =
    settings
        { settingsMaxTotalHeaderLength = maxTotalHeaderLength
        }

-- | Setting the header value of Alternative Services (AltSvc:).
--
-- @since 3.3.11
setAltSvc :: ByteString -> Settings -> Settings
setAltSvc altsvc settings = settings{settingsAltSvc = Just altsvc}

-- | Set the maximum buffer size for sending `Builder` responses.
--
-- @since 3.3.22
setMaxBuilderResponseBufferSize :: Int -> Settings -> Settings
setMaxBuilderResponseBufferSize maxRspBufSize settings = settings{settingsMaxBuilderResponseBufferSize = maxRspBufSize}

-- | Close connections with network's 'unsafeClose' and
--   'unsafeGracefulClose'.  See 'settingsUnsafeClose' for when it is safe.
--   Default: 'False'.
--
-- @since 3.4.21
setUnsafeClose :: Bool -> Settings -> Settings
setUnsafeClose x y = y{settingsUnsafeClose = x}

-- | Does nothing since 3.5.0, and is kept for compatibility: the watchdog
-- of 3.5.0 does not time out an application which reads only part of a
-- request body.
--
-- @since 3.0.10
pauseTimeout :: Request -> IO ()
pauseTimeout = fromMaybe (return ()) . Vault.lookup pauseTimeoutKey . vault
{-# DEPRECATED pauseTimeout "does nothing since warp 3.5.0; remove the call" #-}

-- | Getting file information of the target file.
--
--   This function first uses a stat(2) or similar system call
--   to obtain information of the target file, then registers
--   it into the internal cache.
--   From the next time, the information is obtained
--   from the cache. This reduces the overhead to call the system call.
--   The internal cache is refreshed every duration specified by
--   'setFileInfoCacheDuration'.
--
--   This function throws an 'IO' exception if the information is not
--   available. For instance, the target file does not exist.
--   If this function is used an a Request generated by a WAI
--   backend besides Warp, it also throws an 'IO' exception.
--
-- @since 3.1.10
getFileInfo :: Request -> FilePath -> IO FileInfo
getFileInfo =
    fromMaybe (\_ -> throwIO (userError "getFileInfo"))
        . Vault.lookup getFileInfoKey
        . vault

-- | A timeout to limit the time (in milliseconds) waiting for
--   FIN for HTTP/1.x. 0 means uses immediate close.
--   Default: 0.
--
-- @since 3.3.5
setGracefulCloseTimeout1 :: Int -> Settings -> Settings
setGracefulCloseTimeout1 x y = y{settingsGracefulCloseTimeout1 = x}

-- | A timeout to limit the time (in milliseconds) waiting for
--   FIN for HTTP/1.x. 0 means uses immediate close.
--
-- @since 3.3.5
getGracefulCloseTimeout1 :: Settings -> Int
getGracefulCloseTimeout1 = settingsGracefulCloseTimeout1

-- | A timeout to limit the time (in milliseconds) waiting for
--   FIN for HTTP/2. 0 means uses immediate close.
--   Default: 2000.
--
-- @since 3.3.5
setGracefulCloseTimeout2 :: Int -> Settings -> Settings
setGracefulCloseTimeout2 x y = y{settingsGracefulCloseTimeout2 = x}

-- | A timeout to limit the time (in milliseconds) waiting for
--   FIN for HTTP/2. 0 means uses immediate close.
--
-- @since 3.3.5
getGracefulCloseTimeout2 :: Settings -> Int
getGracefulCloseTimeout2 = settingsGracefulCloseTimeout2

-- | Get the connection counter, if one was configured.
-- Use 'getCount' on the returned 'Counter' to read the current value.
--
-- See 'makeSettingsAndCounter' to create settings with a counter.
--
-- /DEPRECATED in favor of 'getServerState'/
--
-- @since 3.4.11
getOpenConnectionCounter :: Settings -> Maybe Counter
getOpenConnectionCounter = settingsConnectionCounter

-- | Get the 'ServerState', if one was configured.
-- Use things like 'currentOpenConnections' and 'currentShuttingDownState' to
-- query information about the current state of the server.
--
-- See 'makeSettingsAndServerState' to create 'Settings' with a 'ServerState'.
--
-- @since 3.4.12
getServerState :: Settings -> Maybe ServerState
getServerState = settingsServerState

-- | Whether connections are closed with network's 'unsafeClose' and
--   'unsafeGracefulClose'.
--
-- @since 3.4.21
getUnsafeClose :: Settings -> Bool
getUnsafeClose = settingsUnsafeClose

#ifdef MIN_VERSION_crypton_x509
-- | Getting information of client certificate.
--
-- @since 3.3.5
clientCertificate :: Request -> Maybe CertificateChain
clientCertificate = join . Vault.lookup getClientCertificateKey . vault
#endif
