{-# LANGUAGE CPP #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

module Network.Wai.Handler.Warp.Settings where

import Control.Concurrent.STM (STM)
import Control.Exception (SomeException (..), fromException, throw)
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as C8
import Data.Streaming.Network (HostPreference)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Exts (fork#)
import GHC.IO (IO (IO), unsafeUnmask)
import GHC.IO.Exception (IOErrorType (..))
import qualified Network.HTTP.Types as H
import qualified Network.HTTP2.Client as H2C
import Network.Socket (SockAddr, Socket, accept)
import Network.Wai
import System.IO (stderr)
import System.IO.Error (ioeGetErrorType)
import System.TimeManager

import Network.Wai.Handler.Warp.Counter (Counter, getCount, newCounter, getCountSTM)
import Network.Wai.Handler.Warp.Imports
import Network.Wai.Handler.Warp.ShuttingDown (
    ShuttingDown,
    newShuttingDown,
    readShuttingDown,
    readShuttingDownSTM,
 )
import Network.Wai.Handler.Warp.Types
#if WINDOWS
import Network.Wai.Handler.Warp.Windows (windowsThreadBlockHack)
#endif

#ifdef INCLUDE_WARP_VERSION
import Data.Version (showVersion)
import qualified Paths_warp
#endif

-- | Report a worker exception with the address captured for that connection.
-- An optional callback preserves the existing exception observer's meaning:
-- setting the ordinary observer later still changes the default fallback.
-- No shared peer state or synthetic Request is needed (#1113).
onConnectionException :: Settings -> SockAddr -> SomeException -> IO ()
onConnectionException settings address =
    case settingsOnConnectionException settings of
        Just report -> report address
        Nothing -> settingsOnException settings Nothing

-- | Various Warp server settings. This is purposely kept as an abstract data
-- type so that new settings can be added without breaking backwards
-- compatibility. In order to create a 'Settings' value, use 'defaultSettings'
-- and the various \'set\' functions to modify individual fields. For example:
--
-- > setTimeout 20 defaultSettings
--
-- Durations in 'Settings' are in seconds.
data Settings = Settings
    { settingsPort :: Port
    -- ^ Port to listen on. Default value: 3000
    , settingsHost :: HostPreference
    -- ^ Default value: HostIPv4
    , settingsOnException :: Maybe Request -> SomeException -> IO ()
    -- ^ What to do with exceptions thrown by either the application or server. Default: ignore server-generated exceptions (see 'InvalidRequest') and print application-generated applications to stderr.
    , settingsOnConnectionException :: Maybe (SockAddr -> SomeException -> IO ())
    -- ^ Optional observer for exceptions escaping a connection worker. Nothing
    -- delegates to settingsOnException with no request, preserving its defaults.
    , settingsOnExceptionResponse :: SomeException -> Response
    -- ^ A function to create `Response` when an exception occurs.
    --
    -- Default: 500, text/plain, \"Something went wrong\"
    --
    -- @since 2.0.3
    , settingsOnOpen :: SockAddr -> IO Bool
    -- ^ What to do when a connection is open. When 'False' is returned, the connection is closed immediately. Otherwise, the connection is going on. Default: always returns 'True'.
    , settingsOnClose :: SockAddr -> IO ()
    -- ^ What to do when a connection is close. Default: do nothing.
    , settingsTimeout :: Int
    -- ^ Timeout value in seconds. Default value: 30
    , settingsManager :: Maybe Manager
    -- ^ Deprecated since version 3.5.0: only 'settingsTimeout' is used
    -- for time-outs. A manager given here is only passed on in
    -- 'InternalInfo'. Default is 'Nothing'
    , settingsFdCacheDuration :: Int
    -- ^ Cache duration time of file descriptors in seconds. 0 means that the cache mechanism is not used. Default value: 0
    , settingsFileInfoCacheDuration :: Int
    -- ^ Cache duration time of file information in seconds. 0 means that the cache mechanism is not used. Default value: 0
    , settingsBeforeMainLoop :: IO ()
    -- ^ Code to run after the listening socket is ready but before entering
    -- the main event loop. Useful for signaling to tests that they can start
    -- running, or to drop permissions after binding to a restricted port.
    --
    -- Default: do nothing.
    --
    -- @since 1.3.6
    , settingsFork :: ((forall a. IO a -> IO a) -> IO ()) -> IO ()
    -- ^ Code to fork a new thread to accept a connection.
    --
    -- This may be useful if you need OS bound threads, or if
    -- you wish to develop an alternative threading model.
    --
    -- Default: 'defaultFork'
    --
    -- @since 3.0.4
    , settingsAccept :: Socket -> IO (Socket, SockAddr)
    -- ^ Ignored since 3.5.0, a breaking change: see
    -- 'Network.Wai.Handler.Warp.setAccept' for what to use instead.
    --
    -- @since 3.3.24
    , settingsNoParsePath :: Bool
    -- ^ Perform no parsing on the rawPathInfo.
    --
    -- This is useful for writing HTTP proxies.
    --
    -- Default: False
    --
    -- @since 2.0.3
    , settingsInstallShutdownHandler :: IO () -> IO ()
    -- ^ An action to install a handler (e.g. Unix signal handler)
    -- to stop the server.
    -- The first argument is an action which stops the server: it stops
    -- accepting, after which warp closes the listening socket itself and
    -- shuts the live connections down gracefully.  It is not an action
    -- which closes the listening socket, and should not be used as one.
    --
    -- Default: no action
    --
    -- @since 3.0.1
    , settingsServerName :: ByteString
    -- ^ Default server name if application does not set one.
    --
    -- @since 3.0.2
    , settingsMaximumBodyFlush :: Maybe Int
    -- ^ See @setMaximumBodyFlush@.
    --
    -- @since 3.0.3
    , settingsProxyProtocol :: ProxyProtocol
    -- ^ Specify usage of the PROXY protocol.
    --
    -- @since 3.0.5
    , settingsSlowlorisSize :: Int
    -- ^ Size of bytes read to prevent Slowloris protection. Default value: 2048
    --
    -- @since 3.1.2
    , settingsHTTP2Enabled :: Bool
    -- ^ Whether to enable HTTP2 ALPN/upgrades. Default: True
    --
    -- @since 3.1.7
    , settingsLogger :: Request -> H.Status -> Maybe Integer -> IO ()
    -- ^ A log function. Default: no action.
    --
    -- @settingsLogger req status mSentBytes@
    --
    -- /N.B. @Maybe Integer@ is the concrete bytes of the message body/
    -- /after all the headers have been sent. This is 'Nothing' when/
    -- /'responseRaw' is used. (e.g. when using websockets)/
    --
    -- @since 3.1.10
    , settingsServerPushLogger :: Request -> ByteString -> Integer -> IO ()
    -- ^ A HTTP/2 server push log function. Default: no action.
    --
    -- @since 3.2.7
    , settingsGracefulShutdownTimeout :: Maybe Int
    -- ^ An optional timeout to limit the time (in seconds) waiting for
    -- a graceful shutdown of the web server.  After the timeout, warp kills
    -- the remaining connections and waits up to two more seconds for the
    -- killed threads to finish.
    --
    -- @since 3.2.8
    , settingsGracefulCloseTimeout1 :: Int
    -- ^ A timeout to limit the time (in milliseconds) waiting for
    -- FIN for HTTP/1.x. 0 means uses immediate close.
    -- Default: 0.
    --
    -- @since 3.3.5
    , settingsGracefulCloseTimeout2 :: Int
    -- ^ A timeout to limit the time (in milliseconds) waiting for
    -- FIN for HTTP/2. 0 means uses immediate close.
    -- Default: 2000.
    --
    -- @since 3.3.5
    , settingsMaxTotalHeaderLength :: Int
    -- ^ Determines the maximum header size that Warp will tolerate when using HTTP/1.x.
    --
    -- @since 3.3.8
    , settingsAltSvc :: Maybe ByteString
    -- ^ Specify the header value of Alternative Services (AltSvc:).
    --
    -- Default: Nothing
    --
    -- @since 3.3.11
    , settingsMaxBuilderResponseBufferSize :: Int
    -- ^ Determines the maxium buffer size when sending `Builder` responses
    -- (See `responseBuilder`).
    --
    -- When sending a builder response warp uses a 16 KiB buffer to write the
    -- builder to. When that buffer is too small to fit the builder warp will
    -- free it and create a new one that will fit the builder.
    --
    -- To protect against allocating too large a buffer warp will error if the
    -- builder requires more than this maximum.
    --
    -- Default: 1049_000_000 = 1 MiB.
    --
    -- @since 3.3.22
    , settingsConnectionCounter :: Maybe Counter
    -- ^ A counter for tracking open connections.
    -- Use 'makeSettingsAndCounter' to create settings with a counter,
    -- then use 'getCount' on the returned 'Counter' to read the current value.
    --
    -- Default: 'Nothing' (warp creates an internal counter)
    --
    -- /DEPRECATED in favor of 'settingsServerState'/
    --
    -- @since 3.4.11
    , settingsServerState :: Maybe ServerState
    -- ^ Internal read-only server state.
    -- Use 'makeSettingsAndServerState' to gain access to the state of the server.
    -- Using functions like 'currentOpenConnections' or 'currentShuttingDownState'
    -- to gain insight into the current state of the server.
    --
    -- Default: 'Nothing' (warp creates its own internal state)
    --
    -- @since 3.4.13
    , settingsUnsafeClose :: Bool
    -- ^ Whether to close connections with network's 'unsafeClose' and
    -- 'unsafeGracefulClose', which skip the IO manager.  Use this only if
    -- no thread uses a connection's socket after warp closes it, which
    -- 'responseRaw' applications cannot always promise.
    --
    -- Default: 'False'.
    --
    -- @since 3.4.21
    }

{-# DEPRECATED settingsAccept "warp ignores the accept action; use runSettingsConnectionMaker or runSettingsConnectionMakerSecureWith instead (see the documentation of setAccept)" #-}

-- | Specify usage of the PROXY protocol.
data ProxyProtocol
    = -- | See @setProxyProtocolNone@.
      ProxyProtocolNone
    | -- | See @setProxyProtocolRequired@.
      ProxyProtocolRequired
    | -- | See @setProxyProtocolOptional@.
      ProxyProtocolOptional

-- | Internal read-only state of the server
--
-- @since 3.4.13
data ServerState = ServerState
    { serverConnectionCounter :: Counter
    , serverShuttingDown :: ShuttingDown
    }

-- | Takes 'Settings' and either returns the 'ServerState'
-- that was already in there, or creates a new 'ServerState'.
--
-- The returned 'Settings' will always contain a 'ServerState'.
--
-- This makes it idempotent if care is taken that the @oldSettings@
-- are not used after using this function.
--
-- @since 3.4.13
makeServerState :: Settings -> IO (ServerState, Settings)
makeServerState oldSettings =
    case settingsServerState oldSettings of
        Just serverState -> pure (serverState, oldSettings)
        Nothing -> do
            serverState <- newServerState
            let counter = serverConnectionCounter serverState
            pure
                ( serverState
                , oldSettings
                    { settingsServerState = Just serverState
                    , settingsConnectionCounter = Just counter
                    }
                )

-- | Initialize a 'ServerState'
--
-- @since 3.4.13
newServerState :: IO ServerState
newServerState = do
    counter <- newCounter
    shuttingDown <- newShuttingDown
    pure
        ServerState
            { serverConnectionCounter = counter
            , serverShuttingDown = shuttingDown
            }

-- | Get the currently open connections of the server.
--
-- Connections are considered "open" the moment they are accepted by the socket.
--
-- @since 3.4.13
currentOpenConnections :: ServerState -> IO Int
currentOpenConnections = getCount . serverConnectionCounter

-- | Get the currently open connections of the server in an 'STM' transaction.
--
-- Connections are considered "open" the moment they are accepted by the socket.
--
-- @since 3.4.13
currentOpenConnectionsSTM :: ServerState -> STM Int
currentOpenConnectionsSTM = getCountSTM . serverConnectionCounter

-- | Check if the server is currently shutting down.
--
-- > False: Server is not shutting down
-- > True:  Server is shutting down or has shut down.
--
-- @since 3.4.13
currentShuttingDownState :: ServerState -> IO Bool
currentShuttingDownState = readShuttingDown . serverShuttingDown

-- | Check if the server is currently shutting down in an 'STM' transaction.
--
-- (This way you can have a thread wait for server shutdown with 'Control.Concurrent.STM.retry')
--
-- > False: Server is not shutting down
-- > True:  Server is shutting down or has shut down.
--
-- @since 3.4.13
currentShuttingDownStateSTM :: ServerState -> STM Bool
currentShuttingDownStateSTM = readShuttingDownSTM . serverShuttingDown

-- | Whether the server of the 'Settings' is shutting down.
-- (will always return 'False' when the 'Settings' has no 'ServerState')
isShuttingDown :: Settings -> IO Bool
isShuttingDown = maybe (return False) currentShuttingDownState . settingsServerState

-- | The default settings for the Warp server. See the individual settings for
-- the default value.
defaultSettings :: Settings
defaultSettings =
    Settings
        { settingsPort = 3000
        , settingsHost = "*4"
        , settingsOnException = defaultOnException
        , settingsOnConnectionException = Nothing
        , settingsOnExceptionResponse = defaultOnExceptionResponse
        , settingsOnOpen = const $ return True
        , settingsOnClose = const $ return ()
        , settingsTimeout = 30
        , settingsManager = Nothing
        , settingsFdCacheDuration = 0
        , settingsFileInfoCacheDuration = 0
        , settingsBeforeMainLoop = return ()
        , settingsFork = defaultFork
        , settingsAccept = defaultAccept
        , settingsNoParsePath = False
        , settingsInstallShutdownHandler = const $ return ()
        , settingsServerName = C8.pack $ "Warp/" ++ warpVersion
        , settingsMaximumBodyFlush = Just 8192
        , settingsProxyProtocol = ProxyProtocolNone
        , settingsSlowlorisSize = 2048
        , settingsHTTP2Enabled = True
        , settingsLogger = \_ _ _ -> return ()
        , settingsServerPushLogger = \_ _ _ -> return ()
        , settingsGracefulShutdownTimeout = Nothing
        , settingsGracefulCloseTimeout1 = 0
        , settingsGracefulCloseTimeout2 = 2000
        , settingsMaxTotalHeaderLength = 50 * 1024
        , settingsAltSvc = Nothing
        , settingsMaxBuilderResponseBufferSize = 1049000000
        , settingsConnectionCounter = Nothing
        , settingsServerState = Nothing
        , settingsUnsafeClose = False
        }

-- | Create 'defaultSettings' with a connection counter.
-- Use 'getCount' on the returned 'Counter' to check open connections.
--
-- /DEPRECATED in favor of 'makeSettingsAndServerState'/
--
-- @since 3.4.11
makeSettingsAndCounter :: IO (Counter, Settings)
makeSettingsAndCounter = do
    (serverState, settings) <- makeSettingsAndServerState
    pure (serverConnectionCounter serverState, settings)

-- | Create 'defaultSettings' with a 'ServerState'.
-- Use functions like 'currentOpenConnections' and 'currentShuttingDownState'
-- to gain insight into the state of the server.
--
-- @since 3.4.13
makeSettingsAndServerState :: IO (ServerState, Settings)
makeSettingsAndServerState = makeServerState defaultSettings

-- | Apply the logic provided by 'defaultOnException' to determine if an
-- exception should be shown or not. The goal is to hide exceptions which occur
-- under the normal course of the web server running.
--
-- @since 2.1.3
defaultShouldDisplayException :: SomeException -> Bool
defaultShouldDisplayException se
    | Just (_ :: InvalidRequest) <- fromException se = False
    | Just (ioeGetErrorType -> et) <- fromException se
    , et == ResourceVanished || et == InvalidArgument =
        False
    | isAsyncException se = False
    -- 'RecvGivenUp' thrown out of a user's connection maker: the shutdown
    -- or the timeout stopped a receive.
    | Just RecvGivenUp <- fromException se = False
    -- An HTTP/2 peer which goes away, resets or falls silent.  An exception
    -- wrapped in 'H2C.BadThingHappen' is judged as the inner exception.
    | Just (e :: H2C.HTTP2Error) <- fromException se = case e of
        H2C.ConnectionIsClosed -> False
        H2C.ConnectionIsTimeout -> False
        H2C.ConnectionIsReset -> False
        H2C.BadThingHappen e' -> defaultShouldDisplayException e'
        _ -> True
    | otherwise = True

-- | Printing an exception to standard error
--   if `defaultShouldDisplayException` returns `True`.
--
-- @since: 3.1.0
defaultOnException :: Maybe Request -> SomeException -> IO ()
defaultOnException _ e =
    when (defaultShouldDisplayException e) $
        TIO.hPutStrLn stderr $
            T.pack $
                show e

-- | Sending 400 for bad requests.
--   Sending 500 for internal server errors.
-- @since: 3.1.0
--   Sending 413 for too large payload.
--   Sending 431 for too large headers.
-- @since 3.2.27
--   Sending 501 for an unsupported transfer coding.
-- @since 3.4.17
defaultOnExceptionResponse :: SomeException -> Response
defaultOnExceptionResponse e
    | isAsyncException e = throw e
    | Just PayloadTooLarge <- fromException e =
        responseLBS
            H.status413
            [(H.hContentType, "text/plain; charset=utf-8")]
            "Payload too large"
    | Just RequestHeaderFieldsTooLarge <- fromException e =
        responseLBS
            H.status431
            [(H.hContentType, "text/plain; charset=utf-8")]
            "Request header fields too large"
    | Just UnsupportedTransferEncoding <- fromException e =
        responseLBS
            H.notImplemented501
            [(H.hContentType, "text/plain; charset=utf-8")]
            "Unsupported transfer coding"
    | Just (_ :: InvalidRequest) <- fromException e =
        responseLBS
            H.badRequest400
            [(H.hContentType, "text/plain; charset=utf-8")]
            "Bad Request"
    | otherwise =
        responseLBS
            H.internalServerError500
            [(H.hContentType, "text/plain; charset=utf-8")]
            "Something went wrong"

-- | Exception handler for the debugging purpose.
--   500, text/plain, a showed exception.
--
-- @since: 2.0.3.2
exceptionResponseForDebug :: SomeException -> Response
exceptionResponseForDebug e =
    responseBuilder
        H.internalServerError500
        [(H.hContentType, "text/plain; charset=utf-8")]
        $ "Exception: " <> Builder.stringUtf8 (show e)

-- | Similar to @forkIOWithUnmask@, but does not set up the default exception handler.
--
-- @since Warp will always install its own exception handler in forked threads, this provides
-- a minor optimization.
--
-- For inspiration of this function, see @rawForkIO@ in the @async@ package.
--
-- @since 3.3.17
defaultFork :: ((forall a. IO a -> IO a) -> IO ()) -> IO ()
defaultFork io =
    IO $ \s0 ->
#if __GLASGOW_HASKELL__ >= 904
        case io unsafeUnmask of
            IO io' ->
                case fork# io' s0 of
                    (# s1, _tid #) -> (# s1, () #)
#else
        case fork# (io unsafeUnmask) s0 of
            (# s1, _tid #) -> (# s1, () #)
#endif

-- | Standard "accept" call for a listening socket.
--
-- @since 3.3.24
defaultAccept :: Socket -> IO (Socket, SockAddr)
defaultAccept =
#if WINDOWS
    windowsThreadBlockHack . accept
#else
    accept
#endif

-- | The version of Warp.
warpVersion :: String
warpVersion =
#ifdef INCLUDE_WARP_VERSION
  showVersion Paths_warp.version
#else
  "unknown"
#endif

-- | Converts seconds to microseconds, clamped to 'maxBound': on 32 bits,
-- the product overflows past about 35 minutes.  Zero or negative seconds
-- give 0.
secondsToMicros :: Int -> Int
secondsToMicros seconds
    | seconds <= 0 = 0
    | seconds >= maxBound `div` 1_000_000 = maxBound
    | otherwise = seconds * 1_000_000
