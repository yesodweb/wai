{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module Network.Wai.Handler.Warp.Types where

import Control.Concurrent.STM (STM, TVar)
import qualified Control.Exception as E
import qualified Data.ByteString as S
import Data.IORef (IORef, writeIORef, newIORef, readIORef)
#ifdef MIN_VERSION_crypton_x509
import Data.X509
#endif
import Foreign.ForeignPtr (ForeignPtr)
import Network.Socket (SockAddr)
import Network.Socket.BufferPool
import System.Posix.Types (Fd)
import qualified System.TimeManager as T

import qualified Network.Wai.Handler.Warp.Date as D
import qualified Network.Wai.Handler.Warp.FdCache as F
import qualified Network.Wai.Handler.Warp.FileInfoCache as I
import Network.Wai.Handler.Warp.Imports
import Network.Wai.Handler.Warp.Watchdog (ConnWatchdog)

----------------------------------------------------------------

-- | TCP port number.
type Port = Int

----------------------------------------------------------------

-- | The type for header value used with 'HeaderName'.
type HeaderValue = ByteString

----------------------------------------------------------------

-- | Error types for bad 'Request'.
data InvalidRequest
    = NotEnoughLines [String]
    | BadFirstLine String
    | NonHttp
    | IncompleteHeaders
    | ConnectionClosedByPeer
    | OverLargeHeader
    | BadProxyHeader String
    | -- | Since 3.3.22
      PayloadTooLarge
    | -- | Since 3.3.22
      RequestHeaderFieldsTooLarge
    | -- | A transfer coding warp does not implement. Since 3.4.17
      UnsupportedTransferEncoding
    | -- | The length of the request body cannot be determined
      --   reliably, so no reading of it can be trusted. Since 3.4.17
      AmbiguousBodyLength
    | -- | CR or NUL inside a header field line, which one reader
      --   takes for a line terminator where another reads data.
      --   Since 3.4.17
      BadHeaderLine
    | -- | A header field name which is not a token, which hides the
      --   field from one reader but not another.
      --   Since 3.4.17
      BadFieldName ByteString
    | -- | A chunked request body that does not keep to the framing
      --   RFC 9112 gives it. Since 3.4.17
      BadChunkedBody
    | -- | No @Host@ in a HTTP\/1.1 request, or more than one, which
      --   a router and this server may read differently.
      --   Since 3.4.18
      BadHost
    deriving (Eq)

instance Show InvalidRequest where
    show (NotEnoughLines xs) = "Warp: Incomplete request headers, received: " ++ show xs
    show (BadFirstLine s) = "Warp: Invalid first line of request: " ++ show s
    show NonHttp = "Warp: Request line specified a non-HTTP request"
    show IncompleteHeaders = "Warp: Request headers did not finish transmission"
    show ConnectionClosedByPeer = "Warp: Client closed connection prematurely"
    show OverLargeHeader =
        "Warp: Request headers too large, possible memory attack detected. Closing connection."
    show (BadProxyHeader s) = "Warp: Invalid PROXY protocol header: " ++ show s
    show RequestHeaderFieldsTooLarge = "Request header fields too large"
    show PayloadTooLarge = "Payload too large"
    show UnsupportedTransferEncoding = "Warp: Unsupported transfer coding"
    show AmbiguousBodyLength = "Warp: Ambiguous request body length"
    show BadHeaderLine = "Warp: CR or NUL in a header field line"
    show (BadFieldName n) = "Warp: Invalid header field name: " ++ show n
    show BadChunkedBody = "Warp: Malformed chunked request body"
    show BadHost = "Warp: Missing or repeated Host"

instance E.Exception InvalidRequest

----------------------------------------------------------------

-- | Exception thrown if something goes wrong while in the midst of
-- sending a response, since the status code can't be altered at that
-- point.
--
-- Used to determine whether keeping the HTTP1.1 connection / HTTP2 stream alive is safe
-- or irrecoverable.
newtype ExceptionInsideResponseBody = ExceptionInsideResponseBody E.SomeException
    deriving (Show)

instance E.Exception ExceptionInsideResponseBody

----------------------------------------------------------------

-- | Data type to abstract file identifiers.
--   On Unix, a file descriptor would be specified to make use of
--   the file descriptor cache.
--
-- @since 3.1.0
data FileId = FileId
    { fileIdPath :: FilePath
    , fileIdFd :: Maybe Fd
    }

-- |  fileid, offset, length, hook action, HTTP headers
--
-- @since 3.1.0
type SendFile = FileId -> Integer -> Integer -> IO () -> [ByteString] -> IO ()

-- | A write buffer of a specified size
-- containing bytes and a way to free the buffer.
data WriteBuffer = WriteBuffer
    { bufBuffer :: Buffer
    , bufFPtr :: ForeignPtr Word8
    -- ^ A finalizer-free 'ForeignPtr' wrapping 'bufBuffer', cached so that
    -- flushing does not allocate a fresh wrapper on every call. The buffer
    -- is freed via 'bufFree', never via this 'ForeignPtr'.
    , bufSize :: !BufSize
    -- ^ The size of the write buffer.
    , bufFree :: IO ()
    -- ^ Free the allocated buffer. Warp guarantees it will only be
    -- called once, and no other functions will be called after it.
    }

type RecvBuf = Buffer -> BufSize -> IO Bool

-- | Data type to manipulate IO actions for connections.
--   This is used to abstract IO actions for plain HTTP and HTTP over TLS.
data Connection = Connection
    { connSendMany :: [ByteString] -> IO ()
    -- ^ This is not used at this moment.
    , connSendAll :: ByteString -> IO ()
    -- ^ The sending function.
    , connSendFile :: SendFile
    -- ^ The sending function for files in HTTP/1.1.
    , connClose :: IO ()
    -- ^ The connection closing function. Warp guarantees it will only be
    -- called once. Other functions (like 'connRecv') may be called after
    -- 'connClose' is called.
    , connRecv :: Recv
    -- ^ The connection receiving function. This returns "" for EOF or exceptions.
    , connRecvBuf :: RecvBuf
    -- ^ Obsoleted.
    , connWriteBuffer :: IORef WriteBuffer
    -- ^ Reference to a write buffer. When during sending of a 'Builder'
    -- response it's detected the current 'WriteBuffer' is too small it will be
    -- freed and a new bigger buffer will be created and written to this
    -- reference.
    , connHTTP2 :: IORef Bool
    -- ^ Is this connection HTTP/2?
    , connMySockAddr :: SockAddr
    }

-- | What warp keeps about a connection, beside the 'Connection' itself.
--
-- Warp makes this before it runs the connection maker and hands it to it.
-- A maker which talks to the peer -- one that performs a TLS handshake,
-- say -- is therefore supervised like the rest of the connection, rather
-- than having to protect itself. It also leaves 'Connection' as the
-- interface a maker provides and nothing besides.
--
-- @since 3.5.0
data ConnContext = ConnContext
    { connWatchdog :: ConnWatchdog
    -- ^ The timeout supervisor of this connection, created with
    -- 'Network.Wai.Handler.Warp.Internal.newConnContext'. 'connRecv'
    -- should throw 'T.TimeoutThread' once it times out; see
    -- 'Network.Wai.Handler.Warp.Internal.makeWatchedRecv'.
    , connAppsInProgress :: TVar Int
    -- ^ Amount of apps currently in progress on this connection.
    --
    -- /HTTP2 can handle more than one request concurrently/
    , connSendGiveUp :: TVar (STM ())
    -- ^ What a send of this connection gives up on: warp's watchdog to
    -- begin with, the http2 library's once an HTTP\/2 connection is handed
    -- to it, and a short deadline while the connection closes. A
    -- connection maker which sends with network's @sendAllWith@ on this,
    -- throwing 'T.TimeoutThread' when it gives up, is never left blocked
    -- in a send.
    , connRecvGiveUp :: TVar (STM ())
    -- ^ The 'STM' action which a receive of the connection gives up on:
    -- @retry@ at first, and the action of the http2 library after an
    -- HTTP\/2 connection is handed over to the library.
    -- 'Network.Wai.Handler.Warp.Internal.makeWatchedRecv' reads
    -- 'connRecvGiveUp', and throws 'RecvGivenUp' when the action fires; the
    -- 'connRecv' of the connection then returns the end of input.
    , connHandedOver :: TVar Bool
    -- ^ Whether the connection has been handed over to the http2 library,
    -- which drains the connection with GOAWAY when the server shuts down.
    -- After the handover, a receive no longer stops on the shutdown, as a
    -- receive does for HTTP\/1.1.
    }

-- This function isn't used nor exported...
getConnHTTP2 :: Connection -> IO Bool
getConnHTTP2 = readIORef . connHTTP2

-- This doesn't need to be "atomic", since it is only really used for
-- determining how long to wait before closing the socket in 'socketConnection'.
setConnHTTP2 :: Connection -> Bool -> IO ()
setConnHTTP2 = writeIORef . connHTTP2

----------------------------------------------------------------

data InternalInfo = InternalInfo
    { timeoutManager :: T.Manager
    , getDate :: IO D.GMTDate
    , getFd :: FilePath -> IO (Maybe F.Fd, F.Refresh)
    , getFileInfo :: FilePath -> IO I.FileInfo
    }

----------------------------------------------------------------

-- | Type for input streaming.
--
-- /Caveat: a 'Source' is meant to be used in one thread only./
data Source = Source !(IORef ByteString) !(IO ByteString)

mkSource :: IO ByteString -> IO Source
mkSource func = do
    ref <- newIORef S.empty
    return $! Source ref func

-- | Caveats from 'Source' apply.
readSource :: Source -> IO ByteString
readSource (Source ref func) = do
    bs <- readIORef ref
    if S.null bs
        then func
        else do
            writeIORef ref S.empty
            return bs

-- | Read from a Source, ignoring any leftovers.
--
-- /Caveats from 'Source' apply./
readSource' :: Source -> IO ByteString
readSource' (Source _ func) = func

-- | Caveats from 'Source' apply.
leftoverSource :: Source -> ByteString -> IO ()
leftoverSource (Source ref _) = writeIORef ref

readLeftoverSource :: Source -> IO ByteString
readLeftoverSource (Source ref _) = readIORef ref

----------------------------------------------------------------

-- | Thrown by 'Network.Wai.Handler.Warp.Internal.makeWatchedRecv' when the
-- shutdown or 'connRecvGiveUp' stops a receive.  'RecvGivenUp' is not an
-- 'IOException', so that a TLS backend does not take 'RecvGivenUp' for
-- the peer's EOF, and can still send close_notify.
--
-- @since 3.5.0
data RecvGivenUp = RecvGivenUp deriving (Show)

instance E.Exception RecvGivenUp

-- | What a connection maker gives warp for an accepted connection: how to
-- make the connection, and how to close the accepted socket without
-- making the connection.  warp calls exactly one of the two, once:
-- 'makeConnection' on the thread serving the connection, after which
-- warp calls 'connClose' in the end, or 'abandonConnection' when the
-- thread never runs, because the fork fails or the server stops first.
-- A connection maker which fails before returning a t'ConnMaker' must
-- close the accepted socket by itself, and so must 'makeConnection'
-- when 'makeConnection' fails.
--
-- @since 3.5.0
data ConnMaker = ConnMaker
    { makeConnection :: ConnContext -> IO (Connection, Transport)
    , abandonConnection :: IO ()
    }

-- | What kind of transport is used for this connection?
data Transport
    = -- | Plain channel: TCP
      TCP
    | TLS
        { tlsMajorVersion :: Int
        , tlsMinorVersion :: Int
        , tlsNegotiatedProtocol :: Maybe ByteString
        -- ^ The result of Application Layer Protocol Negociation in RFC 7301
        , tlsChiperID :: Word16
        -- ^ Encrypted channel: TLS or SSL
#ifdef MIN_VERSION_crypton_x509
        , tlsClientCertificate :: Maybe CertificateChain
#endif
        }
    | QUIC
        { quicNegotiatedProtocol :: Maybe ByteString
        , quicChiperID :: Word16
#ifdef MIN_VERSION_crypton_x509
        , quicClientCertificate :: Maybe CertificateChain
#endif
        }

isTransportSecure :: Transport -> Bool
isTransportSecure TCP = False
isTransportSecure _ = True

isTransportQUIC :: Transport -> Bool
isTransportQUIC QUIC{} = True
isTransportQUIC _ = False

#ifdef MIN_VERSION_crypton_x509
getTransportClientCertificate :: Transport -> Maybe CertificateChain
getTransportClientCertificate TCP              = Nothing
getTransportClientCertificate (TLS _ _ _ _ cc) = cc
getTransportClientCertificate (QUIC _ _ cc)    = cc
#endif
