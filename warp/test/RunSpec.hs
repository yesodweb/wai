{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module RunSpec (main, spec, withApp, withAppWithin, MySocket, msWrite, msRead, withMySocket) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM
import Control.Exception (IOException, bracket, onException, try)
import qualified Control.Exception as E
import Control.Monad (forM_, join, replicateM_, unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as S
import Data.ByteString.Builder (byteString)
import qualified Data.ByteString.Char8 as S8
import qualified Data.ByteString.Lazy as L
import qualified Data.IORef as I
import Data.Streaming.Network (bindPortTCP, getSocketTCP, safeRecv)
import Network.HTTP.Types
import Network.Socket
import Network.Socket.ByteString (sendAll)
import Network.Wai hiding (responseHeaders)
import Network.Wai.Handler.Warp hiding (Counter)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Test.Hspec

import HTTP

main :: IO ()
main = hspec spec

type Counter = I.IORef (Either String Int)
type CounterApplication = Counter -> Application

data MySocket = MySocket
    { msSocket :: !Socket
    , msBuffer :: !(I.IORef ByteString)
    }

msWrite :: MySocket -> ByteString -> IO ()
msWrite = sendAll . msSocket

msRead :: MySocket -> Int -> IO ByteString
msRead (MySocket s ref) expected = do
    bs <- I.readIORef ref
    inner (bs :) (S.length bs)
  where
    inner front total =
        case compare total expected of
            EQ -> do
                I.writeIORef ref mempty
                pure $ S.concat $ front []
            GT -> do
                let bs = S.concat $ front []
                    (x, y) = S.splitAt expected bs
                I.writeIORef ref y
                pure x
            LT -> do
                bs <- safeRecv s 4096
                if S.null bs
                    then do
                        I.writeIORef ref mempty
                        pure $ S.concat $ front []
                    else inner (front . (bs :)) (total + S.length bs)

msClose :: MySocket -> IO ()
msClose = Network.Socket.close . msSocket

connectTo :: Int -> IO MySocket
connectTo port = do
    s <- fst <$> getSocketTCP "127.0.0.1" port
    ref <- I.newIORef mempty
    return
        MySocket
            { msSocket = s
            , msBuffer = ref
            }

withMySocket :: (MySocket -> IO a) -> Int -> IO a
withMySocket body port = bracket (connectTo port) msClose body

incr :: MonadIO m => Counter -> m ()
incr icount = liftIO $ I.atomicModifyIORef icount $ \ecount ->
    ( case ecount of
        Left s -> Left s
        Right i -> Right $ i + 1
    , ()
    )

err :: (MonadIO m, Show a) => Counter -> a -> m ()
err icount msg = liftIO $ I.writeIORef icount $ Left $ show msg

readBody :: CounterApplication
readBody icount req f = do
    body <- consumeBody $ getRequestBodyChunk req
    case () of
        ()
            | pathInfo req == ["hello"] && L.fromChunks body /= "Hello" ->
                err icount ("Invalid hello" :: String, body)
            | requestMethod req == "GET" && L.fromChunks body /= "" ->
                err icount ("Invalid GET" :: String, body)
            | requestMethod req `notElem` ["GET", "POST"] ->
                err icount ("Invalid request method (readBody)" :: String, requestMethod req)
            | otherwise -> incr icount
    f $ responseLBS status200 [] "Read the body"

ignoreBody :: CounterApplication
ignoreBody icount req f = do
    if requestMethod req `elem` ["GET", "POST"]
        then incr icount
        else err icount ("Invalid request method" :: String, requestMethod req)
    f $ responseLBS status200 [] "Ignored the body"

doubleConnect :: CounterApplication
doubleConnect icount req f = do
    _ <- consumeBody $ getRequestBodyChunk req
    _ <- consumeBody $ getRequestBodyChunk req
    incr icount
    f $ responseLBS status200 [] "double connect"

nextPort :: I.IORef Int
nextPort = unsafePerformIO $ I.newIORef 5000
{-# NOINLINE nextPort #-}

getPort :: IO Int
getPort = do
    port <- I.atomicModifyIORef nextPort $ \p -> (p + 1, p)
    esocket <- try $ bindPortTCP port "127.0.0.1"
    case esocket of
        Left (_ :: IOException) -> RunSpec.getPort
        Right sock -> do
            close sock
            return port

withApp :: Settings -> Application -> (Int -> IO a) -> IO a
withApp = withAppWithin $ 3 * 1000 * 1000

-- | 'withApp' with a budget of its own.  The watchdog tests wait out a
--   timeout by design and then wait again for the connection to close,
--   which leaves little of the three seconds the others get.
withAppWithin :: Int -> Settings -> Application -> (Int -> IO a) -> IO a
withAppWithin budget settings app f = do
    port <- RunSpec.getPort
    baton <- newEmptyMVar
    let settings' =
            setPort port $
                setHost "127.0.0.1" $
                    setBeforeMainLoop
                        (putMVar baton ())
                        settings
    bracket
        (forkIO $ runSettings settings' app `onException` putMVar baton ())
        killThread
        ( const $ do
            takeMVar baton
            -- use timeout to make sure we don't take too long
            mres <- timeout budget (f port)
            case mres of
                Nothing -> error "Timeout triggered, too slow!"
                Just a -> pure a
        )

runTest
    :: Int
    -- ^ expected number of requests
    -> CounterApplication
    -> [ByteString]
    -- ^ chunks to send
    -> IO ()
runTest expected app chunks = do
    ref <- I.newIORef (Right 0)
    withApp defaultSettings (app ref) $ withMySocket $ \ms -> do
        forM_ chunks $ \chunk -> msWrite ms chunk
        _ <- timeout 100000 $ replicateM_ expected $ msRead ms 4096
        res <- I.readIORef ref
        case res of
            Left s -> error s
            Right i -> i `shouldBe` expected

dummyApp :: Application
dummyApp _ f = f $ responseLBS status200 [] "foo"

runTerminateTest
    :: InvalidRequest
    -> ByteString
    -> IO ()
runTerminateTest expected input = do
    ref <- I.newIORef Nothing
    let onExc _ = I.writeIORef ref . Just
    withApp (setOnException onExc defaultSettings) dummyApp $ withMySocket $ \ms -> do
        msWrite ms input
        msClose ms -- explicitly
        res <- readWhenSet ref
        show res `shouldBe` show (Just expected)

-- | Reads the reference once it holds a value, waiting at most a second:
--   the server sets it after the client has finished.
readWhenSet :: I.IORef (Maybe a) -> IO (Maybe a)
readWhenSet ref = join <$> timeout 1000000 loop
  where
    loop = I.readIORef ref >>= maybe (threadDelay 1000 >> loop) (return . Just)

singleGet :: ByteString
singleGet = "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"

singlePostHello :: ByteString
singlePostHello = "POST /hello HTTP/1.1\r\nHost: localhost\r\nContent-length: 5\r\n\r\nHello"

singleChunkedPostHello :: [ByteString]
singleChunkedPostHello =
    [ "POST /hello HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n"
    , "5\r\nHello\r\n0\r\n\r\n"
    ]

spec :: Spec
spec = do
    describe "non-pipelining" $ do
        it "no body, read" $ runTest 5 readBody $ replicate 5 singleGet
        it "no body, ignore" $ runTest 5 ignoreBody $ replicate 5 singleGet
        it "has body, read" $
            runTest
                2
                readBody
                [ singlePostHello
                , singleGet
                ]
        it "has body, ignore" $
            runTest
                2
                ignoreBody
                [ singlePostHello
                , singleGet
                ]
        it "chunked body, read" $
            runTest 2 readBody $
                singleChunkedPostHello ++ [singleGet]
        it "chunked body, ignore" $
            runTest 2 ignoreBody $
                singleChunkedPostHello ++ [singleGet]
    describe "pipelining" $ do
        it "no body, read" $ runTest 5 readBody [S.concat $ replicate 5 singleGet]
        it "no body, ignore" $ runTest 5 ignoreBody [S.concat $ replicate 5 singleGet]
        it "has body, read" $
            runTest 2 readBody $
                return $
                    S.concat
                        [ singlePostHello
                        , singleGet
                        ]
        it "has body, ignore" $
            runTest 2 ignoreBody $
                return $
                    S.concat
                        [ singlePostHello
                        , singleGet
                        ]
        it "chunked body, read" $
            runTest 2 readBody $
                return $
                    S.concat
                        [ S.concat singleChunkedPostHello
                        , singleGet
                        ]
        it "chunked body, ignore" $
            runTest 2 ignoreBody $
                return $
                    S.concat
                        [ S.concat singleChunkedPostHello
                        , singleGet
                        ]
    describe "no hanging" $ do
        it "has body, read" $
            runTest 1 readBody $
                map S.singleton $
                    S.unpack singlePostHello
        it "double connect" $ runTest 1 doubleConnect [singlePostHello]

    describe "connection termination" $ do
        -- it "ConnectionClosedByPeer" $ runTerminateTest ConnectionClosedByPeer "GET / HTTP/1.1\r\ncontent-length: 10\r\n\r\nhello"
        it "IncompleteHeaders" $ do
            runTerminateTest IncompleteHeaders "GET / HTTP/1.1\r\ncontent-length: 10\r\n\r"
            runTerminateTest IncompleteHeaders "GET / HTTP/1.1\r\ncontent-length: 10\r\n"
            runTerminateTest IncompleteHeaders "GET / HTTP/1.1\r\ncontent-length: 10\r"
            runTerminateTest IncompleteHeaders "GET / HTTP/1.1\r\ncontent-lengt"

    describe "special input" $ do
        let appWithSocket f = do
                iheaders <- I.newIORef []
                let app req respond = do
                        liftIO $ I.writeIORef iheaders $ requestHeaders req
                        respond $ responseLBS status200 [] ""
                withApp defaultSettings app $ withMySocket $ f iheaders

        it "refuses multiline headers" $ do
            appWithSocket $ \iheaders ms -> do
                let input = "GET / HTTP/1.1\r\nfoo:    bar\r\n baz\r\n\tbin\r\n\r\n"
                msWrite ms input
                rsp <- msRead ms 17
                headers <- I.readIORef iheaders
                S8.unpack rsp `shouldContain` "400"
                headers `shouldBe` []
        it "no space between colon and value" $ do
            appWithSocket $ \iheaders ms -> do
                let input = "GET / HTTP/1.1\r\nHost: foo\r\nfoo:bar\r\n\r\n"
                msWrite ms input
                -- The application stores the headers before it responds.
                _ <- msRead ms 17
                headers <- I.readIORef iheaders
                headers `shouldBe` [("Host", "foo"), ("foo", "bar")]
        it "refuses multiline headers split across writes" $ do
            appWithSocket $ \iheaders ms -> do
                msWrite ms "GET / HTTP/1.1\r\nfoo: and\r\n"
                msWrite ms " baz as well\r\n\r\n"
                rsp <- msRead ms 17
                headers <- I.readIORef iheaders
                S8.unpack rsp `shouldContain` "400"
                headers `shouldBe` []

    describe "chunked bodies" $ do
        it "works" $ do
            countVar <- newTVarIO (0 :: Int)
            ifront <- I.newIORef id
            let app req f = do
                    bss <- consumeBody $ getRequestBodyChunk req
                    liftIO $ I.atomicModifyIORef ifront $ \front -> (front . (S.concat bss :), ())
                    atomically $ modifyTVar countVar (+ 1)
                    f $ responseLBS status200 [] ""
            withApp defaultSettings app $ withMySocket $ \ms -> do
                let input =
                        S.concat
                            [ "POST / HTTP/1.1\r\nHost: foo\r\nTransfer-Encoding: Chunked\r\n\r\n"
                            , "c\r\nHello World\n\r\n3\r\nBye\r\n0\r\n\r\n"
                            , "POST / HTTP/1.1\r\nHost: foo\r\nTransfer-Encoding: Chunked\r\n\r\n"
                            , "b\r\nHello World\r\n0\r\n\r\n"
                            ]
                msWrite ms input
                atomically $ do
                    count <- readTVar countVar
                    check $ count == 2
                front <- I.readIORef ifront
                front []
                    `shouldBe` [ "Hello World\nBye"
                               , "Hello World"
                               ]
        it "lots of chunks" $ do
            ifront <- I.newIORef id
            countVar <- newTVarIO (0 :: Int)
            let app req f = do
                    bss <- consumeBody $ getRequestBodyChunk req
                    I.atomicModifyIORef ifront $ \front -> (front . (S.concat bss :), ())
                    atomically $ modifyTVar countVar (+ 1)
                    f $ responseLBS status200 [] ""
            withApp defaultSettings app $ withMySocket $ \ms -> do
                let input =
                        concat $
                            replicate 2 $
                                ["POST / HTTP/1.1\r\nHost: foo\r\nTransfer-Encoding: Chunked\r\n\r\n"]
                                    ++ replicate 50 "5\r\n12345\r\n"
                                    ++ ["0\r\n\r\n"]
                mapM_ (msWrite ms) input
                atomically $ do
                    count <- readTVar countVar
                    check $ count == 2
                front <- I.readIORef ifront
                front [] `shouldBe` replicate 2 (S.concat $ replicate 50 "12345")
#ifndef WINDOWS
        -- For some reason, the following test on Windows causes the socket
        -- to be killed prematurely. Worth investigating in the future if possible.
        --
        -- @
        --   test\RunSpec.hs:362:9:
        --   1) Run, chunked bodies, in chunks
        --        uncaught exception: IOException of type InvalidArgument
        --        Network.Socket.sendBuf: invalid argument (Invalid argument)
        -- @
        it "in chunks" $ do
            ifront <- I.newIORef id
            countVar <- newTVarIO (0 :: Int)
            let app req f = do
                    bss <- consumeBody $ getRequestBodyChunk req
                    liftIO $ I.atomicModifyIORef ifront $ \front -> (front . (S.concat bss :), ())
                    atomically $ modifyTVar countVar (+ 1)
                    f $ responseLBS status200 [] ""
            withApp defaultSettings app $ withMySocket $ \ms -> do
                let input =
                        S.concat
                            [ "POST / HTTP/1.1\r\nHost: foo\r\nTransfer-Encoding: Chunked\r\n\r\n"
                            , "c\r\nHello World\n\r\n3\r\nBye\r\n0\r\n\r\n"
                            , "POST / HTTP/1.1\r\nHost: foo\r\nTransfer-Encoding: Chunked\r\n\r\n"
                            , "b\r\nHello World\r\n0\r\n\r\n"
                            ]
                mapM_ (msWrite ms . S.singleton) $ S.unpack input
                atomically $ do
                    count <- readTVar countVar
                    check $ count == 2
                front <- I.readIORef ifront
                front []
                    `shouldBe` [ "Hello World\nBye"
                               , "Hello World"
                               ]
#endif
        it "timeout in request body" $ do
            ifront <- I.newIORef id
            let app req f = do
                    bss <-
                        consumeBody (getRequestBodyChunk req)
                            `onException` liftIO
                                (I.atomicModifyIORef ifront (\front -> (front . ("consume interrupted" :), ())))
                    liftIO $
                        threadDelay 500000 `E.catch` \e -> do
                            I.atomicModifyIORef
                                ifront
                                ( \front ->
                                    ( front . ((S8.pack $ "threadDelay interrupted: " ++ show e) :)
                                    , ()
                                    )
                                )
                            E.throwIO (e :: E.SomeException)
                    liftIO $ I.atomicModifyIORef ifront $ \front -> (front . (S.concat bss :), ())
                    f $ responseLBS status200 [] ""
            withApp (setTimeout 1 defaultSettings) app $ withMySocket $ \ms -> do
                let bs1 = S.replicate 2048 88
                    bs2 = "This is short"
                    bs = S.append bs1 bs2
                msWrite ms "POST / HTTP/1.1\r\nHost: foo\r\n"
                msWrite ms "content-length: "
                msWrite ms $ S8.pack $ show $ S.length bs
                msWrite ms "\r\n\r\n"
                threadDelay 100000
                msWrite ms bs1
                threadDelay 100000
                msWrite ms bs2
                threadDelay 1000000
                front <- I.readIORef ifront
                S.concat (front []) `shouldBe` bs

    describe "header field values" $ do
        let exchange hdrs = do
                ipaths <- I.newIORef id
                let app req f = do
                        I.atomicModifyIORef ipaths $ \front ->
                            (front . (rawPathInfo req :), ())
                        f $ responseLBS status200 [] ""
                withApp defaultSettings app $ withMySocket $ \ms -> do
                    msWrite ms $
                        S.concat
                            [ "POST / HTTP/1.1\r\nHost: foo\r\n"
                            , hdrs
                            , "\r\nGET /smuggled HTTP/1.1\r\nHost: foo\r\n\r\n"
                            ]
                    rsp <- msRead ms 17
                    ipaths' <- I.readIORef ipaths
                    return (S8.unpack rsp, ipaths' [])
        it "refuses a bare CR" $ do
            -- A recipient which ends a line at the bare CR reads a
            -- Content-Length here, and so reads a body where warp would
            -- read the next request.
            (rsp, paths) <- exchange "X-Foo: a\rContent-Length: 36\r\n"
            rsp `shouldContain` "400"
            paths `shouldNotContain` ["/smuggled"]
        it "refuses a NUL" $ do
            (rsp, paths) <- exchange "X-Foo: a\NULb\r\n"
            rsp `shouldContain` "400"
            paths `shouldNotContain` ["/smuggled"]

    describe "Content-Length framing" $ do
        -- A Content-Length warp reads as no body at all, while whatever
        -- is in front of it reads a body, is a request smuggled onto the
        -- connection: the body is read here as the next request.
        let exchange hdrs = do
                ipaths <- I.newIORef id
                let app req f = do
                        I.atomicModifyIORef ipaths $ \front ->
                            (front . (rawPathInfo req :), ())
                        f $ responseLBS status200 [] ""
                withApp defaultSettings app $ withMySocket $ \ms -> do
                    msWrite ms $
                        S.concat
                            [ "POST / HTTP/1.1\r\nHost: foo\r\n"
                            , hdrs
                            , "\r\nGET /smuggled HTTP/1.1\r\nHost: foo\r\n\r\n"
                            ]
                    rsp <- msRead ms 17
                    ipaths' <- I.readIORef ipaths
                    return (S8.unpack rsp, ipaths' [])
            refuses name hdrs = it name $ do
                (rsp, paths) <- exchange hdrs
                rsp `shouldContain` "400"
                paths `shouldNotContain` ["/smuggled"]
        refuses
            "refuses a Content-Length that is not a number"
            "Content-Length: abc\r\n"
        refuses
            "refuses a Content-Length that overflows"
            "Content-Length: 9223372036854775808\r\n"
        refuses
            "refuses Content-Lengths that disagree"
            "Content-Length: 0\r\nContent-Length: 36\r\n"
        it "accepts Content-Lengths that agree" $ do
            ifront <- I.newIORef id
            let app req f = do
                    bss <- consumeBody $ getRequestBodyChunk req
                    I.atomicModifyIORef ifront $ \front -> (front . (S.concat bss :), ())
                    f $ responseLBS status200 [] ""
            withApp defaultSettings app $ withMySocket $ \ms -> do
                msWrite ms $
                    S.concat
                        [ "POST / HTTP/1.1\r\nHost: foo\r\n"
                        , "Content-Length: 5\r\nContent-Length: 05\r\n\r\n"
                        , "Hello"
                        ]
                _ <- msRead ms 17
                front <- I.readIORef ifront
                front [] `shouldBe` ["Hello"]

    describe "ambiguous body framing" $ do
        -- Each of these frames the body one way for warp and another way
        -- for anything in front of it. Whichever way warp reads them, the
        -- smuggled request must not reach the application.
        let exchange hdrs = do
                ipaths <- I.newIORef id
                let app req f = do
                        I.atomicModifyIORef ipaths $ \front ->
                            (front . (rawPathInfo req :), ())
                        f $ responseLBS status200 [] ""
                withApp defaultSettings app $ withMySocket $ \ms -> do
                    msWrite ms $
                        S.concat
                            [ "POST / HTTP/1.1\r\nHost: foo\r\n"
                            , hdrs
                            , "\r\nGET /smuggled HTTP/1.1\r\nHost: foo\r\n\r\n"
                            ]
                    rsp <- msRead ms 17
                    ipaths' <- I.readIORef ipaths
                    return (S8.unpack rsp, ipaths' [])
            frames name hdrs = it name $ do
                (rsp, paths) <- exchange hdrs
                rsp `shouldContain` "200"
                paths `shouldNotContain` ["/smuggled"]
            refuses name hdrs status = it name $ do
                (rsp, paths) <- exchange hdrs
                rsp `shouldContain` status
                paths `shouldNotContain` ["/smuggled"]
        frames
            "reads a trailing space as part of the chunked coding"
            "Transfer-Encoding: chunked \r\n"
        frames
            "reads a trailing tab as part of the chunked coding"
            "Transfer-Encoding: chunked\t\r\n"
        frames
            "ignores an empty element after the chunked coding"
            "Transfer-Encoding: chunked,\r\n"
        frames
            "ignores an empty element before the chunked coding"
            "Transfer-Encoding: , chunked\r\n"
        refuses
            "refuses a Transfer-Encoding with no coding at all"
            "Transfer-Encoding: ,\r\n"
            "400"
        refuses
            "refuses a coding it cannot decode under chunked"
            "Transfer-Encoding: gzip, chunked\r\n"
            "501"
        refuses
            "refuses chunked that is not the final coding"
            "Transfer-Encoding: chunked, gzip\r\n"
            "400"
        refuses
            "refuses a transfer coding that is not chunked"
            "Transfer-Encoding: identity\r\n"
            "400"
        refuses
            "joins Transfer-Encoding field lines before reading them"
            "Transfer-Encoding: chunked\r\nTransfer-Encoding: identity\r\n"
            "400"
        refuses
            "refuses Content-Length together with Transfer-Encoding"
            "Content-Length: 0\r\nTransfer-Encoding: chunked\r\n"
            "400"
        it "still reads an ordinary chunked body" $ do
            ifront <- I.newIORef id
            let app req f = do
                    bss <- consumeBody $ getRequestBodyChunk req
                    I.atomicModifyIORef ifront $ \front -> (front . (S.concat bss :), ())
                    f $ responseLBS status200 [] ""
            withApp defaultSettings app $ withMySocket $ \ms -> do
                msWrite ms "POST / HTTP/1.1\r\nHost: foo\r\nTransfer-Encoding: chunked \r\n\r\n"
                msWrite ms "b\r\nHello World\r\n0\r\n\r\n"
                _ <- msRead ms 17
                front <- I.readIORef ifront
                front [] `shouldBe` ["Hello World"]

    describe "header field names" $ do
        -- Each of these is refused rather than repaired: a recipient
        -- which repairs it reads a body of 36 bytes, which warp would
        -- read as a request of its own.
        let refuses name hdrs = it name $ do
                ipaths <- I.newIORef id
                let app req f = do
                        I.atomicModifyIORef ipaths $ \front ->
                            (front . (rawPathInfo req :), ())
                        f $ responseLBS status200 [] ""
                withApp defaultSettings app $ withMySocket $ \ms -> do
                    msWrite ms $
                        S.concat
                            [ "POST / HTTP/1.1\r\nHost: foo\r\n"
                            , hdrs
                            , "\r\nGET /smuggled HTTP/1.1\r\nHost: foo\r\n\r\n"
                            ]
                    rsp <- msRead ms 17
                    paths <- I.readIORef ipaths
                    S8.unpack rsp `shouldContain` "400"
                    paths [] `shouldNotContain` ["/smuggled"]
        refuses
            "refuses whitespace between a field name and its colon"
            "Content-Length : 36\r\n"
        refuses
            "refuses a control character in a field name"
            "Content-Length\v: 36\r\n"
        refuses
            "refuses a continuation line"
            "X-Foo: bar\r\n Content-Length: 36\r\n"
        refuses
            "refuses an empty field name"
            ": 36\r\n"

    describe "Host" $ do
        -- A proxy routes on the first Host and the application reads the
        -- last, so a request they can read differently is refused rather
        -- than served to whichever host warp happens to pick.
        let send req = do
                ihosts <- I.newIORef id
                let app r f = do
                        I.atomicModifyIORef ihosts $ \front ->
                            (front . (requestHeaderHost r :), ())
                        f $ responseLBS status200 [] ""
                withApp defaultSettings app $ withMySocket $ \ms -> do
                    msWrite ms req
                    rsp <- msRead ms 17
                    hosts <- I.readIORef ihosts
                    return (S8.unpack rsp, hosts [])
        it "refuses a HTTP/1.1 request without one" $ do
            (rsp, hosts) <- send "GET /nohost HTTP/1.1\r\n\r\n"
            rsp `shouldContain` "400"
            hosts `shouldBe` []
        it "refuses more than one" $ do
            (rsp, hosts) <- send "GET /dup HTTP/1.1\r\nHost: a\r\nHost: b\r\n\r\n"
            rsp `shouldContain` "400"
            hosts `shouldBe` []
        it "serves a HTTP/1.0 request without one" $ do
            (rsp, hosts) <- send "GET /nohost HTTP/1.0\r\n\r\n"
            rsp `shouldContain` "200"
            hosts `shouldBe` [Nothing]

    describe "malformed chunked bodies" $ do
        -- The body is what the client says it is up to the empty line
        -- which ends the trailer section. Each of these used to end the
        -- body early, leaving the rest of it to be read as the next
        -- request on the connection.
        let withChunked body = do
                ipaths <- I.newIORef id
                let app req f = do
                        I.atomicModifyIORef ipaths $ \front ->
                            (front . (rawPathInfo req :), ())
                        _ <- consumeBody $ getRequestBodyChunk req
                        f $ responseLBS status200 [] ""
                withApp defaultSettings app $ withMySocket $ \ms -> do
                    msWrite ms $
                        S.concat
                            [ "POST / HTTP/1.1\r\nHost: foo\r\n"
                            , "Transfer-Encoding: chunked\r\n\r\n"
                            , body
                            ]
                    rsp <- msRead ms 17
                    ipaths' <- I.readIORef ipaths
                    return (S8.unpack rsp, ipaths' [])
            smuggled = "GET /smuggled HTTP/1.1\r\nHost: foo\r\n\r\n"
            refuses name body = it name $ do
                (rsp, paths) <- withChunked body
                rsp `shouldContain` "400"
                paths `shouldNotContain` ["/smuggled"]
        refuses "refuses a chunk size that is not a number" smuggled
        refuses
            "refuses a chunk that is not closed off by CRLF"
            (S.concat ["5\r\nHello", smuggled])
        refuses "refuses a chunk size that overflows" "ffffffffffffffffff\r\n"
        it "refuses a chunk cut short by the end of input" $ do
            -- A chunk promising a hundred bytes with ten sent and nothing
            -- more. The body ended there and the application was handed a
            -- short one as though it were whole: yesodweb/wai#1129.
            ref <- I.newIORef Nothing
            let onExc _ = I.writeIORef ref . Just
                app req f = do
                    _ <- consumeBody $ getRequestBodyChunk req
                    f $ responseLBS status200 [] ""
            withApp (setOnException onExc defaultSettings) app $ withMySocket $ \ms -> do
                msWrite ms $
                    S.concat
                        [ "POST / HTTP/1.1\r\nHost: foo\r\n"
                        , "Transfer-Encoding: chunked\r\n\r\n"
                        , "64\r\n"
                        , S8.pack (replicate 10 'A')
                        ]
                msClose ms
                res <- readWhenSet ref
                show res `shouldBe` show (Just ConnectionClosedByPeer)
        it "reads the trailer section to its end" $ do
            (rsp, paths) <- withChunked $ S.concat ["0\r\nX-Trailer: y\r\n", smuggled]
            rsp `shouldContain` "200"
            paths `shouldBe` ["/"]
        it "reads a chunk size split over several reads" $ do
            ifront <- I.newIORef id
            let app req f = do
                    bss <- consumeBody $ getRequestBodyChunk req
                    I.atomicModifyIORef ifront $ \front -> (front . (S.concat bss :), ())
                    f $ responseLBS status200 [] ""
            withApp defaultSettings app $ withMySocket $ \ms -> do
                msWrite ms "POST / HTTP/1.1\r\nHost: foo\r\nTransfer-Encoding: chunked\r\n\r\n"
                forM_ ["1", "2", "\r\n", S.replicate 0x12 65, "\r\n0\r\n\r\n"] $
                    \piece -> threadDelay 50000 >> msWrite ms piece
                _ <- msRead ms 17
                front <- I.readIORef ifront
                front [] `shouldBe` [S.replicate 0x12 65]

    describe "a refused chunked body" $ do
        -- warp cannot tell where a refused body ends, so it must not read
        -- what follows it as the next request.
        let served handle = do
                ipaths <- I.newIORef id
                let app req f = do
                        I.atomicModifyIORef ipaths $ \front ->
                            (front . (rawPathInfo req :), ())
                        handle req f
                withApp defaultSettings app $ withMySocket $ \ms -> do
                    msWrite ms $
                        S.concat
                            [ "POST / HTTP/1.1\r\nHost: foo\r\n"
                            , "Transfer-Encoding: chunked\r\n\r\n"
                            , "zz\r\n0\r\n\r\n"
                            , "GET /next HTTP/1.1\r\nHost: foo\r\nConnection: close\r\n\r\n"
                            ]
                    rsp <- msRead ms 4096
                    paths <- I.readIORef ipaths
                    return (S8.unpack rsp, paths [])
            consuming req f = do
                _ <- consumeBody $ getRequestBodyChunk req
                f $ responseLBS status200 [] ""
            catching req f = do
                r <- E.try $ consumeBody $ getRequestBodyChunk req
                f $ case r of
                    Left (_ :: InvalidRequest) -> responseLBS status400 [] ""
                    Right _ -> responseLBS status200 [] ""
        it "closes the connection" $ do
            (rsp, paths) <- served consuming
            rsp `shouldContain` "400"
            rsp `shouldContain` "Connection: close"
            paths `shouldBe` ["/"]
        it "closes the connection when the application catches the exception" $ do
            (rsp, paths) <- served catching
            rsp `shouldContain` "400"
            rsp `shouldContain` "Connection: close"
            paths `shouldBe` ["/"]

    describe "raw body" $ do
        it "works" $ do
            let app _req f = do
                    let backup = responseLBS status200 [] "Not raw"
                    f $ flip responseRaw backup $ \src sink -> do
                        let loop = do
                                bs <- src
                                unless (S.null bs) $ do
                                    sink $ doubleBS bs
                                    loop
                        loop
                doubleBS = S.concatMap $ \w -> S.pack [w, w]
            withApp defaultSettings app $ withMySocket $ \ms -> do
                msWrite ms "POST / HTTP/1.1\r\nHost: foo\r\n\r\n12345"
                timeout 100000 (msRead ms 10) `shouldReturn` Just "1122334455"
                msWrite ms "67890"
                timeout 100000 (msRead ms 10) `shouldReturn` Just "6677889900"
    it "only one date and server header" $ do
        let app _ f =
                f $
                    responseLBS
                        status200
                        [ ("server", "server")
                        , ("date", "date")
                        ]
                        ""
            getValues key =
                map snd
                    . filter (\(key', _) -> key == key')
                    . responseHeaders
        withApp defaultSettings app $ \port -> do
            res <- sendGET $ "http://127.0.0.1:" ++ show port
            getValues hServer res `shouldBe` ["server"]
            getValues hDate res `shouldBe` ["date"]

    it "streaming echo #249" $ do
        countVar <- newTVarIO (0 :: Int)
        let app req f = f $ responseStream status200 [] $ \write _ -> do
                let loop = do
                        bs <- getRequestBodyChunk req
                        unless (S.null bs) $ do
                            write $ byteString bs
                            atomically $ modifyTVar countVar (+ 1)
                            loop
                loop
        withApp defaultSettings app $ withMySocket $ \ms -> do
            msWrite ms "POST / HTTP/1.1\r\nHost: foo\r\ntransfer-encoding: chunked\r\n\r\n"
            threadDelay 10000
            msWrite ms "5\r\nhello\r\n0\r\n\r\n"
            atomically $ do
                count <- readTVar countVar
                check $ count >= 1
            bs <- safeRecv (msSocket ms) 4096 -- must not use msRead
            S.takeWhile (/= 13) bs `shouldBe` "HTTP/1.1 200 OK"

    it "streaming response with length" $ do
        let app _ f = f $ responseStream status200 [("content-length", "20")] $ \write _ -> do
                replicateM_ 4 $ write $ byteString "Hello"
        withApp defaultSettings app $ \port -> do
            res <- sendGET $ "http://127.0.0.1:" ++ show port
            responseBody res `shouldBe` "HelloHelloHelloHello"

    describe "setUnsafeClose" $ do
        let app _ f = f $ responseLBS status200 [("content-length", "6")] "unsafe"
            readAll s = do
                bs <- safeRecv s 4096
                if S.null bs then return [] else (bs :) <$> readAll s
            closes tm =
                withApp (setGracefulCloseTimeout1 tm $ setUnsafeClose True defaultSettings) app $
                    withMySocket $ \ms -> do
                        msWrite ms "GET / HTTP/1.1\r\nHost: localhost\r\nconnection: close\r\n\r\n"
                        bs <- S.concat <$> readAll (msSocket ms)
                        S.takeWhile (/= 13) bs `shouldBe` "HTTP/1.1 200 OK"
                        snd (S.breakSubstring "\r\n\r\n" bs) `shouldBe` "\r\n\r\nunsafe"
        it "closes with unsafeClose" $ closes 0
        it "closes with unsafeGracefulClose" $ closes 1000

    describe "head requests" $ do
        let fp = "test/head-response"
        let app req f =
                f $ case pathInfo req of
                    ["builder"] -> responseBuilder status200 [] $ error "should never be evaluated"
                    ["streaming"] -> responseStream status200 [] $ \write _ ->
                        write $ error "should never be evaluated"
                    ["file"] -> responseFile status200 [] fp Nothing
                    _ -> error "invalid path"
        it "builder" $ withApp defaultSettings app $ \port -> do
            res <- sendHEAD $ concat ["http://127.0.0.1:", show port, "/builder"]
            responseBody res `shouldBe` ""
        it "streaming" $ withApp defaultSettings app $ \port -> do
            res <- sendHEAD $ concat ["http://127.0.0.1:", show port, "/streaming"]
            responseBody res `shouldBe` ""
        it "file, no range" $ withApp defaultSettings app $ \port -> do
            bs <- S.readFile fp
            res <- sendHEAD $ concat ["http://127.0.0.1:", show port, "/file"]
            getHeaderValue hContentLength (responseHeaders res)
                `shouldBe` Just (S8.pack $ show $ S.length bs)
        it "file, with range" $ withApp defaultSettings app $ \port -> do
            res <-
                sendHEADwH
                    (concat ["http://127.0.0.1:", show port, "/file"])
                    [(hRange, "bytes=0-1")]
            getHeaderValue hContentLength (responseHeaders res) `shouldBe` Just "2"

consumeBody :: IO ByteString -> IO [ByteString]
consumeBody body =
    loop id
  where
    loop front = do
        bs <- body
        if S.null bs
            then return $ front []
            else loop $ front . (bs :)
