{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module HTTP2.ClientSpec (spec) where

import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.ByteString.Builder (Builder, byteString)
import Data.Foldable (for_)
import Data.Maybe
import Data.Traversable (for)
import Data.Word (Word8)
import Network.HTTP.Semantics
import Network.HTTP.Types
import Network.Run.TCP hiding (defaultSettings)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.IO.Unsafe (unsafePerformIO)
import System.Random
import System.Timeout (timeout)
import Test.Hspec

import Network.HTTP2.Client
import qualified Network.HTTP2.Server as S

port :: String
port = show $ unsafePerformIO (randomPort <$> getStdGen)
  where
    randomPort = fst . randomR (43124 :: Int, 44320)

host :: String
host = "127.0.0.1"

spec :: Spec
spec = do
    describe "client" $ do
        it "receives an error if scheme is missing" $
            withServer (runServer defaultServer) $ do
                threadDelay 10000
                runClient "" host (defaultClient []) `shouldThrow` streamError

        it "receives an error if authority is missing" $
            withServer (runServer defaultServer) $ do
                threadDelay 10000
                runClient "http" "" (defaultClient []) `shouldThrow` streamError

        it "receives an error if authority and host are different" $
            withServer (runServer defaultServer) $ do
                threadDelay 10000
                runClient "http" host (defaultClient [("Host", "foo")])
                    `shouldThrow` streamError

        it "does not deadlock (in concurrent setting)" $
            withServer (runServer irresponsiveServer) $ do
                threadDelay 10000
                resultVar <- newEmptyMVar
                runClient "http" "localhost" $ concurrentClient resultVar
                result <- timeout 1000000 $ takeMVar resultVar
                case result of
                    Nothing -> expectationFailure "Exception was not raised"
                    Just (Left ConnectionIsClosed) -> return ()
                    Just (Left err) -> expectationFailure $ "Raise unexpected exception " ++ show err
                    Just (Right ()) -> expectationFailure "Unexpected client termination"

        it "fails a request made after the connection has ended" $
            withServer (runServer defaultServer) $ do
                threadDelay 10000
                go <- newEmptyMVar
                result <- newEmptyMVar
                -- A thread of the user's own, which the connection does not kill.
                runClient "http" "localhost" $ \sendRequest _aux ->
                    void $ forkIO $ do
                        takeMVar go
                        r <- E.try $ sendRequest (requestNoBody methodGet "/" []) $ \_ -> return ()
                        putMVar result r
                putMVar go ()
                r <- timeout 2000000 $ takeMVar result
                case r of
                    Nothing -> expectationFailure "The request waited for ever"
                    Just (Left ConnectionIsClosed) -> return ()
                    Just (Left err) -> expectationFailure $ "Raise unexpected exception " ++ show err
                    Just (Right ()) -> expectationFailure "Answered on an ended connection"

        it "fails a request waiting for a stream when the connection ends" $
            withServer oneStreamServer $ do
                threadDelay 10000
                result <- newEmptyMVar
                runClient "http" "localhost" $ \sendRequest _aux -> do
                    -- The only stream is taken, so the second request waits.
                    _ <- forkIO $
                        sendRequest (requestNoBody methodGet "/never" []) (\_ -> return ())
                            `E.catch` \(E.SomeException _) -> return ()
                    threadDelay 100000
                    void $ forkIO $ do
                        r <- E.try $ sendRequest (requestNoBody methodGet "/" []) $ \_ -> return ()
                        putMVar result r
                    threadDelay 100000
                r <- timeout 2000000 $ takeMVar result
                case r of
                    Nothing -> expectationFailure "The request waited for ever"
                    Just (Left ConnectionIsClosed) -> return ()
                    Just (Left err) -> expectationFailure $ "Raise unexpected exception " ++ show err
                    Just (Right ()) -> expectationFailure "Answered on an ended connection"

        it "resets a malformed response and goes on" $
            -- No :status, a bad one, a pseudo-header field of requests,
            -- and a connection-specific field.
            forM_ ["\0\1a\1b", "\8\5\&200\r\n", "\x88\x84", "\x88\0\x11transfer-encoding\7chunked"] $ \bad ->
                withMalformedServer bad $ \p -> do
                    r <- timeout 2000000 $ runClientTo p $ \sendRequest _aux -> do
                        let status = sendRequest (requestNoBody methodGet "/" []) $ return . responseStatus
                        status `shouldThrow` malformed
                        status
                    r `shouldBe` Just (Just ok200)

        it "refuses PUSH_PROMISE within a field block" $ do
            -- HEADERS, PUSH_PROMISE for stream 2 and CONTINUATION, on
            -- stream 1.
            let frames =
                    "\0\0\1\1\0\0\0\0\1\x88"
                        <> "\0\0\x12\5\4\0\0\0\1\0\0\0\2\x82\x86\x84\x41\9localhost"
                        <> "\0\0\0\9\4\0\0\0\1"
            withServerAnswering frames $ \p -> do
                let request sendRequest _aux =
                        sendRequest (requestNoBody methodGet "/" []) $ return . responseStatus
                timeout 2000000 (runClientTo p request) `shouldThrow` protocolError

        it "accepts PUSH_PROMISE and CONTINUATION" $ do
            -- PUSH_PROMISE for stream 2 with no fragment at all, two
            -- CONTINUATIONs, and the response, on stream 1.
            let frames =
                    "\0\0\4\5\0\0\0\0\1\0\0\0\2"
                        <> "\0\0\3\9\0\0\0\0\1\x82\x86\x84"
                        <> "\0\0\xb\9\4\0\0\0\1\x41\9localhost"
                        <> answerFrame 1 "\x88"
            withServerAnswering frames $ \p -> do
                let request sendRequest _aux =
                        sendRequest (requestNoBody methodGet "/x" []) $ return . responseStatus
                timeout 2000000 (runClientTo p request) `shouldReturn` Just (Just ok200)

        it "gives up a request waiting for the response" $
            withServer (runServer givingUpServer) $ do
                threadDelay 10000
                runClient "http" "localhost" $ \sendRequest _aux -> do
                    giveUp <- deadline 200000
                    let req = requestNoBody methodGet "/never" []
                    r <- sendRequestWith sendRequest req (\_ -> return ()) giveUp
                    r `shouldBe` Left ()
                    -- The connection goes on.
                    sendRequest (requestNoBody methodGet "/" []) $ \rsp ->
                        responseStatus rsp `shouldBe` Just ok200

        it "gives up a request for a pushed response" $ do
            -- PUSH_PROMISE for stream 2, which is never answered.
            withServerAnswering (pushPromise <> answerFrame 1 "\x88") $ \p ->
                runClientTo p $ \sendRequest _aux -> do
                    let get path = requestNoBody methodGet path []
                    sendRequest (get "/x") $ \_ -> return ()
                    giveUp <- deadline 200000
                    r <-
                        timeout 2000000 $
                            sendRequestWith sendRequest (get "/") (\_ -> return ()) giveUp
                    r `shouldBe` Just (Left ())
                    -- The connection goes on.
                    sendRequest (get "/y") $ \rsp ->
                        responseStatus rsp `shouldBe` Just ok200

        it "gives up a request reading a pushed body" $ do
            -- The headers on stream 2 come before the request for it.
            let answer = "\0\0\1\1\4\0\0\0\2\x88"
            withServerAnswering (pushPromise <> answer <> answerFrame 1 "\x88") $ \p ->
                runClientTo p $ \sendRequest _aux -> do
                    let get path = requestNoBody methodGet path []
                    sendRequest (get "/x") $ \_ -> return ()
                    giveUp <- deadline 200000
                    r <-
                        timeout 2000000 $
                            sendRequestWith sendRequest (get "/") (void . getResponseBodyChunk) giveUp
                    r `shouldBe` Just (Left ())

        it "gives up a request reading the body" $
            withServer (runServer givingUpServer) $ do
                threadDelay 10000
                runClient "http" "localhost" $ \sendRequest _aux -> do
                    giveUp <- deadline 200000
                    let req = requestNoBody methodGet "/stall" []
                    let readTwice rsp = do
                            _ <- getResponseBodyChunk rsp
                            getResponseBodyChunk rsp
                    r <- sendRequestWith sendRequest req readTwice giveUp
                    r `shouldBe` Left ()

        it "gives up a connection with runWith" $
            withServer (runServer givingUpServer) $ do
                threadDelay 10000
                giveUp <- deadline 200000
                r <- timeout 3000000 $ runTCPClient host port $ \s ->
                    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                        runWith
                            defaultClientConfig
                            conf
                            ( \sendRequest _aux ->
                                sendRequest (requestNoBody methodGet "/never" []) $ \_ -> return ()
                            )
                            giveUp
                r `shouldBe` Just (Left ())

        it "reports a connection the server resets as ConnectionIsReset" $
            withResettingServer $ \p -> do
                r <- E.try $ runClientTo p (defaultClient [])
                case r of
                    Left ConnectionIsReset -> return ()
                    _ -> expectationFailure $ "Unexpected result: " ++ show r

        it "respects max concurrent streams setting" $
            withServer (runServer irresponsiveServer) $ do
                threadDelay 10000
                let maxConc = fromJust $ maxConcurrentStreams defaultSettings

                resultVars <- runClient "http" "localhost" $ \sendReq aux -> do
                    replicateM ((maxConc + 1) :: Int) $ do
                        resultVar <- newEmptyMVar
                        concurrentClient resultVar sendReq aux
                        pure resultVar

                let acceptedRequestVars = take maxConc resultVars
                acceptedResults <- for acceptedRequestVars (timeout 1000000 . takeMVar)
                for_ acceptedResults $ \case
                    Nothing -> expectationFailure "Exception was not raised"
                    Just (Left ConnectionIsClosed) -> return ()
                    Just (Left err) -> expectationFailure $ "Raise unexpected exception " ++ show err
                    Just (Right ()) -> expectationFailure "Unexpected client termination"

                -- The one over the limit waited for a stream until the
                -- connection ended, and is failed then rather than left waiting.
                let waitingRequestVars = drop maxConc resultVars
                waitingResults <- for waitingRequestVars (timeout 1000000 . takeMVar)
                for_ waitingResults $ \case
                    Nothing -> expectationFailure "The request waited for ever"
                    Just (Left ConnectionIsClosed) -> return ()
                    Just (Left err) -> expectationFailure $ "Raise unexpected exception " ++ show err
                    Just (Right ()) -> expectationFailure "Unexpected client termination"

runServer :: S.Server -> ServerSettings -> IO ()
runServer = runServerWith S.defaultServerConfig

runServerWith :: S.ServerConfig -> S.Server -> ServerSettings -> IO ()
runServerWith sconf server set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 4096)
            freeSimpleConfig
            (\conf -> S.run sconf conf server)

-- | 'givingUpServer' allowing one stream at a time.
oneStreamServer :: ServerSettings -> IO ()
oneStreamServer = runServerWith sconf givingUpServer
  where
    sconf =
        S.defaultServerConfig
            { S.settings = (S.settings S.defaultServerConfig){maxConcurrentStreams = Just 1}
            }

defaultServer :: S.Server
defaultServer _req _aux sendResponse = sendResponse responseHello []

irresponsiveServer :: S.Server
irresponsiveServer _req _aux _sendResponse = do
    forever $ threadDelay 10000000

-- | Never answering @/never@, stalling the body of @/stall@ after a chunk.
givingUpServer :: S.Server
givingUpServer req _aux sendResponse = case S.requestPath req of
    Just "/never" -> forever $ threadDelay 10000000
    Just "/stall" -> do
        sendResponse (S.responseStreaming ok200 [] stall) []
        forever $ threadDelay 10000000
    _ -> sendResponse responseHello []
  where
    stall :: (Builder -> IO ()) -> IO () -> IO ()
    stall write flush = do
        write (byteString "x")
        flush
        threadDelay 100000000

-- | Succeeding once the microseconds have passed.
deadline :: Int -> IO (STM ())
deadline us = (\late -> readTVar late >>= check) <$> registerDelay us

responseHello :: S.Response
responseHello = S.responseBuilder ok200 header body
  where
    header = [("Content-Type", "text/plain")]
    body = byteString "Hello, world!\n"

runClient :: Scheme -> Authority -> Client a -> IO a
runClient = runClientWith port

runClientTo :: String -> Client a -> IO a
runClientTo p = runClientWith p "http" "localhost"

runClientWith :: String -> Scheme -> Authority -> Client a -> IO a
runClientWith p sc au client = runTCPClient host p runHTTP2Client
  where
    cliconf = defaultClientConfig{scheme = sc, authority = au}
    runHTTP2Client s =
        E.bracket
            (allocSimpleConfig s 4096)
            freeSimpleConfig
            ( \conf -> run cliconf conf $ \sendRequest ->
                client sendRequest
            )

defaultClient :: RequestHeaders -> Client ()
defaultClient hd sendRequest _aux = do
    let req = requestNoBody methodGet "/" hd
    sendRequest req $ \rsp -> do
        responseStatus rsp `shouldBe` Just ok200
        fmap statusMessage (responseStatus rsp) `shouldBe` Just "OK"

concurrentClient :: MVar (Either HTTP2Error ()) -> Client ()
concurrentClient resultVar sendRequest _aux = do
    let req = requestNoBody methodGet "/" []
    void $ forkIO $ do
        result <- E.try $ sendRequest req $ \_rsp -> return ()
        putMVar resultVar result
    threadDelay 10000

-- | A malformed request is a stream error (RFC 9113 section 8.1.1), so the
-- server resets that stream and the connection carries on.  The client learns
-- of it through the stream it was waiting on, as 'StreamResetIsReceived'.
--
-- This used to also admit 'ConnectionErrorIsReceived', from back when the
-- server escalated every stream error to the connection and answered one bad
-- request by hanging up on all of them.
streamError :: Selector HTTP2Error
streamError StreamResetIsReceived{} = True
streamError _ = False

-- | A response we have reset for being malformed.
malformed :: Selector HTTP2Error
malformed (StreamErrorIsSent ProtocolError 1 _) = True
malformed _ = False

-- | A connection error of ours.
protocolError :: Selector HTTP2Error
protocolError (ConnectionErrorIsSent ProtocolError _ _) = True
protocolError _ = False

-- | A server which answers stream 1 with the field block, and stream 3
--   with 200.
withMalformedServer :: ByteString -> (String -> IO a) -> IO a
withMalformedServer = withServerAnswering . answerFrame 1

-- | HEADERS with END_STREAM and END_HEADERS.
answerFrame :: Word8 -> ByteString -> ByteString
answerFrame sid blk =
    B.pack [0, 0, fromIntegral $ B.length blk, 1, 5, 0, 0, 0, sid] <> blk

-- | GET \/ for stream 2, promised on stream 1.
pushPromise :: ByteString
pushPromise = "\0\0\x12\5\4\0\0\0\1\0\0\0\2\x82\x86\x84\x41\9localhost"

-- | A server which answers stream 1 with the octets, and stream 3 with 200.
withServerAnswering :: ByteString -> (String -> IO a) -> IO a
withServerAnswering answer1 action =
    E.bracket listenLocal NS.close $ \ls -> do
        p <- NS.socketPort ls
        _ <- forkIO $ E.bracket (fst <$> NS.accept ls) NS.close $ \s -> do
            NSB.sendAll s "\0\0\0\4\0\0\0\0\0" -- an empty SETTINGS
            waitRequest s 1 ""
            NSB.sendAll s answer1
            void $ E.try @E.IOException $ do
                waitRequest s 3 ""
                NSB.sendAll s $ answerFrame 3 "\x88"
                void $ NSB.recv s 4096
        action $ show p
  where
    -- The type, the flags and the stream identifier of HEADERS.
    headers sid = "\1\5\0\0\0" <> B.singleton sid
    waitRequest s sid acc
        | headers sid `B.isInfixOf` acc = return ()
        | otherwise = do
            bs <- NSB.recv s 4096
            unless (B.null bs) $ waitRequest s sid $ acc <> bs

-- | A server which answers the client's SETTINGS and then resets the
--   connection, as one killed in the middle of a request does.
withResettingServer :: (String -> IO a) -> IO a
withResettingServer action =
    E.bracket listenLocal NS.close $ \ls -> do
        p <- NS.socketPort ls
        _ <- forkIO $ do
            (s, _) <- NS.accept ls
            _ <- NSB.recv s 4096
            NSB.sendAll s "\0\0\0\4\0\0\0\0\0" -- an empty SETTINGS
            threadDelay 100000
            NS.setSockOpt s NS.Linger (NS.StructLinger 1 0)
            NS.close s
        action $ show p

listenLocal :: IO NS.Socket
listenLocal = do
    ls <- NS.socket NS.AF_INET NS.Stream NS.defaultProtocol
    NS.bind ls $ NS.SockAddrInet 0 $ NS.tupleToHostAddress (127, 0, 0, 1)
    NS.listen ls 1
    return ls

-- | Running a test server for the duration of the action, then telling it
--   to stop.  'killThread' is no good here: it does not reach a thread
--   blocked in @accept@ on Windows, where the call is a safe foreign one,
--   so the whole suite used to hang on the first of these.
withServer :: (ServerSettings -> IO ()) -> IO a -> IO a
withServer runIt action = do
    stopVar <- newEmptyMVar
    done <- newEmptyMVar
    let set = defaultServerSettings{settingsInstallShutdownHandler = putMVar stopVar, settingsClose = \s -> NS.unsafeGracefulClose s 5000}
    _ <- forkIO $ runIt set `E.finally` putMVar done ()
    action `E.finally` do
        join $ takeMVar stopVar
        takeMVar done
