{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
-- GHC 9.12 and later (still on master), with -O, compile 'responseInfinite'
-- to a response with no body: 'OutBodyNone' instead of 'OutBodyStreaming'.
-- Full laziness floats the constructor application to a top-level thunk,
-- and that thunk reaches code that switches on the pointer tag without
-- evaluating it: https://gitlab.haskell.org/ghc/ghc/-/work_items/27857
-- The "infinite" stream then ends with its HEADERS, and the MadeYouReset
-- test sometimes sees a stream closed before its reset (#191).
-- 9.10 and earlier are not affected.
{-# OPTIONS_GHC -fno-full-laziness #-}

module HTTP2.ServerSpec (spec) where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM (TVar, atomically, check, newTVarIO, readTVar, writeTVar)
import qualified Control.Exception as E
import Control.Monad
import Crypto.Hash (Context, SHA1)
import qualified Crypto.Hash as CH
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.ByteString.Builder (Builder, byteString)
import qualified Data.ByteString.Char8 as C8
import Data.IORef
import Data.List (sort)
import Data.Maybe (isJust, isNothing)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (plusPtr)
import Network.HTTP.Semantics
import Network.HTTP.Types
import Network.Run.TCP
import Network.Socket
import Network.Socket.ByteString
import System.IO
import System.IO.Unsafe
import System.Random
import System.ThreadManager (KilledByThreadManager (..))
import System.Timeout (timeout)
import Test.Hspec

import Network.HPACK
import Network.HPACK.Internal
import qualified Network.HTTP2.Client as C
import qualified Network.HTTP2.Client.Internal as C
import Network.HTTP2.Frame
import Network.HTTP2.Server
import qualified Network.HTTP2.Server.Internal as S

port :: String
port = show $ unsafePerformIO (randomPort <$> getStdGen)
  where
    randomPort = fst . randomR (43124 :: Int, 44320)

host :: String
host = "127.0.0.1"

spec :: Spec
spec = do
    describe "server" $ do
        it "sends a header block and trailers larger than a frame" $
            -- Both have to go out as HEADERS and CONTINUATION frames and be
            -- put back together on receipt; the requests after them check
            -- that the two ends' HPACK tables still agree.
            withServer runServer $ do
                threadDelay 10000
                r <- timeout 5000000 $ runTCPClient host port $ \s ->
                    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                        C.run C.defaultClientConfig{C.authority = host} conf $ \sendRequest _ -> do
                            sendRequest (C.requestNoBody methodGet "/big" []) $ \rsp -> do
                                getFieldValue (toToken "x-big") (snd (C.responseHeaders rsp))
                                    `shouldBe` Just bigVal
                                let drain = do
                                        bs <- C.getResponseBodyChunk rsp
                                        unless (B.null bs) drain
                                drain
                                mt <- C.getResponseTrailers rsp
                                (mt >>= getFieldValue (toToken "x-big-trailer") . snd)
                                    `shouldBe` Just bigVal
                            -- Same connection: the HPACK state must still agree.
                            forM_ [1 :: Int, 2] $ \_ ->
                                sendRequest (C.requestNoBody methodGet "/" []) $ \rsp ->
                                    C.responseStatus rsp `shouldBe` Just ok200
                r `shouldBe` Just ()

        describe "with a field block of several frames" $ do
            let lim n = defaultServerConfig{settings = (settings defaultServerConfig){maxHeaderListSize = n}}
                asked sconf n = withServer (runServerWith sconf) $ do
                    threadDelay 10000
                    timeout 5000000 $ requestsWithHeader n
                tooBig = connectionError "Header is too big"
            it "takes what is advertised by default" $
                asked defaultServerConfig 65000 `shouldReturn` Just (Just ok200, Just ok200)
            it "closes the connection on a larger one" $
                asked defaultServerConfig 70000 `shouldThrow` tooBig
            it "takes a larger one if the limit is raised" $
                asked (lim $ Just 110000) 100000 `shouldReturn` Just (Just ok200, Just ok200)
            it "still has a limit if it is raised" $
                asked (lim $ Just 110000) 120000 `shouldThrow` tooBig
            it "has the default limit with Nothing" $ do
                asked (lim Nothing) 65000 `shouldReturn` Just (Just ok200, Just ok200)
                asked (lim Nothing) 70000 `shouldThrow` tooBig
            it "resets only the stream over a smaller limit" $
                asked (lim $ Just 20000) 40000 `shouldReturn` Just (Nothing, Just ok200)

        it "handles normal cases" $
            withServer runServer $ do
                threadDelay 10000
                runClient allocSimpleConfig

        it "delivers 103 Early Hints to the client's informational handler" $
            withServer runServer $ do
                threadDelay 10000
                hintsRef <- newIORef []
                runClientEarly hintsRef >>= (`shouldBe` Just ok200)
                hints <- readIORef hintsRef
                map (getFieldValue (toToken "link") . snd) hints
                    `shouldBe` [ Just "</style.css>; rel=preload; as=style"
                               , Just "</app.js>; rel=preload; as=script"
                               ]

        it "should always send the connection preface first" $ do
            prefaceVar <- newEmptyMVar
            withServer (runFakeServer prefaceVar) $ do
                threadDelay 10000
                E.catch (runClient allocSlowPrefaceConfig) ignoreHTTP2Error

            preface <- takeMVar prefaceVar
            preface `shouldBe` connectionPreface

        it "refuses one stream over the limit and keeps the connection" $
            withServer runServerMaxConc1 $ do
                threadDelay 10000
                -- The server announced room for one concurrent stream.  Open
                -- one, reset it, then open two more: the second of those is
                -- the one over the limit.
                --
                -- Two things are on trial.  That the reset gives the slot back
                -- exactly once -- decrementing the count twice, as it used to,
                -- would leave room for both.  And that being over the limit
                -- costs you that stream and not the connection: no GOAWAY.
                frames <-
                    rawExchange
                        [ openStreamFrame 1
                        , encodeFrame (EncodeInfo defaultFlags 1 Nothing) $
                            RSTStreamFrame Cancel
                        , openStreamFrame 3
                        , openStreamFrame 5
                        ]
                [(sid, ec) | (FrameRSTStream, sid, ec) <- resets frames]
                    `shouldBe` [(5, RefusedStream)]
                [() | (FrameGoAway, _, _) <- resets frames] `shouldBe` []

        it "releases a worker whose stream the peer reset" $ do
            doneVar <- newEmptyMVar
            withServer (runServerCancel doneVar) $ do
                threadDelay 10000
                runAttack cancelInFlight
                timeout 1000000 (takeMVar doneVar) `shouldReturn` Just ()

        it "tells a handler waiting on a thread of its own that the peer is gone" $ do
            -- The handler swallows the manager's kill and goes on waiting for
            -- a thread which only the request body can tell, which is what
            -- grapesy does (#231).
            doneVar <- newEmptyMVar
            withServer (runServerWaitingHandler doneVar) $ do
                threadDelay 10000
                openStreamAndDisconnect
                timeout 2000000 (takeMVar doneVar) `shouldReturn` Just True

        it "tells a handler reading the body that the connection ended before killing it" $ do
            doneVar <- newEmptyMVar
            withServer (runServerReadingHandler doneVar) $ do
                threadDelay 10000
                openStreamAndDisconnect
                timeout 2000000 (takeMVar doneVar) `shouldReturn` Just True

        it "survives a padded HEADERS whose padding covers the priority fields" $
            withServer runServer $ do
                threadDelay 10000
                runAttack paddingOverPriority
                    `shouldThrow` connectionError "no room for priority fields"

        it "resets one stream and goes on serving the connection" $
            withServer runServer $ do
                threadDelay 10000
                runStreamErrorClient

        it "resets a stream cancelled with an asynchronous exception and goes on" $
            -- The exception is only the reason for the reset.  The sender
            -- once threw it, which took the whole connection down.
            withServer runServer $ do
                threadDelay 10000
                runAsyncCancelClient

        it "resets a stream whose response body throws" $
            -- The body was ended with END_STREAM all the same, and the client
            -- took what had been sent so far for the whole of it.
            withServer runServer $ do
                threadDelay 10000
                runStreamThrowClient

        it "resets a stream whose response builder throws, and tells the handler" $
            -- The sender reset the stream but did not tell the handler, which
            -- waited in 'sendResponse' until the connection ended.
            withServer runServer $ do
                threadDelay 10000
                runBuilderThrowClient

        it "resets a stream whose request body throws" $
            -- Likewise the other way round: the server took a truncated
            -- request body for a complete one, and answered it.
            withServer runServer $ do
                threadDelay 10000
                runRequestThrowClient

        it "gives back the window of requests interrupted waiting for the response" $
            -- 'timeout' fired while the client waited for the response
            -- headers, and the stream was left open: the 60000 octets of
            -- each response came in and were never given back to the
            -- connection window, so after a few the connection stalled.
            withServer runServer $ do
                threadDelay 10000
                interruptedRequests $ \_ ->
                    C.requestNoBody methodGet "/late-big" []

        it "gives back the window of requests interrupted sending the body" $
            -- Likewise while the request body was still going out: the
            -- stream is idle then, and its reset waits until it is not.
            withServer runServer $ do
                threadDelay 10000
                interruptedRequests $ \_ ->
                    C.requestStreaming methodPost "/big-after-body" [] $ \write flush -> do
                        write "x" >> flush
                        threadDelay 300000

        it "keeps a stream that goes on sending past the timeout" $
            -- The worker's timer was only tickled by reading the request
            -- body, so a response streamed for longer than the timeout was
            -- killed half-way (#173).  The watchdog counts a write that
            -- returns as progress, so the drip keeps the connection.
            withServer runServerShortTimeout $ do
                threadDelay 10000
                runDripClient `shouldReturn` dripChunks

        it "limits the resets a peer can make us send (MadeYouReset)" $
            withServer (runServerWith $ resetLimits 4 4) $ do
                threadDelay 10000
                -- Not through the client library: it would take the
                -- server's first RST_STREAM, on a stream it never opened
                -- itself, for a protocol error of its own.
                timeout 5000000 rapidStreamError
                    `shouldReturn` Just (Just (EnhanceYourCalm, "too many stream errors"))

        it "gives back the slot of a stream both sides streamed on" $
            -- Room for four concurrent streams, so a few slots that are
            -- never given back stop the connection within a few thousand
            -- requests one after another.  Both sides stream with flushes: the receiver used to write back a stream state
            -- it had read before the sender half-closed the stream, undoing
            -- the half-close, so the peer's END_STREAM then left the stream
            -- half-closed instead of closed and in the table for good.
            --
            -- It is a race between the receiver and the sender, so it needs
            -- them running in parallel: on one capability it hardly ever
            -- shows.
            withCapabilities 4 $
                withServer runServerSmallWindow $ do
                    threadDelay 10000
                    done <- newIORef (0 :: Int)
                    r <- timeout 60000000 $ runTCPClient host port $ \s -> do
                        -- Fifty small writes each way per request: without
                        -- this, Nagle and delayed ACKs can hold each one up.
                        setSocketOption s NoDelay 1
                        E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                            C.run C.defaultClientConfig{C.authority = host} conf $ \sendRequest _ ->
                                forM_ [1 .. 2000 :: Int] $ \_ -> do
                                    let req = C.requestStreaming methodPost "/both" [] $ \write flush ->
                                            replicateM_ 50 $ write (byteString (C8.replicate 50 'a')) >> flush
                                    sendRequest req $ \rsp -> do
                                        let drain n = do
                                                bs <- C.getResponseBodyChunk rsp
                                                if B.null bs then return n else drain (n + B.length bs)
                                        drain 0 `shouldReturn` 2500
                                    modifyIORef' done (+ 1)
                    -- How far it got tells a hang from a slow run.
                    n <- readIORef done
                    when (isNothing r) $
                        expectationFailure $
                            "timed out after " ++ show n ++ " of 2000 requests"

        it "accepts a content-length on a response with no content" $
            -- RFC 9113, section 8.1.1: the response to HEAD, 204 and 304 can
            -- carry a non-zero content-length without content.  The client
            -- used to take each of these for a malformed response.
            withServer runServer $ do
                threadDelay 10000
                runTCPClient host port $ \s ->
                    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                        C.run C.defaultClientConfig{C.authority = host} conf $ \sendRequest _ -> do
                            let noContent method path =
                                    sendRequest (C.requestNoBody method path []) $ \rsp -> do
                                        C.responseStatus rsp `shouldSatisfy` isJust
                                        C.getResponseBodyChunk rsp `shouldReturn` ""
                            noContent methodHead "/"
                            noContent methodHead "/data"
                            noContent methodGet "/not-modified"
                            -- A response that is meant to have content still
                            -- has to match its content-length.
                            sendRequest (C.requestNoBody methodGet "/no-content" []) (const $ return ())
                                `shouldThrow` malformedResponse

        it "does not open a stream for a PRIORITY frame" $
            -- Over a raw socket, as the client library does not send
            -- PRIORITY.  The server allows 64 concurrent streams; each of
            -- these PRIORITY frames used to open one and hold its slot,
            -- so the request after them was refused.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 idlePriority `shouldReturn` Just (Just "HEADERS")

        it "closes the connection when SETTINGS overflow a stream's window" $
            -- RFC 9113, section 6.9.2: a connection error of type
            -- FLOW_CONTROL_ERROR.  The overflow is found in the sender,
            -- which used to stop on it without a word, leaving the
            -- connection open and silent.
            withServer runServer $ do
                threadDelay 10000
                -- A connection error: GOAWAY, with no RST_STREAM before it.
                timeout 5000000 settingsOverflow
                    `shouldReturn` Just (False, Just FlowControlError)

        it "accepts empty trailers" $
            -- A HEADERS frame with END_STREAM and an empty field block ends
            -- the body with no trailer fields.  The empty block used to be
            -- taken for a truncated one: COMPRESSION_ERROR, and the
            -- connection closed.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 emptyTrailers `shouldReturn` Just (Just "HEADERS")

        it "checks a padded body against its content-length" $
            -- Padding is not content (RFC 9113, section 6.1).  It used to
            -- be counted into the body's length, so a padded body that
            -- matched its content-length was reset as one that did not.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 paddedBody `shouldReturn` Just (Just "DATA 4")

        it "gives the padding of a body back to the windows" $
            -- 2000 DATA frames of one octet of content and 255 of padding:
            -- about twice the stream's window.  The padding used to be
            -- charged and never given back, so a peer keeping to the
            -- windows stalled, and one that did not, like this one, broke
            -- the stream's limit and had the connection closed.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 paddingWindow `shouldReturn` Just (Just "DATA 2000")

        it "gives DATA it refuses back to the connection window" $
            -- DATA on a stream the peer has half-closed is a stream error
            -- (RFC 9113, section 5.1), but it still counts against the
            -- connection window (section 6.9).  It used to be left out, so
            -- the peer's view of that window shrank for good.  With a
            -- window of 65535, the refused 16384 octets and the 16384 of
            -- the next request make up the half that is given back.
            withServer runServerSmallConnWindow $ do
                threadDelay 10000
                timeout 5000000 refusedData `shouldReturn` Just (Just (32768, "16384"))

        it "goes on sending requests after one fails before it is queued" $
            -- The file of this requestFile does not exist, so the request
            -- fails after its stream id is taken and before it is queued.
            -- Requests are queued in stream id order, so every one after it
            -- used to wait for its turn for ever.
            withServer runServer $ do
                threadDelay 10000
                r <- timeout 5000000 $ runTCPClient host port $ \s ->
                    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                        C.run C.defaultClientConfig{C.authority = host} conf $ \sendRequest _ -> do
                            let missing =
                                    C.requestFile methodPost "/echo" [] $
                                        FileSpec "test/no-such-file" 0 10
                            failed <- E.try $ sendRequest missing (const $ return ())
                            either (const True) (const False) (failed :: Either E.SomeException ())
                                `shouldBe` True
                            replicateM_ 3 $
                                sendRequest (C.requestNoBody methodGet "/" []) $ \rsp ->
                                    C.responseStatus rsp `shouldBe` Just ok200
                r `shouldBe` Just ()

        it "answers without a push when the peer has no room for one" $
            -- SETTINGS_MAX_CONCURRENT_STREAMS of 0 is how a peer can refuse
            -- pushes (RFC 9113, section 8.4).  The push of /push-pp used to
            -- wait for room for ever, and the response to /push with it.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 pushNoRoom `shouldReturn` Just (Just "HEADERS")

        it "frees the stream of a response the client did not read to the end" $
            -- /endless never ends.  Each request here reads one chunk of it
            -- and is done, by returning or by throwing.  Its stream used to
            -- stay open, holding one of the server's 64 slots, with what the
            -- server sent never given back to the connection window: the
            -- 65th request waited for a slot for ever.  Now each is reset,
            -- 70 in a burst, which takes a server allowing more resets a
            -- second than the default.
            withServer runServerManyResets $ do
                threadDelay 10000
                r <- timeout 10000000 $ runTCPClient host port $ \s ->
                    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                        C.run C.defaultClientConfig{C.authority = host} conf $ \sendRequest _ -> do
                            forM_ [1 .. 70 :: Int] $ \i -> do
                                let abandon rsp = do
                                        _ <- C.getResponseBodyChunk rsp
                                        when (even i) $ E.throwIO $ userError "done with it"
                                r <- E.try $ sendRequest (C.requestNoBody methodGet "/endless" []) abandon
                                either (\e -> const (return ()) (e :: E.IOException)) return r
                            sendRequest (C.requestNoBody methodGet "/" []) $ \rsp ->
                                C.responseStatus rsp `shouldBe` Just ok200
                r `shouldBe` Just ()

        it "goes on when pushes nobody asks for fill the connection window" $
            -- Each /push-big comes with a push of 20000 octets that is never
            -- asked for.  With a connection window of 65535, the fourth push
            -- used to find it used up by the first three, unread, and the
            -- connection stalled, the responses to /push-big with it.
            withServer runServer $ do
                threadDelay 10000
                let cconf =
                        C.defaultClientConfig
                            { C.authority = host
                            , C.connectionWindowSize = defaultWindowSize
                            }
                r <- timeout 5000000 $ runTCPClient host port $ \s ->
                    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                        C.run cconf conf $ \sendRequest _ ->
                            replicateM_ 10 $
                                sendRequest (C.requestNoBody methodGet "/push-big" []) $ \rsp -> do
                                    C.responseStatus rsp `shouldBe` Just ok200
                                    let body = do
                                            bs <- C.getResponseBodyChunk rsp
                                            unless (B.null bs) body
                                    body
                r `shouldBe` Just ()

        it "counts streams whose handlers are running in its GOAWAY" $
            -- RFC 9113, section 6.8: the last stream identifier is the
            -- highest one that "might have been processed".  Streams 1 and
            -- 3 are being answered when the connection is closed, and used
            -- to be left out until their handlers had returned, so the
            -- GOAWAY said 0: as if the client could send them again.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 goAwayLastStream `shouldReturn` Just (Just (3, ProtocolError))

        it "finishes what the server will still answer after its GOAWAY" $
            -- RFC 9113, section 6.8: a GOAWAY with NO_ERROR and last stream 1
            -- says stream 1 will still be answered, stream 3 will not.  The
            -- client used to close the connection as soon as it came,
            -- failing both, and the client function with them.
            withServer runGoAwayServer $ do
                threadDelay 10000
                r <- timeout 5000000 $ E.try $ runTCPClient host port $ \s ->
                    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                        C.run C.defaultClientConfig{C.authority = host} conf $ \sendRequest _ -> do
                            let get = E.try . flip sendRequest readAll . C.requestNoBody methodGet "/" $ []
                                readAll rsp = do
                                    bs <- C.getResponseBodyChunk rsp
                                    if B.null bs then return "" else (bs <>) <$> readAll rsp
                            (r1, r3) <- concurrently get (threadDelay 50000 >> get)
                            -- By now the connection has run its course,
                            -- and the client function goes on: nothing new
                            -- goes out, and it is not killed either.
                            threadDelay 100000
                            r5 <- get
                            return (status r1, status r3, status r5)
                case r of
                    -- Stream 3 is above the GOAWAY, and the last request has
                    -- no stream: neither is processed, and both may be retried.
                    Just (Right rs) -> rs `shouldBe` ("hello", "unprocessed 3", "unprocessed")
                    Just (Left e) -> expectationFailure $ show (e :: C.HTTP2Error)
                    Nothing -> expectationFailure "timed out"

        it "answers the streams it has taken and refuses the rest once it goes away" $ do
            -- RFC 9113, section 6.8: GOAWAY with the largest identifier, a
            -- PING, and once the PING is answered GOAWAY(NO_ERROR) with the
            -- last stream taken; one opened after it is refused, and the
            -- connection is closed once stream 1 is answered.
            goVar <- newTVarIO False
            withServer (runServerGoingAway id goVar) $ do
                threadDelay 10000
                timeout 5000000 (goAwayFromServer False goVar)
                    `shouldReturn` Just
                        [ "GOAWAY 2147483647 NoError"
                        , "GOAWAY 1 NoError"
                        , "RST_STREAM 3 RefusedStream"
                        , "DATA 1 END_STREAM"
                        , "GOAWAY 1 NoError"
                        ]

        it "goes away from a peer which has not sent the preface" $ do
            -- The preface was waited for until the timeout, the server
            -- going away or not.
            goVar <- newTVarIO False
            withServer (runServerGoingAway id goVar) $ do
                threadDelay 10000
                r <- timeout 3000000 $ runTCPClient host port $ \s -> do
                    threadDelay 100000
                    atomically $ writeTVar goVar True
                    recv s 4096
                r `shouldBe` Just ""

        it "goes away the same with reads which cannot give up" $ do
            -- Without 'confReadNWith', as for warp and http2-tls, the
            -- receiver is stopped by an exception instead.
            goVar <- newTVarIO False
            withServer (runServerGoingAway noReadNWith goVar) $ do
                threadDelay 10000
                timeout 5000000 (goAwayFromServer False goVar)
                    `shouldReturn` Just
                        [ "GOAWAY 2147483647 NoError"
                        , "GOAWAY 1 NoError"
                        , "RST_STREAM 3 RefusedStream"
                        , "DATA 1 END_STREAM"
                        , "GOAWAY 1 NoError"
                        ]

        it "answers a stream opened between its two GOAWAYs" $ do
            -- The second GOAWAY waits for the PING, so a stream already on
            -- its way when the first came is taken, not refused.
            goVar <- newTVarIO False
            withServer (runServerGoingAway id goVar) $ do
                threadDelay 10000
                r <- timeout 5000000 (goAwayFromServer True goVar)
                sort <$> r
                    `shouldBe` Just
                        ( sort
                            [ "GOAWAY 2147483647 NoError"
                            , "GOAWAY 3 NoError"
                            , "DATA 3 END_STREAM"
                            , "DATA 1 END_STREAM"
                            , "GOAWAY 3 NoError"
                            ]
                        )

        it "ends a draining connection whose peer stops reading, with no timeout" $ do
            -- With 'confTimeout' 0 nothing gave up on the sender: told to
            -- go away, the server waited for ever on a peer which did not
            -- read.  Draining, a connection must still make progress.
            goVar <- newTVarIO False
            ended <- newEmptyMVar
            withServer (runServerDraining goVar ended) $ do
                threadDelay 10000
                runTCPClient host port $ \s -> do
                    sendAll s connectionPreface
                    sendAll s $
                        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
                            SettingsFrame [(SettingsInitialWindowSize, 2147483647)]
                    sendAll s $
                        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
                            WindowUpdateFrame 2147418112
                    sendAll s $
                        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing) $
                            HeadersFrame Nothing $
                                hpackEncode
                                    [ (":scheme", "http")
                                    , (":authority", "127.0.0.1")
                                    , (":path", "/endless")
                                    , (":method", "GET")
                                    ]
                    -- Never reading: the response fills the socket.
                    threadDelay 200000
                    atomically $ writeTVar goVar True
                    timeout 5000000 (takeMVar ended) `shouldReturn` Just ()

        it "closes the connection once a runIO application is done" $
            -- 'sioDone' set a flag that nothing read, so the connection
            -- stayed open until the client closed it.
            withServer runServerIO $ do
                threadDelay 10000
                timeout 5000000 (requestAndCollect [] (\_ -> return ()))
                    `shouldReturn` Just ["HEADERS 1", "DATA 1 END_STREAM", "GOAWAY NoError"]

        it "refuses the requests a runIO application leaves unread" $
            -- They were dropped without a word, covered by the GOAWAY's
            -- last stream as if processed: the client could not retry them.
            withServer runServerIO $ do
                threadDelay 10000
                fs <- timeout 5000000 twoRequestsAndCollect
                fmap (elem "RST_STREAM 3 RefusedStream") fs `shouldBe` Just True

        it "ends a runIO application still reading once the connection ends" $
            -- It waited for a request that would never come: the
            -- connection was over, and runIO did not return.
            withServer runServerIOReading $ do
                threadDelay 10000
                _ <- tryTakeMVar runIOReturned
                runTCPClient host port $ \s -> do
                    sendAll s connectionPreface
                    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
                    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ GoAwayFrame 0 NoError ""
                    threadDelay 100000
                timeout 8000000 (takeMVar runIOReturned) `shouldReturn` Just ()

        it "tells a runIO application reading that the connection ended" $ do
            doneVar <- newEmptyMVar
            withServer (runServerIOTold doneVar) $ do
                threadDelay 10000
                runTCPClient host port $ \s -> do
                    sendAll s connectionPreface
                    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
                    threadDelay 100000
                timeout 2000000 (takeMVar doneVar) `shouldReturn` Just True

        it "sends a runIO body waiting for its window before closing" $
            -- The rest of the body waits in a thread of the thread manager.
            -- The queues are empty meanwhile, but the application is not
            -- done until it is gone.
            withServer runServerIO $ do
                threadDelay 10000
                let openWindow s =
                        threadDelay 100000
                            >> sendAll
                                s
                                (encodeFrame (EncodeInfo defaultFlags 1 Nothing) $ WindowUpdateFrame 100000)
                timeout
                    5000000
                    (requestAndCollect [(SettingsInitialWindowSize, 1000)] openWindow)
                    `shouldReturn` Just ["HEADERS 1", "DATA 1 END_STREAM", "GOAWAY NoError"]

        it "answers the requests it has after the client's GOAWAY" $
            -- A client's GOAWAY speaks of the server's own streams, and
            -- the requests it has already sent are still to be answered.
            -- The server used to close the connection on it at once.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 goAwayFromClient
                    `shouldReturn` Just ["HEADERS 1", "DATA 1 END_STREAM", "GOAWAY NoError"]

        it "answers them the same with reads which cannot give up" $
            withServer (runServerWithConfig noReadNWith) $ do
                threadDelay 10000
                timeout 5000000 goAwayFromClient
                    `shouldReturn` Just ["HEADERS 1", "DATA 1 END_STREAM", "GOAWAY NoError"]

        it "resets a malformed request and goes on serving the connection" $
            -- An upper-case field name makes the request malformed: a
            -- stream error (RFC 9113, section 8.1.1).  It used to close the
            -- connection, and the next request on it went unanswered.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 malformedRequest
                    `shouldReturn` Just ["RST_STREAM 1 ProtocolError", "HEADERS 3"]

        it "resets requests with fields RFC 9113 does not allow" $
            withServer runServer $ do
                threadDelay 10000
                forM_ badRequests $ \bad -> do
                    r <- timeout 5000000 $ malformedRequestWith bad
                    (bad, r) `shouldBe` (bad, Just ["RST_STREAM 1 ProtocolError", "HEADERS 3"])

        it "accepts te: trailers and a repeated content-length" $
            withServer runServer $ do
                threadDelay 10000
                let good = getRequest ++ [("te", "trailers"), ("content-length", "0"), ("content-length", "0")]
                timeout 5000000 (malformedRequestWith good) `shouldReturn` Just ["HEADERS 3"]

        it "resets a request with a pseudo-header field in its trailers" $
            withServer runServer $ do
                threadDelay 10000
                let trailers =
                        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing) $
                            HeadersFrame Nothing $
                                hpackEncode [(":path", "/")]
                frames <- rawExchange [openStreamFrame 1, trailers]
                resets frames `shouldContain` [(FrameRSTStream, 1, ProtocolError)]

        it "applies a smaller initial window once it is acknowledged" $
            -- RFC 9113, section 6.5.3: a client goes by the default, 65535,
            -- until it has seen our 1000.
            withServer runServerTight $ do
                threadDelay 10000
                let body n = dataFrame 1 (B.replicate n 0x61)
                recordExchange [recordRequest "5000", body 5000 True]
                    `shouldReturn` Just (Right 5000)
                -- With a negative window, no octets can still be sent.
                recordExchange [recordRequest "5000", body 5000 False, settingsAck, body 0 True]
                    `shouldReturn` Just (Right 5000)
                recordExchange [settingsAck, recordRequest "1000", body 1000 True]
                    `shouldReturn` Just (Right 1000)
                frames <- rawExchange [settingsAck, recordRequest "5000", body 5000 True]
                resets frames `shouldBe` [(FrameGoAway, 0, EnhanceYourCalm)]

        it "keeps the connection window of 65535 when told a smaller one" $
            -- It used to send WINDOW_UPDATE of a negative increment.
            withServer runServerSmallConnection $ do
                threadDelay 10000
                frames <- rawExchange []
                [typ | (typ, _, _) <- frames] `shouldBe` [FrameSettings, FrameSettings]
                let body = [dataFrame 1 (B.replicate 10000 0x61) (n == 6) | n <- [1 .. 6 :: Int]]
                recordExchange (recordRequest "60000" : body)
                    `shouldReturn` Just (Right 60000)

        it "applies a smaller header table once it is acknowledged" $
            withServer runServerTight $ do
                threadDelay 10000
                -- :authority goes into the table, and is referred to.
                let insert = "\x82\x86\x84\x41\9localhost"
                    refer = "\x82\x86\x84\xbe"
                    get sid blk =
                        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                            HeadersFrame Nothing blk
                    answered frames = [sid | (FrameHeaders, sid, _) <- frames]
                ok <-
                    rawExchange
                        [get 1 insert, get 3 refer, settingsAck, get 5 ("\x20" <> insert)]
                resets ok `shouldBe` []
                sort (answered ok) `shouldBe` [1, 3, 5]
                -- A table of 4096 octets again.
                ng <- rawExchange [settingsAck, get 1 ("\x3f\xe1\x1f" <> insert)]
                resets ng `shouldBe` [(FrameGoAway, 0, CompressionError)]

        it "refuses any other frame within a field block" $
            -- RFC 9113, section 6.10.  Frames on stream 0 used to be let
            -- through.
            withServer runServer $ do
                threadDelay 10000
                forM_ intruders $ \(name, intruder) -> do
                    frames <- rawExchange [headersFrame 1 False, intruder, lastContinuation 1]
                    (name, resets frames)
                        `shouldBe` (name, [(FrameGoAway, 0, ProtocolError)])
                    [() | (FramePing, _, _) <- frames] `shouldBe` []

        it "accepts an empty HEADERS and CONTINUATION" $
            withServer runServer $ do
                threadDelay 10000
                let headers =
                        encodeFrame (EncodeInfo (setEndStream defaultFlags) 1 Nothing) $
                            HeadersFrame Nothing ""
                    -- Without END_STREAM: it used to be forgotten.
                    open = encodeFrame (EncodeInfo defaultFlags 1 Nothing) $ HeadersFrame Nothing ""
                    continuation =
                        encodeFrame (EncodeInfo (setEndHeader defaultFlags) 1 Nothing) $
                            ContinuationFrame $
                                hpackEncode getRequest
                    end = encodeFrame (EncodeInfo (setEndStream defaultFlags) 1 Nothing) $ DataFrame ""
                    answered out = do
                        frames <- rawExchange out
                        resets frames `shouldBe` []
                        [() | (FrameHeaders, 1, _) <- frames] `shouldBe` [()]
                answered [headers, continuation]
                answered [open, continuation, end]

        it "ignores unknown frames on any stream" $
            withServer runServer $ do
                threadDelay 10000
                let get =
                        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing) $
                            HeadersFrame Nothing $
                                hpackEncode getRequest
                    unknown len sid =
                        B.pack [0, fromIntegral (len `div` 256), fromIntegral (len `mod` 256), 0xfa, 0xff, 0, 0, 0, sid]
                            <> B.replicate len 0
                frames <- rawExchange [unknown 5 0, unknown 5 2, unknown 16384 3, get]
                resets frames `shouldBe` []
                [() | (FrameHeaders, 1, _) <- frames] `shouldBe` [()]
                -- Larger than SETTINGS_MAX_FRAME_SIZE.
                frames' <- rawExchange [unknown 16385 2]
                resets frames' `shouldBe` [(FrameGoAway, 0, FrameSizeError)]

        it "goes by the last of a setting given twice" $
            withServer runServer $ do
                threadDelay 10000
                let settings =
                        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
                            SettingsFrame
                                [ (SettingsTokenHeaderTableSize, 4096)
                                , (SettingsTokenHeaderTableSize, 0)
                                ]
                    get =
                        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing) $
                            HeadersFrame Nothing $
                                hpackEncode getRequest
                frames <- rawExchange [settings, get]
                -- The block starts with a table size update to 0.
                [B.take 1 blk | (FrameHeaders, 1, blk) <- frames] `shouldBe` ["\x20"]

        it "ignores the priority of a stream which depends on itself" $
            -- A stream error in RFC 7540, but not in RFC 9113.  The block was
            -- not decoded either, so what stream 3 refers to was missing.
            withServer runServer $ do
                threadDelay 10000
                let onItself sid = Priority False sid 16
                    get sid mpri blk =
                        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                            HeadersFrame mpri blk
                    priority sid = encodeFrame (EncodeInfo defaultFlags sid Nothing) $ PriorityFrame $ onItself sid
                frames <-
                    rawExchange
                        [ get 1 (Just (onItself 1)) "\x82\x86\x84\x41\9localhost"
                        , get 3 Nothing "\x82\x86\x84\xbe"
                        , priority 3
                        , priority 5
                        ]
                resets frames `shouldBe` []
                sort [sid | (FrameHeaders, sid, _) <- frames] `shouldBe` [1, 3]

        it "accepts a field block in HEADERS and CONTINUATION" $
            withServer runServer $ do
                threadDelay 10000
                frames <- rawExchange [headersFrame 1 False, lastContinuation 1]
                resets frames `shouldBe` []
                [sid | (FrameHeaders, sid, _) <- frames] `shouldBe` [1]

        it "resets a CONNECT request without :authority" $
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 (malformedRequestWith [(":method", "CONNECT")])
                    `shouldReturn` Just ["RST_STREAM 1 ProtocolError", "HEADERS 3"]

        it "resets a CONNECT request whose host differs from its :authority" $
            withServer runServer $ do
                threadDelay 10000
                let req =
                        [ (":method", "CONNECT")
                        , (":authority", "a.example:443")
                        , ("host", "b.example:443")
                        ]
                timeout 5000000 (malformedRequestWith req)
                    `shouldReturn` Just ["RST_STREAM 1 ProtocolError", "HEADERS 3"]

        it "answers a CONNECT request without the push its handler asks for" $
            withServer runServer $ do
                threadDelay 10000
                let req = [(":method", "CONNECT"), (":authority", "127.0.0.1:443")]
                timeout 5000000 (connectWithPush req) `shouldReturn` Just "HEADERS"

        it "resets a request whose decoded headers are too large and goes on" $
            -- The HTTP/2 Bomb (CVE-2026-49975): a field inserted into the
            -- dynamic table once and referred to again and again is cheap
            -- on the wire but large once decoded.  The server advertises
            -- its limit, resets the stream over it, and keeps its dynamic
            -- table in step: the next request refers to the same entry.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 bombRequest
                    `shouldReturn` Just
                        [ "SETTINGS_MAX_HEADER_LIST_SIZE 65536"
                        , "RST_STREAM 1 ProtocolError"
                        , "HEADERS 3"
                        ]

        it "resets the stream of a handler that throws and gives its slot back" $
            -- The handler throws before it responds.  The stream used to be
            -- left open: no response and no RST_STREAM, so the client waited
            -- for ever, and the stream kept its slot of
            -- SETTINGS_MAX_CONCURRENT_STREAMS.  With room for one stream,
            -- the next request was refused.
            withServer runServerMaxConc1 $ do
                threadDelay 10000
                timeout 5000000 (failingHandler "/throw")
                    `shouldReturn` Just ["RST_STREAM 1 InternalError", "HEADERS 3"]

        it "takes in the rest of a body its handler did not wait for" $
            -- The handler answers a POST without reading the body.  The rest
            -- of it was queued for nobody, and never given back to the
            -- windows: the upload stalled, and with it the connection, whose
            -- window is 64K here.  The rest is now thrown away as it comes,
            -- and given back.
            withServer runServerSmallConnWindow $ do
                threadDelay 10000
                timeout 5000000 unreadBody `shouldReturn` Just "100000"

        it "stops reading a peer that does not read what it sends" $
            -- A peer that never reads, with a response filling the socket, and
            -- streams over SETTINGS_MAX_CONCURRENT_STREAMS one after another.
            -- Each refusal is queued for a sender that cannot send, and the
            -- server read on regardless: the queue grew without bound.  Now
            -- it stops reading, and the peer's sending blocks.
#if defined(mingw32_HOST_OS)
            -- The flood is given up on with System.Timeout, which cannot
            -- cut a send short on Windows: the call is a safe foreign one
            -- and no asynchronous exception reaches it.  Giving up on a
            -- send is not something network offers, so this waits for
            -- ever there.
            pendingWith "a send cannot be given up on here"
#else
            withServer runServerMaxConc1 $ do
                threadDelay 10000
                unreadFlood `shouldReturn` Nothing
#endif

        it "tells the handler of a body that does not add up to its content-length" $
            -- RFC 9113, section 8.1.1: malformed.  The handler used to read
            -- the body to a clean end, and only the client heard of it: one
            -- short of its content-length was checked once its END_STREAM had
            -- been delivered, one longer only at its end, and one ending with
            -- trailers not at all.
            withServer runServer $ do
                threadDelay 10000
                let short = [dataFrame 1 "0123456789" True]
                    long = [dataFrame 1 "0123456789" False, dataFrame 1 "0123456789" True]
                    trailers = [dataFrame 1 "0123456789" False, trailersFrame 1]
                forM_ [("100", short), ("5", long), ("100", trailers)] $ \(cl, frames) -> do
                    r <- recordExchange (recordRequest cl : frames)
                    r `shouldSatisfy` \x -> case x of
                        Just (Left _) -> True
                        _ -> False

        it "gives the handler a body that adds up to its content-length" $
            withServer runServer $ do
                threadDelay 10000
                let plain = [dataFrame 1 "0123456789" True]
                    trailers = [dataFrame 1 "0123456789" False, trailersFrame 1]
                forM_ [plain, trailers] $ \frames ->
                    recordExchange (recordRequest "10" : frames) `shouldReturn` Just (Right 10)

        it "ignores trailers on a stream it has reset" $
            -- The server resets a request whose body outgrows its
            -- content-length; the trailers the client had sent by then arrive
            -- on a stream gone from the table.  They used to be taken for the
            -- reuse of a stream identifier, and closed the connection.  Now
            -- they are ignored, their field block decoded all the same: the
            -- next request refers to the entry they put in the dynamic table.
            -- In one HEADERS frame, or splitBlock with a CONTINUATION.
            withServer runServer $ do
                threadDelay 10000
                let whole = [trailerBlock (setEndHeader defaultFlags) indexedTrailer]
                    (frag1, frag2) = B.splitAt 4 indexedTrailer
                    splitBlock =
                        [ trailerBlock defaultFlags frag1
                        , encodeFrame (EncodeInfo (setEndHeader defaultFlags) 1 Nothing) $
                            ContinuationFrame frag2
                        ]
                forM_ [whole, splitBlock] $ \trailers ->
                    timeout 5000000 (trailersAfterReset trailers)
                        `shouldReturn` Just ["RST_STREAM 1 ProtocolError", "HEADERS 3"]

        it "closes the connection on HEADERS reusing a closed stream" $
            -- Not to be taken for the above: a stream closed without a reset
            -- of ours, its response over and gone from the table, is not to
            -- be reused (RFC 9113, section 5.1.1).
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 reuseClosedStream `shouldReturn` Just "GOAWAY ProtocolError"

        it "ends a streaming body with the window used up" $
            -- END_STREAM without octets, and trailers, are not subject to
            -- flow control.  They used to wait for WINDOW_UPDATE.
            withServer runServer $ do
                threadDelay 10000
                let window n =
                        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
                            SettingsFrame [(SettingsInitialWindowSize, n)]
                    get path =
                        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing) $
                            HeadersFrame Nothing $
                                hpackEncode $
                                    (":path", path) : filter ((/= ":path") . fst) getRequest
                    run' win path = do
                        frames <- rawExchange [window win, get path]
                        let ours = [(typ, B.length p) | (typ, 1, p) <- frames]
                        return
                            ( sum [n | (FrameData, n) <- ours]
                            , [if typ == FrameData then Left n else Right typ | (typ, n) <- drop (length ours - 1) ours]
                            )
                -- The stream's window, the connection's, and both.
                run' 1000 "/exact/1000" `shouldReturn` (1000, [Left 0])
                run' 100000 "/exact/65535" `shouldReturn` (65535, [Left 0])
                run' 65535 "/exact/65535" `shouldReturn` (65535, [Left 0])
                -- Trailers.
                run' 1000 "/exact-trailers/1000" `shouldReturn` (1000, [Right FrameHeaders])
                -- Octets still wait.
                run' 1000 "/exact/1001" `shouldReturn` (1000, [Left 1000])

        it "answers without a body while the connection window is shut" $
            -- HEADERS are not flow-controlled (RFC 9113, section 6.9).  The
            -- sender used to wait for the connection window before taking
            -- anything off its queue, so once /endless had used it up, the
            -- response to a request with no body never went out.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 shutWindow `shouldReturn` Just (Just "HEADERS 3, then DATA 1")

        it "splits a PUSH_PROMISE larger than a frame" $
            -- 20000 octets used to go out in a frame larger than the peer
            -- takes, and 45000 without what did not fit in the buffer.
            withServer runServer $ do
                threadDelay 10000
                forM_ [10, 20000, 45000] $ \n -> do
                    Just (fs, blk) <- timeout 5000000 $ promiseFor n
                    map fst fs
                        `shouldBe` take (length fs) (FramePushPromise : repeat FrameContinuation)
                    filter ((> 16384) . snd) fs `shouldBe` []
                    hdr <- withDynamicTableForDecoding 4096 4096 $ \tbl -> decodeHeader tbl blk
                    lookup ":path" hdr `shouldBe` Just (longPath n)

        it "pushes for a request larger than a frame" $
            -- The requests after it check that the HPACK tables agree.
            withServer runServer $ do
                threadDelay 10000
                let client :: C.Client [Maybe ByteString]
                    client sendRequest _aux =
                        forM ["/push-long/45000", longPath 45000, "/push", "/push-pp"] $ \path ->
                            sendRequest (C.requestNoBody methodGet path []) $ \rsp -> do
                                C.responseStatus rsp `shouldBe` Just ok200
                                return $ getFieldValue (toToken "x-push") $ snd $ C.responseHeaders rsp
                timeout 5000000 (runClientOnce client)
                    `shouldReturn` Just [Nothing, Just "True", Nothing, Just "True"]

        it "sends a PUSH_PROMISE before the response that carries it" $
            -- /push answers with a push of /push-pp, so a request for
            -- /push-pp after it is served from the push.  The server used to
            -- let the response to /push overtake the PUSH_PROMISE now and
            -- then; the client then asked the server for /push-pp itself,
            -- and got 404.  One round in a few dozen did, so 200 of them --
            -- which also takes more pushes than the peer allows concurrent
            -- streams, so pushed streams that are never closed show too.
            withServer runServer $ do
                threadDelay 10000
                done <- newIORef (0 :: Int)
                r <- timeout 30000000 $ runTCPClient host port $ \s ->
                    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
                        C.run C.defaultClientConfig{C.authority = host} conf $ \sendRequest _ ->
                            replicateM_ 200 $ do
                                -- Bodies are read to the end, so that the
                                -- streams close and give their slots back.
                                let drain rsp = do
                                        bs <- C.getResponseBodyChunk rsp
                                        unless (B.null bs) $ drain rsp
                                sendRequest (C.requestNoBody methodGet "/push" []) $ \rsp -> do
                                    C.responseStatus rsp `shouldBe` Just ok200
                                    drain rsp
                                sendRequest (C.requestNoBody methodGet "/push-pp" []) $ \rsp -> do
                                    C.responseStatus rsp `shouldBe` Just ok200
                                    drain rsp
                                modifyIORef' done (+ 1)
                -- How far it got tells a hang (at 64, the peer's concurrency
                -- limit, if pushed streams leak) from a slow run.
                n <- readIORef done
                when (isNothing r) $
                    expectationFailure $
                        "timed out after " ++ show n ++ " of 200 rounds"

        it "sends a request waiting for a stream once the server allows more" $
            -- SETTINGS_MAX_CONCURRENT_STREAMS was read once, before
            -- waiting.
            withServer runRaisingServer $ do
                threadDelay 10000
                let client :: C.Client (Maybe Status)
                    client sendRequest _aux = do
                        -- The limit of 0 has arrived.
                        threadDelay 100000
                        sendRequest (C.requestNoBody methodGet "/" []) $
                            return . C.responseStatus
                timeout 3000000 (runClientOnce client) `shouldReturn` Just (Just ok200)

        it "sends whole bodies on streams opened while SETTINGS arrives" $
            -- A stream being opened missed the new initial window, and its
            -- body stopped at 65535 octets.
            withCapabilities 4 $ withServer runWideningServer $ do
                threadDelay 10000
                let body = byteString $ B.replicate 70000 0x61
                    client :: C.Client [Maybe Status]
                    client sendRequest _aux =
                        fmap concat $ forConcurrently [1 .. 50 :: Int] $ \_ ->
                            replicateM 4 $
                                sendRequest (C.requestBuilder methodPost "/" [] body) $
                                    return . C.responseStatus
                replicateM_ 10 $
                    timeout 3000000 (runClientOnce client)
                        `shouldReturn` Just (replicate 200 (Just ok200))

        it "writes octets longer than the write buffer through runIO" $
            -- They used to be copied into the buffer, past its end.
            withServer runServer $ do
                threadDelay 10000
                timeout 5000000 writeLongBytes
                    `shouldReturn` Just (True, True, True, Just ok200)

        it "uploads a file through runIO past the stream's window" $
            -- The server announces an 8192-octet window.  runIO put the rest
            -- of a body back on the queue without waiting for the window to
            -- open; with none left, the file was read into no room, and a
            -- read of 0 octets is the end of the file, so the request ended
            -- with END_STREAM after the first window's worth.
            withServer runServerSmallWindow $ do
                threadDelay 10000
                timeout 10000000 uploadIO `shouldReturn` Just 100000

        it "prevents attacks" $ do
            withServer runServer $ do
                threadDelay 10000
                runAttack rapidSettings `shouldThrow` connectionError "too many settings"
                runAttack rapidPing `shouldThrow` connectionError "too many ping"
                runAttack rapidEmptyHeader
                    `shouldThrow` connectionError "continuation frame must follow"
                runAttack rapidEmptyBlock
                    `shouldThrow` connectionError "too many empty headers"
                runAttack rapidEmptyData `shouldThrow` connectionError "too many empty data"
            withServer (runServerWith $ resetLimits 4 4) $ do
                threadDelay 10000
                runAttack rapidRst `shouldThrow` connectionError "too many rst_stream"

        describe "with streams reset by the client" $ do
            let resetting sconf ns = withServer (runServerWith sconf) $ do
                    threadDelay 10000
                    timeout 10000000 $ resetStreams ns
                answered = Just "HEADERS"
                refused = Just "too many rst_stream"
            it "allows all concurrent streams to be cancelled at once" $
                resetting defaultServerConfig [64] `shouldReturn` answered
            it "closes the connection if that goes on" $
                resetting defaultServerConfig [64, 64, 64] `shouldReturn` refused
            it "gives resets back as time goes by" $ do
                resetting (resetLimits 10 10) [10, 0, 10] `shouldReturn` answered
                resetting (resetLimits 10 10) [10, 10] `shouldReturn` refused
            it "allows as many at once as rstRateLimit if that is larger" $
                resetting (resetLimits 1000 100) [64, 64, 64] `shouldReturn` answered

ignoreHTTP2Error :: C.HTTP2Error -> IO ()
ignoreHTTP2Error _ = pure ()

runServer :: ServerSettings -> IO ()
runServer = runServerWithConfig id

-- | Like 'runServer', with the config changed.
runServerWithConfig :: (Config -> Config) -> ServerSettings -> IO ()
runServerWithConfig modify set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> run defaultServerConfig (modify conf) server)

-- | Like 'runServer', with this config of the server.
runServerWith :: ServerConfig -> ServerSettings -> IO ()
runServerWith sconf set = runTCPServerWithSettings set (Just host) port $ \s ->
    E.bracket (allocSimpleConfig s 32768) freeSimpleConfig $ \conf ->
        run sconf conf server

-- | A config with this 'rstRateLimit' and 'rstBurstLimit'.
resetLimits :: Int -> Int -> ServerConfig
resetLimits rate burst =
    defaultServerConfig
        { settings =
            (settings defaultServerConfig)
                { rstRateLimit = rate
                , rstBurstLimit = burst
                }
        }

-- | Opening this many streams and resetting them, for each number; 0 is to
-- wait for 1.5 seconds.  What a request after that is answered with: HEADERS
-- or the message of a GOAWAY.
resetStreams :: [Int] -> IO ByteString
resetStreams ns = runTCPClient host port $ \s -> do
    sendAll s $
        connectionPreface <> encodeFrame (EncodeInfo defaultFlags 0 Nothing) (SettingsFrame [])
    let go sid [] = sendAll s (headersFrame sid True) >> return sid
        go sid (0 : xs) = threadDelay 1500000 >> go sid xs
        go sid (n : xs) = do
            let sids = take n [sid, sid + 2 ..]
            sendAll s $ B.concat $ map open sids ++ map reset sids
            go (sid + 2 * n) xs
    lastSid <- go 1 ns
    answer s lastSid
  where
    -- No END_STREAM: the stream stays open, waiting for the body.
    open sid =
        encodeFrame (EncodeInfo (setEndHeader defaultFlags) sid Nothing) $
            HeadersFrame Nothing $
                hpackEncode
                    [ (":scheme", "http")
                    , (":authority", "127.0.0.1")
                    , (":path", "/echo")
                    , (":method", "POST")
                    ]
    reset sid = encodeFrame (EncodeInfo defaultFlags sid Nothing) $ RSTStreamFrame Cancel
    answer s sid = do
        mf <- recvFrame s
        case mf of
            Nothing -> return "closed"
            Just (FrameHeaders, fh, _) | streamId fh == sid -> return "HEADERS"
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ _ msg) <- decodeGoAwayFrame fh p -> return msg
            Just _ -> answer s sid

-- | The statuses of a request with a header of this size, 'Nothing' if its
-- stream is reset, and of one without it on the same connection.
requestsWithHeader :: Int -> IO (Maybe Status, Maybe Status)
requestsWithHeader n = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 32768) freeSimpleConfig $ \conf ->
        C.run C.defaultClientConfig{C.authority = host} conf $ \sendRequest _ -> do
            let get hdr =
                    sendRequest (C.requestNoBody methodGet "/" hdr) $
                        return . C.responseStatus
                reset C.StreamErrorIsReceived{} = Just ()
                reset _ = Nothing
            st1 <- E.handleJust reset (\_ -> return Nothing) $ get [("x-large", B.replicate n 97)]
            st2 <- get []
            return (st1, st2)

-- | A config whose reads the library cannot give up on.
noReadNWith :: Config -> Config
noReadNWith conf = conf{confReadNWith = Nothing}

-- | Like 'runServer', but announcing room for a single concurrent stream.
-- | Writing a 10009-octet frame of an unknown type with a 4096-octet
-- buffer, then a request: whether what follows the buffer is untouched,
-- the frame went out as is, no send was longer than the buffer, and the
-- status of the response.
writeLongBytes :: IO (Bool, Bool, Bool, Maybe Status)
writeLongBytes = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s (size + guardSize)) freeSimpleConfig $ \conf0 -> do
        sent <- newIORef []
        let record bs = do
                -- Now: the buffer is used again.
                copied <- E.evaluate $ B.copy bs
                modifyIORef' sent (copied :)
                sendAll s bs
            conf =
                conf0
                    { confBufferSize = size
                    , confSendAll = record
                    , confSendAllWith = Nothing
                    }
            guardArea = confWriteBuffer conf0 `plusPtr` size
        fillBytes guardArea 0xaa guardSize
        st <- C.runIO C.defaultClientConfig{C.authority = host} conf $ \C.ClientIO{..} ->
            return $ do
                cioWriteBytes frame
                (_, strm) <- cioWriteRequest $ C.requestNoBody methodGet "/" []
                C.responseStatus <$> cioReadResponse strm
        guarded <- B.packCStringLen (guardArea, guardSize)
        bss <- reverse <$> readIORef sent
        return
            ( guarded == B.replicate guardSize 0xaa
            , frame `B.isInfixOf` B.concat bss
            , all ((<= size) . B.length) bss
            , st
            )
  where
    size = 4096
    guardSize = 16384
    payload = B.pack $ take 10000 $ cycle [0 .. 250]
    -- The length, the type, the flags and the stream identifier.
    frame = B.pack [0, 0x27, 0x10, 0xfa, 0, 0, 0, 0, 0] <> payload

-- | Uploading 100000 octets of a file through 'C.runIO', and what the server
-- says it received.
uploadIO :: IO Int
uploadIO = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.runIO C.defaultClientConfig{C.authority = host} conf $ \C.ClientIO{..} ->
            return $ do
                let body rsp acc = do
                        bs <- C.getResponseBodyChunk rsp
                        if B.null bs then return acc else body rsp (acc <> bs)
                    exchange req = cioWriteRequest req >>= cioReadResponse . snd
                -- A request first, so that the server's SETTINGS -- and its
                -- small window -- are known before the upload starts.
                _ <- exchange (C.requestNoBody methodGet "/" []) >>= (`body` "")
                rsp <-
                    exchange $
                        C.requestFile methodPost "/count" [] $
                            FileSpec "test/inputFile" 0 100000
                read . C8.unpack <$> body rsp ""

-- | Running with at least this many capabilities.
withCapabilities :: Int -> IO a -> IO a
withCapabilities n act =
    E.bracket getNumCapabilities setNumCapabilities $ \old -> do
        setNumCapabilities (max n old)
        act

-- | Room for four concurrent streams and a small window, so that WINDOW_UPDATE
-- frames go back and forth all the time.
runServerSmallWindow :: ServerSettings -> IO ()
runServerSmallWindow set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    sconf =
        defaultServerConfig
            { settings =
                (settings defaultServerConfig)
                    { maxConcurrentStreams = Just 4
                    , initialWindowSize = 8192
                    }
            }
    runHTTP2Server s = do
        setSocketOption s NoDelay 1
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> run sconf conf server)

-- | Like 'runServer', but with settings below the defaults.
runServerTight :: ServerSettings -> IO ()
runServerTight set = runTCPServerWithSettings set (Just host) port $ \s ->
    E.bracket (allocSimpleConfig s 32768) freeSimpleConfig $ \conf ->
        run sconf conf server
  where
    sconf =
        defaultServerConfig
            { settings =
                (settings defaultServerConfig)
                    { initialWindowSize = 1000
                    , headerTableSize = 0
                    }
            }

runServerSmallConnection :: ServerSettings -> IO ()
runServerSmallConnection set = runTCPServerWithSettings set (Just host) port $ \s ->
    E.bracket (allocSimpleConfig s 32768) freeSimpleConfig $ \conf ->
        run defaultServerConfig{connectionWindowSize = 1000} conf server

settingsAck :: ByteString
settingsAck = encodeFrame (EncodeInfo (setAck defaultFlags) 0 Nothing) $ SettingsFrame []

-- | Like 'runServer', but with the connection window left at its initial
-- 65535 octets.
runServerSmallConnWindow :: ServerSettings -> IO ()
runServerSmallConnWindow set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    sconf = defaultServerConfig{connectionWindowSize = defaultWindowSize}
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> run sconf conf server)

-- | Like 'runServer', but allowing a client to reset 1000 streams a second.
runServerManyResets :: ServerSettings -> IO ()
runServerManyResets set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    sconf =
        defaultServerConfig
            { settings = (settings defaultServerConfig){rstRateLimit = 1000}
            }
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> run sconf conf server)

-- | A server whose timeout is one second.
runServerShortTimeout :: ServerSettings -> IO ()
runServerShortTimeout set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig' s 32768 1000000)
            freeSimpleConfig
            (\conf -> run defaultServerConfig conf server)

runServerMaxConc1 :: ServerSettings -> IO ()
runServerMaxConc1 set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    sconf =
        defaultServerConfig
            { settings = (settings defaultServerConfig){maxConcurrentStreams = Just 1}
            }
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> run sconf conf server)

-- | A server whose handler waits long enough for a RST_STREAM to arrive
-- before it responds, and then signals that 'sendResponse' returned.
runServerCancel :: MVar () -> ServerSettings -> IO ()
runServerCancel doneVar set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> run defaultServerConfig conf cancelServer)
    cancelServer _req _aux sendResponse = do
        threadDelay 200000
        _ <- sendResponse responseHello []
        putMVar doneVar ()

-- | A server whose handler leaves the work to a thread of its own and goes on
-- waiting for it when the manager kills it, as grapesy's does.  Nothing but
-- the request body tells that thread that the peer is gone.
runServerWaitingHandler :: MVar Bool -> ServerSettings -> IO ()
runServerWaitingHandler doneVar set =
    runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> run defaultServerConfig conf waitingServer)
    waitingServer req _aux _sendResponse = do
        told <- newEmptyMVar
        let readAll = do
                bs <- getRequestBodyChunk req
                if B.null bs then return False else readAll
            wasTold :: Either E.SomeException Bool -> Bool
            wasTold = either (const True) id
        _ <- forkIO $ E.try readAll >>= putMVar told . wasTold
        -- Masked, or a kill landing just after the take loses what it took.
        E.mask_ $ takeMVarIgnoringKill told >>= putMVar doneVar

-- | A server whose handler reads the request body itself, telling whether
-- what ended the read was the connection's end rather than a kill.
runServerReadingHandler :: MVar Bool -> ServerSettings -> IO ()
runServerReadingHandler doneVar set =
    runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> run defaultServerConfig conf readingServer)
    readingServer req _aux _sendResponse = do
        let readAll = do
                bs <- getRequestBodyChunk req
                unless (B.null bs) readAll
        r <- E.try readAll
        case r of
            Left e -> putMVar doneVar $ isNothing (E.fromException e :: Maybe KilledByThreadManager)
            Right () -> putMVar doneVar False

-- | Taking an 'MVar', ignoring the manager's kill as grapesy's handler does.
takeMVarIgnoringKill :: MVar a -> IO a
takeMVarIgnoringKill var =
    takeMVar var `E.catch` \(KilledByThreadManager _) -> takeMVarIgnoringKill var

-- | Open a stream the server waits for a body on, then drop the connection.
openStreamAndDisconnect :: IO ()
openStreamAndDisconnect = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    sendAll s $ openStreamFrame 1
    threadDelay 100000

runFakeServer :: MVar ByteString -> ServerSettings -> IO ()
runFakeServer prefaceVar set = do
    runTCPServerWithSettings set (Just host) port $ \s -> do
        ref <- newIORef Nothing

        -- send settings
        sendAll s $
            "\x00\x00\x12\x04\x00\x00\x00\x00\x00"
                `mappend` "\x00\x03\x00\x00\x00\x80\x00\x04\x00"
                `mappend` "\x01\x00\x00\x00\x05\x00\xff\xff\xff"

        -- receive preface
        value <- defaultReadN s ref (B.length connectionPreface)
        putMVar prefaceVar value

        -- send goaway frame
        sendAll s "\x00\x00\x08\x07\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x01"

        -- wait for a few ms to make sure the client has a chance to close the
        -- socket on its end
        threadDelay 10000

-- | A client on a connection of its own.
runClientOnce :: C.Client a -> IO a
runClientOnce client = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf client
  where
    cliconf =
        C.defaultClientConfig
            { C.authority = host
            , C.settings = (C.settings C.defaultClientConfig){C.settingsRateLimit = maxBound}
            }

settingsOf :: SettingsList -> ByteString
settingsOf = encodeFrame (EncodeInfo defaultFlags 0 Nothing) . SettingsFrame

-- | 200 without a body.
answerOk :: StreamId -> ByteString
answerOk sid =
    encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
        HeadersFrame Nothing $
            hpackEncode [(":status", "200")]

-- | Allowing no stream at first, and 100 a little later.
runRaisingServer :: ServerSettings -> IO ()
runRaisingServer set = runTCPServerWithSettings set (Just host) port $ \s -> do
    _ <- recvAll s (B.length connectionPreface)
    sendAll s $ settingsOf [(SettingsMaxConcurrentStreams, 0)]
    threadDelay 300000
    sendAll s $ settingsOf [(SettingsMaxConcurrentStreams, 100)]
    let loop = do
            mf <- recvFrame s
            case mf of
                Nothing -> return ()
                Just (FrameHeaders, fh, _) -> sendAll s (answerOk $ streamId fh) >> loop
                Just _ -> loop
    loop

-- | Narrowing the initial window and widening it again as each request
-- arrives, and giving nothing back to the streams.  Each is answered once
-- its body has ended.
runWideningServer :: ServerSettings -> IO ()
runWideningServer set = runTCPServerWithSettings set (Just host) port $ \s -> do
    _ <- recvAll s (B.length connectionPreface)
    sendAll s $ settingsOf [(SettingsInitialWindowSize, 262144)]
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            WindowUpdateFrame 1000000000
    let loop = do
            mf <- recvFrame s
            case mf of
                Nothing -> return ()
                Just (FrameHeaders, _, _) -> do
                    sendAll s $ settingsOf [(SettingsInitialWindowSize, 65535)]
                    sendAll s $ settingsOf [(SettingsInitialWindowSize, 262144)]
                    loop
                Just (FrameData, fh, _) | testEndStream (flags fh) -> do
                    sendAll s $ answerOk $ streamId fh
                    loop
                Just _ -> loop
    loop

-- | Answering two requests with a GOAWAY that leaves out the second: the
-- headers of the first response, GOAWAY(NO_ERROR) with last stream 1, and
-- the rest of the first response a little later.
runGoAwayServer :: ServerSettings -> IO ()
runGoAwayServer set = runTCPServerWithSettings set (Just host) port $ \s -> do
    _ <- recvAll s (B.length connectionPreface)
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let awaitRequests :: Int -> IO ()
        awaitRequests 2 = return ()
        awaitRequests n = do
            mf <- recvFrame s
            case mf of
                Nothing -> return ()
                Just (FrameSettings, fh, _)
                    | not (testAck (flags fh)) -> do
                        sendAll s $
                            encodeFrame (EncodeInfo (setAck defaultFlags) 0 Nothing) $
                                SettingsFrame []
                        awaitRequests n
                Just (FrameHeaders, _, _) -> awaitRequests (n + 1)
                Just _ -> awaitRequests n
    awaitRequests 0
    sendAll s $
        encodeFrame (EncodeInfo (setEndHeader defaultFlags) 1 Nothing) $
            HeadersFrame Nothing $
                hpackEncode [(":status", "200")]
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            GoAwayFrame 1 NoError "going"
    threadDelay 200000
    sendAll s $
        encodeFrame (EncodeInfo (setEndStream defaultFlags) 1 Nothing) $
            DataFrame "hello"
    -- Until the client closes it.
    let drain = recvFrame s >>= maybe (return ()) (const drain)
    drain

-- | How a request through the client ended: the body, "closed" for
-- 'ConnectionIsClosed', or "unprocessed" for 'RequestIsUnprocessed'.
status :: Either C.HTTP2Error ByteString -> ByteString
status (Right bs) = bs
status (Left C.ConnectionIsClosed) = "closed"
status (Left (C.RequestIsUnprocessed msid)) =
    "unprocessed" <> maybe "" (C8.pack . (' ' :) . show) msid
status (Left e) = C8.pack $ show e

-- | A 'S.runIO' server answering a single request, then done.
runServerIO :: ServerSettings -> IO ()
runServerIO set = runTCPServerWithSettings set (Just host) port $ \s ->
    E.bracket (allocSimpleConfig s 32768) freeSimpleConfig $ \conf ->
        E.handle ignoreHTTP2Error $ S.runIO defaultServerConfig conf (return . app)
  where
    app S.ServerIO{..} = do
        (strm, _) <- sioReadRequest
        sioWriteResponse strm $
            responseBuilder ok200 [] $
                byteString $
                    B.replicate 30000 0x61
        sioDone

-- | A runIO server whose application only ever reads requests.
runServerIOReading :: ServerSettings -> IO ()
runServerIOReading set = runTCPServerWithSettings set (Just host) port $ \s ->
    E.bracket (allocSimpleConfig s 32768) freeSimpleConfig $ \conf ->
        ( E.handle ignoreHTTP2Error $
            S.runIO defaultServerConfig conf $ \sio -> return $ forever $ S.sioReadRequest sio
        )
            `E.finally` putMVar runIOReturned ()

-- | A runIO server whose application reads requests, telling whether what
-- ended it was the connection's end rather than a kill.
runServerIOTold :: MVar Bool -> ServerSettings -> IO ()
runServerIOTold doneVar set = runTCPServerWithSettings set (Just host) port $ \s ->
    E.bracket (allocSimpleConfig s 32768) freeSimpleConfig $ \conf ->
        E.handle ignoreHTTP2Error $
            S.runIO defaultServerConfig conf $ \sio -> return $ do
                r <- E.try $ forever $ S.sioReadRequest sio
                putMVar doneVar $ case r of
                    Left e -> isNothing (E.fromException e :: Maybe KilledByThreadManager)
                    Right () -> False

-- | Filled when runIO of 'runServerIOReading' has returned.
runIOReturned :: MVar ()
runIOReturned = unsafePerformIO newEmptyMVar
{-# NOINLINE runIOReturned #-}

-- | A request for / with these settings, then the action, and what the
-- server sends until it closes the connection.
requestAndCollect :: SettingsList -> (Socket -> IO ()) -> IO [String]
requestAndCollect settings action = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            SettingsFrame settings
    sendAll s $
        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing) $
            HeadersFrame Nothing $
                hpackEncode
                    [ (":scheme", "http")
                    , (":authority", "127.0.0.1")
                    , (":path", "/")
                    , (":method", "GET")
                    ]
    _ <- E.try (action s) :: IO (Either E.IOException ())
    collectFrames s

-- | Like 'runServerWithConfig', going away once the variable is set.
runServerGoingAway :: (Config -> Config) -> TVar Bool -> ServerSettings -> IO ()
runServerGoingAway modify goVar set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 32768)
            freeSimpleConfig
            (\conf -> runGracefully defaultServerConfig (modify conf) server (readTVar goVar >>= check))

-- | Like 'runServerGoingAway', with no timeout, a short 'drainTimeout',
--   and the variable filled once 'runGracefully' returns.
runServerDraining :: TVar Bool -> MVar () -> ServerSettings -> IO ()
runServerDraining goVar ended set = runTCPServerWithSettings set (Just host) port runHTTP2Server
  where
    sconf = defaultServerConfig{drainTimeout = 300000}
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig' s 32768 0)
            freeSimpleConfig
            (\conf -> runGracefully sconf conf server (readTVar goVar >>= check))
            `E.finally` putMVar ended ()

-- | A request for /slow, then the server told to go away, and a request for
-- /: before the PING that came with the first GOAWAY is answered when
-- early, after the second GOAWAY otherwise.  What the server sends from its
-- first GOAWAY on.
goAwayFromServer :: Bool -> TVar Bool -> IO [String]
goAwayFromServer early goVar = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    request s 1 "/slow"
    threadDelay 50000
    atomically $ writeTVar goVar True
    first <- readUntil s isGoAway
    when early $ request s 3 "/"
    ping <- readUntil s isPing
    second <-
        if early
            then return []
            else readUntil s isGoAway <* request s 3 "/"
    rest <- collect s
    return $ first ++ ping ++ second ++ rest
  where
    request s sid path =
        sendAll s $
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing $
                    hpackEncode
                        [ (":scheme", "http")
                        , (":authority", "127.0.0.1")
                        , (":path", path)
                        , (":method", "GET")
                        ]
    isGoAway (ftyp, _, _) = ftyp == FrameGoAway
    isPing (ftyp, fh, _) = ftyp == FramePing && not (testAck (flags fh))
    -- Up to and including the first frame which satisfies the predicate;
    -- a PING is answered as it comes.
    readUntil s done = do
        mf <- recvFrame s
        case mf of
            Nothing -> return []
            Just f -> do
                answerPing s f
                if done f
                    then return $ maybe [] pure $ frameText f
                    else maybe id (:) (frameText f) <$> readUntil s done
    collect s = readUntil s (const False)
    answerPing s (FramePing, fh, p)
        | not (testAck (flags fh)) =
            sendAll s $ encodeFrame (EncodeInfo (setAck defaultFlags) 0 Nothing) $ PingFrame p
    answerPing _ _ = return ()
    frameText (FrameGoAway, fh, p)
        | Right (GoAwayFrame sid err _) <- decodeGoAwayFrame fh p =
            Just $ "GOAWAY " ++ show sid ++ " " ++ show err
    frameText (FrameRSTStream, fh, p)
        | Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p =
            Just $ "RST_STREAM " ++ show (streamId fh) ++ " " ++ show err
    frameText (FrameData, fh, _)
        | testEndStream (flags fh) = Just $ "DATA " ++ show (streamId fh) ++ " END_STREAM"
    frameText _ = Nothing

-- | A request for /slow, then GOAWAY(NO_ERROR) at once.  What the server
-- sends from then on until it closes the connection.
goAwayFromClient :: IO [String]
goAwayFromClient = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    sendAll s $
        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing) $
            HeadersFrame Nothing $
                hpackEncode
                    [ (":scheme", "http")
                    , (":authority", "127.0.0.1")
                    , (":path", "/slow")
                    , (":method", "GET")
                    ]
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            GoAwayFrame 0 NoError "going"
    collectFrames s

-- | Requests on streams 1 and 3 at once, and what the server sends until
-- it closes the connection, resets included.
twoRequestsAndCollect :: IO [String]
twoRequestsAndCollect = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let request sid =
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing $
                    hpackEncode
                        [ (":scheme", "http")
                        , (":authority", "127.0.0.1")
                        , (":path", "/")
                        , (":method", "GET")
                        ]
    sendAll s $ request 1 <> request 3
    collect s
  where
    collect s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return []
            Just (FrameRSTStream, fh, p)
                | Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p ->
                    (("RST_STREAM " ++ show (streamId fh) ++ " " ++ show err) :) <$> collect s
            Just _ -> collect s

-- | What the server sends until it closes the connection.
collectFrames :: Socket -> IO [String]
collectFrames = collect
  where
    collect s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return []
            Just (FrameHeaders, fh, _) -> (("HEADERS " ++ show (streamId fh)) :) <$> collect s
            Just (FrameData, fh, _)
                | testEndStream (flags fh) ->
                    (("DATA " ++ show (streamId fh) ++ " END_STREAM") :) <$> collect s
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    (("GOAWAY " ++ show err) :) <$> collect s
            Just _ -> collect s

server :: Server
server req aux sendResponse = case requestMethod req of
    Just "GET" -> case requestPath req of
        Just "/" -> sendResponse responseHello []
        -- A moment before the answer.
        Just "/slow" -> threadDelay 200000 >> sendResponse responseHello []
        Just "/early" -> do
            auxSendInformational
                aux
                earlyHints103
                [("link", "</style.css>; rel=preload; as=style")]
            auxSendInformational
                aux
                earlyHints103
                [("link", "</app.js>; rel=preload; as=script")]
            sendResponse responseHello []
        Just "/stream" -> sendResponse responseInfinite []
        -- Some of the body, then cancelled with an asynchronous exception.
        Just "/cancel-async" -> sendResponse responseCancelAsync []
        -- Some of the body, then the body throws.
        Just "/stream-throw" -> sendResponse responseStreamThrow []
        Just "/builder-throw" -> do
            r <- E.try $ sendResponse responseBuilderThrow []
            putMVar builderThrew $ either (const True) (const False) (r :: Either E.SomeException ())
        -- 60000 octets, a moment later.
        Just "/late-big" -> threadDelay 200000 >> sendResponse response60k []
        -- Longer than the timeout of 'runServerShortTimeout', a chunk at a time.
        Just "/drip" -> sendResponse responseDrip []
        -- Like /stream, but going quietly once the client resets it.
        Just "/endless" -> sendResponse responseEndless []
        Just "/not-modified" -> sendResponse (responseNoBody notModified304 bigLength) []
        -- A handler that fails before it responds.
        Just "/throw" -> E.throwIO $ userError "handler failed"
        -- Says it has content, and has none: malformed.
        Just "/no-content" -> sendResponse (responseNoBody ok200 bigLength) []
        Just "/big" -> sendResponse responseBig []
        Just "/push" -> do
            let pp = pushPromise "/push-pp" responsePP 0
            sendResponse responseHello [pp]
        -- A push of 20000 octets.
        Just "/push-big" -> do
            let pp = pushPromise "/push-big-pp" responsePushBig 0
            sendResponse responseHello [pp]
        -- That many octets, and the end a moment later.
        Just path
            | Just (n, "") <- B.stripPrefix "/exact/" path >>= C8.readInt ->
                sendResponse (responseExact n) []
            | Just (n, "") <- B.stripPrefix "/exact-trailers/" path >>= C8.readInt -> do
                let maker Nothing = return $ Trailers [("x-end", "1")]
                    maker _ = return $ NextTrailersMaker maker
                sendResponse (setResponseTrailersMaker (responseExact n) maker) []
        -- A push for a path of that many octets.
        Just path
            | Just (n, "") <- B.stripPrefix "/push-long/" path >>= C8.readInt ->
                sendResponse responseHello [pushPromise (longPath n) responsePP 0]
        _ -> sendResponse response404 []
    -- A handler pushing whatever it is asked: nothing to promise with.
    Just "CONNECT" -> do
        let pp = pushPromise "/push-pp" responsePP 0
        sendResponse responseHello [pp]
    Just "POST" -> case requestPath req of
        Just "/echo" -> sendResponse (responseEcho req) []
        -- How many octets of body arrived.
        -- What the handler made of the body: how long it was, or what it
        -- was told instead of the end ('recordedBody').
        Just "/record" -> do
            let count n = do
                    bs <- getRequestBodyChunk req
                    if B.null bs then return n else count (n + B.length bs)
            r <- E.try $ count (0 :: Int)
            putMVar recordedBody $ either (\e -> Left (show (e :: E.SomeException))) Right r
            sendResponse responseHello []
        Just "/count" -> do
            let count n = do
                    bs <- getRequestBodyChunk req
                    if B.null bs then return n else count (n + B.length bs)
            n <- count (0 :: Int)
            sendResponse (responseBuilder ok200 [] (byteString (C8.pack (show n)))) []
        Just "/both" -> do
            -- Read the body on the side, so that the response does not
            -- wait for it.  Once the response is out, the rest of the
            -- body is cancelled under it.
            _ <-
                forkIO $
                    let d = getRequestBodyChunk req >>= \bs -> unless (B.null bs) d
                     in void (E.try d :: IO (Either E.SomeException ()))
            sendResponse responseBoth []
        -- 60000 octets, once the whole of the request body is in.
        Just "/big-after-body" -> do
            let d = getRequestBodyChunk req >>= \bs -> unless (B.null bs) d
            d
            sendResponse response60k []
        _ -> sendResponse responseHello []
    Just "HEAD" -> case requestPath req of
        -- HEADERS, then an empty DATA frame with END_STREAM.
        Just "/data" -> sendResponse (responseBuilder ok200 bigLength mempty) []
        -- HEADERS with END_STREAM.
        _ -> sendResponse (responseNoBody ok200 bigLength) []
    _ -> sendResponse response405 []

-- | Larger than the default frame size and than the server's 32K buffer.
bigVal :: ByteString
bigVal = C8.replicate 40000 'x'

responseBig :: Response
responseBig = setResponseTrailersMaker rsp maker
  where
    rsp = responseBuilder ok200 [("x-big", bigVal)] "hello"
    maker Nothing = return $ Trailers [("x-big-trailer", bigVal)]
    maker (Just _) = return $ NextTrailersMaker maker

-- | The stream error a client raises for a malformed response, as
-- 'sendRequest' hands it on.
malformedResponse :: C.HTTP2Error -> Bool
malformedResponse (C.StreamErrorIsSent C.ProtocolError _ _) = True
malformedResponse (C.BadThingHappen se) =
    maybe False malformedResponse $ E.fromException se
malformedResponse _ = False

-- | The content-length of content that is not there.
bigLength :: ResponseHeaders
bigLength = [("content-length", "1234")]

responseHello :: Response
responseHello = responseBuilder ok200 header body
  where
    header = [("Content-Type", "text/plain")]
    body = byteString "Hello, world!\n"

earlyHints103 :: Status
earlyHints103 = mkStatus 103 "Early Hints"

responseExact :: Int -> Response
responseExact n = responseStreaming ok200 [] $ \write flush -> do
    write $ byteString $ C8.replicate n 'x'
    flush
    threadDelay 50000

-- | Of symbols taking a whole octet, or more, in the Huffman code.
longPath :: Int -> ByteString
longPath n = "/" <> C8.replicate (n - 1) '&'

responsePushBig :: Response
responsePushBig = responseBuilder ok200 [] $ byteString $ C8.replicate 20000 'p'

responsePP :: Response
responsePP = responseBuilder ok200 header body
  where
    header =
        [ ("Content-Type", "text/plain")
        , ("x-push", "True")
        ]
    body = byteString "Push\n"

-- | A streaming response that does not wait for the request body, so that
-- both ends are sending at once and either can finish first.
responseBoth :: Response
responseBoth = responseStreaming ok200 [] $ \write flush ->
    replicateM_ 50 $ write (byteString (C8.replicate 50 'b')) >> flush

responseEndless :: Response
responseEndless = responseStreaming ok200 [] body
  where
    body :: (Builder -> IO ()) -> IO () -> IO ()
    body write flush = forever (write (byteString chunk) *> flush) `E.catch` quiet
    chunk = C8.replicate 1024 'x'
    quiet :: E.SomeException -> IO ()
    quiet _ = return ()

dripChunks :: Int
dripChunks = 8

-- | A chunk every 300 milliseconds: 2.4 seconds in all.
responseDrip :: Response
responseDrip = responseStreaming ok200 [] $ \write flush ->
    replicateM_ dripChunks $ do
        write (byteString "x") >> flush
        threadDelay 300000

responseCancelAsync :: Response
responseCancelAsync = responseStreamingIface ok200 [] $ \iface -> do
    outBodyPush iface "x"
    outBodyFlush iface
    outBodyCancel iface $ Just $ E.toException AsyncCancelled

response60k :: Response
response60k = responseBuilder ok200 [] $ byteString $ B.replicate 60000 0x61

responseStreamThrow :: Response
responseStreamThrow = responseStreaming ok200 [] $ \write flush -> do
    write "partial-"
    flush
    E.throwIO $ userError "body failed"

-- | A response whose builder fails as the sender runs it.
responseBuilderThrow :: Response
responseBuilderThrow =
    responseBuilder ok200 [] $ byteString "partial-" <> byteString (error "builder failed")

-- | Whether 'sendResponse' of /builder-throw threw.
builderThrew :: MVar Bool
builderThrew = unsafePerformIO newEmptyMVar
{-# NOINLINE builderThrew #-}

responseInfinite :: Response
responseInfinite = responseStreaming ok200 header body
  where
    header = [("Content-Type", "text/plain")]
    body :: (Builder -> IO ()) -> IO () -> IO ()
    body write flush = do
        let go n = write (byteString (C8.pack (show n)) `mappend` "\n") *> flush *> go (succ n)
        go (0 :: Int)

response404 :: Response
response404 = responseNoBody notFound404 []

response405 :: Response
response405 = responseNoBody methodNotAllowed405 []

responseEcho :: Request -> Response
responseEcho req = setResponseTrailersMaker h2rsp maker
  where
    h2rsp = responseStreaming ok200 header streamingBody
    header = [("Content-Type", "text/plain")]
    mhx = getFieldValue (toToken "X-Tag") (snd (requestHeaders req))
    streamingBody write _flush = do
        loop
        mt <- getRequestTrailers req
        firstTrailerValue <$> mt `shouldBe` mhx
      where
        loop = do
            bs <- getRequestBodyChunk req
            when (bs /= "") $ do
                void $ write $ byteString bs
                loop
    maker = trailersMaker (CH.hashInit :: Context SHA1)

-- Strictness is important for Context.
trailersMaker :: Context SHA1 -> Maybe ByteString -> IO NextTrailersMaker
trailersMaker ctx Nothing = return $ Trailers [("X-SHA1", sha1)]
  where
    !sha1 = C8.pack $ show $ CH.hashFinalize ctx
trailersMaker ctx (Just bs) = return $ NextTrailersMaker $ trailersMaker ctx'
  where
    !ctx' = CH.hashUpdate ctx bs

-- | Request @/early@ with an informational handler installed, recording each
-- 103 Early Hints section and returning the final response status.
runClientEarly :: IORef [TokenHeaderTable] -> IO (Maybe Status)
runClientEarly hintsRef = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf0 ->
        C.run cliconf (conf0{confOnInformational = onInformational}) $ \sendRequest _aux ->
            sendRequest (C.requestNoBody methodGet "/early" []) (return . C.responseStatus)
  where
    cliconf = C.defaultClientConfig{C.authority = host}
    onInformational _sid tbl = modifyIORef' hintsRef (++ [tbl])

runClient :: (Socket -> BufferSize -> IO Config) -> IO ()
runClient allocConfig =
    runTCPClient host port runHTTP2Client
  where
    auth = host
    cliconf = C.defaultClientConfig{C.authority = auth}
    runHTTP2Client s =
        E.bracket
            (allocConfig s 4096)
            freeSimpleConfig
            (\conf -> C.run cliconf conf client)

    client :: C.Client ()
    client sendRequest aux =
        foldr1
            concurrently_
            [ client0 sendRequest aux
            , client1 sendRequest aux
            , client2 sendRequest aux
            , client3 sendRequest aux
            , client3' sendRequest aux
            , client3'' sendRequest aux
            , client4 sendRequest aux
            , client5 sendRequest aux
            ]

-- delay sending preface to be able to test if it is always sent first
allocSlowPrefaceConfig :: Socket -> BufferSize -> IO Config
allocSlowPrefaceConfig s size = do
    config <- allocSimpleConfig s size
    pure config{confSendAll = slowPrefaceSend (confSendAll config)}
  where
    slowPrefaceSend :: (ByteString -> IO ()) -> ByteString -> IO ()
    slowPrefaceSend orig chunk = do
        when (C8.pack "PRI" `C8.isPrefixOf` chunk) $ do
            threadDelay 10000
        orig chunk

client0 :: C.Client ()
client0 sendRequest _aux = do
    let req = C.requestNoBody methodGet "/" []
    sendRequest req $ \rsp -> do
        C.responseStatus rsp `shouldBe` Just ok200
        fmap statusMessage (C.responseStatus rsp) `shouldBe` Just "OK"

client1 :: C.Client ()
client1 sendRequest _aux = do
    let req = C.requestNoBody methodGet "/push-pp" []
    sendRequest req $ \rsp -> do
        C.responseStatus rsp `shouldBe` Just notFound404

client2 :: C.Client ()
client2 sendRequest _aux = do
    let req = C.requestNoBody methodPut "/" []
    sendRequest req $ \rsp -> do
        C.responseStatus rsp `shouldBe` Just methodNotAllowed405

client3 :: C.Client ()
client3 sendRequest _aux = do
    let hx = "b0870457df2b8cae06a88657a198d9b52f8e2b0a"
        req0 =
            C.requestFile methodPost "/echo" [("X-Tag", hx)] $
                FileSpec "test/inputFile" 0 1012731
        req = C.setRequestTrailersMaker req0 maker
    sendRequest req $ \rsp -> do
        let consumeBody = do
                bs <- C.getResponseBodyChunk rsp
                when (bs /= "") consumeBody
        consumeBody
        mt <- C.getResponseTrailers rsp
        firstTrailerValue <$> mt `shouldBe` Just hx
  where
    !maker = trailersMaker (CH.hashInit :: Context SHA1)

client3' :: C.Client ()
client3' sendRequest _aux = do
    let hx = "b0870457df2b8cae06a88657a198d9b52f8e2b0a"
        req0 = C.requestStreaming methodPost "/echo" [("X-Tag", hx)] $ \write _flush -> do
            let sendFile h = do
                    bs <- B.hGet h 1024
                    when (bs /= "") $ do
                        write $ byteString bs
                        sendFile h
            withFile "test/inputFile" ReadMode sendFile
        req = C.setRequestTrailersMaker req0 maker
    sendRequest req $ \rsp -> do
        let consumeBody = do
                bs <- C.getResponseBodyChunk rsp
                when (bs /= "") consumeBody
        consumeBody
        mt <- C.getResponseTrailers rsp
        firstTrailerValue <$> mt `shouldBe` Just hx
  where
    !maker = trailersMaker (CH.hashInit :: Context SHA1)

client3'' :: C.Client ()
client3'' sendRequest _axu = do
    let hx = "59f82dfddc0adf5bdf7494b8704f203a67e25d4a"
        req0 = C.requestStreaming methodPost "/echo" [("X-Tag", hx)] $ \write _flush -> do
            let chunk = C8.replicate (16384 * 2) 'c'
                tag = C8.replicate 16 't'
            -- I don't think 9 is important here, this is just what I have, the client hangs on receiving the last one
            replicateM_ 9 $ write $ byteString chunk
            write $ byteString tag
        req = C.setRequestTrailersMaker req0 maker
    sendRequest req $ \rsp -> do
        let consumeBody = do
                bs <- C.getResponseBodyChunk rsp
                when (bs /= "") consumeBody
        consumeBody
        mt <- C.getResponseTrailers rsp
        firstTrailerValue <$> mt `shouldBe` Just hx
  where
    !maker = trailersMaker (CH.hashInit :: Context SHA1)

client4 :: C.Client ()
client4 sendRequest _aux = do
    let req0 = C.requestNoBody methodGet "/push" []
    sendRequest req0 $ \rsp -> do
        C.responseStatus rsp `shouldBe` Just ok200
    let req1 = C.requestNoBody methodGet "/push-pp" []
    sendRequest req1 $ \rsp -> do
        C.responseStatus rsp `shouldBe` Just ok200

client5 :: C.Client ()
client5 sendRequest _aux = do
    let req0 = C.requestNoBody methodGet "/stream" []
    sendRequest req0 $ \rsp -> do
        C.responseStatus rsp `shouldBe` Just ok200
        let go n
                | n > 0 = do
                    _ <- C.getResponseBodyChunk rsp
                    go (pred n)
                | otherwise = pure ()
        go (100 :: Int)

firstTrailerValue :: TokenHeaderTable -> FieldValue
firstTrailerValue tbl = case fst tbl of
    [] -> error "firstTrailerValue"
    x : _ -> snd x

runAttack :: (C.ClientIO -> IO ()) -> IO ()
runAttack attack =
    runTCPClient host port runHTTP2Client
  where
    auth = host
    cliconf = C.defaultClientConfig{C.authority = auth}
    runHTTP2Client s =
        E.bracket
            (allocSimpleConfig s 4096)
            freeSimpleConfig
            (\conf -> C.runIO cliconf conf client)
    client cconf = return $ do
        attack cconf
        threadDelay 1000000

rapidSettings :: C.ClientIO -> IO ()
rapidSettings C.ClientIO{..} = do
    let einfo = EncodeInfo defaultFlags 0 Nothing
        bs = encodeFrame einfo $ SettingsFrame [(SettingsEnablePush, 0)]
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs

rapidPing :: C.ClientIO -> IO ()
rapidPing C.ClientIO{..} = do
    let einfo = EncodeInfo defaultFlags 0 Nothing
        opaque64 = "01234567"
        bs = encodeFrame einfo $ PingFrame opaque64
    replicateM_ 20 $ cioWriteBytes bs

rapidEmptyHeader :: C.ClientIO -> IO ()
rapidEmptyHeader C.ClientIO{..} = do
    (sid, _) <- cioCreateStream
    let einfo = EncodeInfo defaultFlags sid Nothing
        bs = encodeFrame einfo $ HeadersFrame Nothing ""
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs
    cioWriteBytes bs

-- | Each completed by a CONTINUATION, as it has to be.
rapidEmptyBlock :: C.ClientIO -> IO ()
rapidEmptyBlock C.ClientIO{..} = replicateM_ 9 $ do
    (sid, _) <- cioCreateStream
    cioWriteBytes $
        encodeFrame (EncodeInfo defaultFlags sid Nothing) $
            HeadersFrame Nothing ""
    cioWriteBytes $
        encodeFrame (EncodeInfo (setEndHeader defaultFlags) sid Nothing) $
            ContinuationFrame $
                hpackEncode getRequest

rapidEmptyData :: C.ClientIO -> IO ()
rapidEmptyData C.ClientIO{..} = do
    (sid, _) <- cioCreateStream
    let einfoH = EncodeInfo (setEndHeader defaultFlags) sid Nothing
        hdr =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/")
                , (":method", "GET")
                ]
        bsH = encodeFrame einfoH $ HeadersFrame Nothing hdr
    cioWriteBytes bsH
    let einfoD = EncodeInfo defaultFlags sid Nothing
        bsD = encodeFrame einfoD $ DataFrame ""
    cioWriteBytes bsD
    cioWriteBytes bsD
    cioWriteBytes bsD
    cioWriteBytes bsD
    cioWriteBytes bsD
    cioWriteBytes bsD
    cioWriteBytes bsD
    cioWriteBytes bsD

rapidRst :: C.ClientIO -> IO ()
rapidRst C.ClientIO{..} = do
    reset
    reset
    reset
    reset
    reset
    reset
    reset
    reset
  where
    reset = do
        (sid, _) <- cioCreateStream
        -- setEndStream for HalfClosedRemote
        let einfoH = EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing
            hdr =
                hpackEncode
                    [ (":scheme", "http")
                    , (":authority", "127.0.0.1")
                    , (":path", "/")
                    , (":method", "GET")
                    ]
            bsH = encodeFrame einfoH $ HeadersFrame Nothing hdr
        cioWriteBytes bsH
        let einfoR = EncodeInfo defaultFlags sid Nothing
            -- Only (HalfClosedRemote, NoError) is accepted.
            -- Otherwise, a stream error terminates the connection.
            bsR = encodeFrame einfoR $ RSTStreamFrame NoError
        cioWriteBytes bsR

-- | MadeYouReset (CVE-2025-8671): the same churn as 'rapidRst' without a
-- single RST_STREAM from us.  Each stream gets a handler that goes on
-- running, then a WINDOW_UPDATE overflowing its window, which the server
-- answers by resetting the stream -- giving its concurrency slot back while
-- the handler runs on.  Those resets did not count against the limit on
-- resets, so this could be kept up for as long as the peer liked.
rapidStreamError :: IO (Maybe (ErrorCode, ByteString))
rapidStreamError = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    forM_ [1, 3 .. 15] $ \sid -> do
        let einfoH = EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing
            hdr =
                hpackEncode
                    [ (":scheme", "http")
                    , (":authority", "127.0.0.1")
                    , (":path", "/stream")
                    , (":method", "GET")
                    ]
            einfoW = EncodeInfo defaultFlags sid Nothing
        sendAll s $ encodeFrame einfoH $ HeadersFrame Nothing hdr
        sendAll s $ encodeFrame einfoW $ WindowUpdateFrame maxWindowSize
    awaitGoAway s

-- | What the server says in its GOAWAY, if it sends one before closing.
awaitGoAway :: Socket -> IO (Maybe (ErrorCode, ByteString))
awaitGoAway s = do
    mf <- recvFrame s
    case mf of
        Nothing -> return Nothing
        Just (FrameGoAway, fh, p)
            | Right (GoAwayFrame _ err msg) <- decodeGoAwayFrame fh p ->
                return $ Just (err, msg)
        Just _ -> awaitGoAway s

-- | A SETTINGS_INITIAL_WINDOW_SIZE that takes an open stream's window past
-- 2^31-1.  What the server answers with: whether it reset the stream, and
-- the error in its GOAWAY.
settingsOverflow :: IO (Bool, Maybe ErrorCode)
settingsOverflow = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let sid = 1
        -- No END_STREAM: the stream stays open, waiting for the body.
        einfoH = EncodeInfo (setEndHeader defaultFlags) sid Nothing
        hdr =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/echo")
                , (":method", "POST")
                ]
    sendAll s $ encodeFrame einfoH $ HeadersFrame Nothing hdr
    -- The stream's window is now the largest there is ...
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags sid Nothing) $
            WindowUpdateFrame (maxWindowSize - defaultWindowSize)
    -- ... and one more octet of initial window takes it over.
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            SettingsFrame [(SettingsInitialWindowSize, defaultWindowSize + 1)]
    answer s False
  where
    answer s reset = do
        mf <- recvFrame s
        case mf of
            Nothing -> return (reset, Nothing)
            Just (FrameRSTStream, _, _) -> answer s True
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return (reset, Just err)
            Just _ -> answer s reset

-- | A request whose body ends with an empty trailer block.  What the
-- server answers it with.
emptyTrailers :: IO (Maybe String)
emptyTrailers = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let sid = 1
        einfoH = EncodeInfo (setEndHeader defaultFlags) sid Nothing
        hdr =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/count")
                , (":method", "POST")
                ]
        einfoT = EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing
    sendAll s $ encodeFrame einfoH $ HeadersFrame Nothing hdr
    sendAll s $ encodeFrame (EncodeInfo defaultFlags sid Nothing) $ DataFrame "body"
    sendAll s $ encodeFrame einfoT $ HeadersFrame Nothing ""
    answer s sid
  where
    answer s sid = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameHeaders, fh, _)
                | streamId fh == sid -> return $ Just "HEADERS"
            Just (FrameRSTStream, fh, p)
                | streamId fh == sid
                , Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p ->
                    return $ Just $ "RST_STREAM " ++ show err
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return $ Just $ "GOAWAY " ++ show err
            Just _ -> answer s sid

-- | A request with a content-length of 4, whose body comes in padded DATA
-- frames: "bo", "dy", and an empty one with END_STREAM.  What the server
-- answers it with: the body of its response, which is the number of octets
-- of body that arrived.
paddedBody :: IO (Maybe String)
paddedBody = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let sid = 1
        einfoH = EncodeInfo (setEndHeader defaultFlags) sid Nothing
        hdr =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/count")
                , (":method", "POST")
                , ("content-length", "4")
                ]
        padding = C8.replicate 10 '\0'
        einfoD = EncodeInfo defaultFlags sid (Just padding)
        einfoE = EncodeInfo (setEndStream defaultFlags) sid (Just padding)
    sendAll s $ encodeFrame einfoH $ HeadersFrame Nothing hdr
    sendAll s $ encodeFrame einfoD $ DataFrame "bo"
    sendAll s $ encodeFrame einfoD $ DataFrame "dy"
    sendAll s $ encodeFrame einfoE $ DataFrame ""
    answer s sid
  where
    answer s sid = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameData, fh, p)
                | streamId fh == sid -> return $ Just $ "DATA " ++ C8.unpack p
            Just (FrameRSTStream, fh, p)
                | streamId fh == sid
                , Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p ->
                    return $ Just $ "RST_STREAM " ++ show err
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return $ Just $ "GOAWAY " ++ show err
            Just _ -> answer s sid

-- | A request whose body is 2000 DATA frames of one octet each, padded to
-- 257 octets of payload, more than the stream's window in all.  Sent
-- without waiting for WINDOW_UPDATE: every octet of padding has to have
-- been given back by the time the next frame is checked.  What the server
-- answers it with: the number of octets of body that arrived.
paddingWindow :: IO (Maybe String)
paddingWindow = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let sid = 1
        einfoH = EncodeInfo (setEndHeader defaultFlags) sid Nothing
        hdr =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/count")
                , (":method", "POST")
                ]
        padding = C8.replicate 255 '\0'
        einfoD = EncodeInfo defaultFlags sid (Just padding)
        einfoE = EncodeInfo (setEndStream defaultFlags) sid Nothing
    sendAll s $ encodeFrame einfoH $ HeadersFrame Nothing hdr
    replicateM_ 2000 $ sendAll s $ encodeFrame einfoD $ DataFrame "x"
    sendAll s $ encodeFrame einfoE $ DataFrame ""
    answer s sid
  where
    answer s sid = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameData, fh, p)
                | streamId fh == sid -> return $ Just $ "DATA " ++ C8.unpack p
            Just (FrameRSTStream, fh, p)
                | streamId fh == sid
                , Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p ->
                    return $ Just $ "RST_STREAM " ++ show err
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err msg) <- decodeGoAwayFrame fh p ->
                    return $ Just $ "GOAWAY " ++ show err ++ " " ++ C8.unpack msg
            Just _ -> answer s sid

-- | 16384 octets of DATA on a stream we have half-closed, then a request
-- with a body of 16384 octets.  What the server gives back to the
-- connection window before answering the request, and the answer: the
-- number of octets of body that arrived.
refusedData :: IO (Maybe (Int, String))
refusedData = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let request sid method path flags =
            encodeFrame (EncodeInfo (flags $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing $
                    hpackEncode
                        [ (":scheme", "http")
                        , (":authority", "127.0.0.1")
                        , (":path", path)
                        , (":method", method)
                        ]
        chunk = C8.replicate 16384 'x'
    -- A response that goes on for ever keeps stream 1 in the table.
    sendAll s $ request 1 "GET" "/stream" setEndStream
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 1 Nothing) $ DataFrame chunk
    sendAll s $ request 3 "POST" "/count" id
    sendAll s $
        encodeFrame (EncodeInfo (setEndStream defaultFlags) 3 Nothing) $
            DataFrame chunk
    answer s 0
  where
    answer s n = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameWindowUpdate, fh, p)
                | streamId fh == 0
                , Right (WindowUpdateFrame w) <- decodeWindowUpdateFrame fh p ->
                    answer s (n + w)
            Just (FrameData, fh, p)
                | streamId fh == 3 -> return $ Just (n, C8.unpack p)
            Just (FrameGoAway, _, _) -> return Nothing
            Just _ -> answer s n

-- | The PUSH_PROMISE for a path of that many octets, and its CONTINUATIONs:
-- their types and payload lengths, and the field block.
promiseFor :: Int -> IO ([(FrameType, Int)], ByteString)
promiseFor n = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    sendAll s $
        encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing) $
            HeadersFrame Nothing $
                hpackEncode $
                    (":path", "/push-long/" <> C8.pack (show n))
                        : filter ((/= ":path") . fst) getRequest
    awaitPromise s
  where
    awaitPromise s = do
        mf <- recvFrame s
        case mf of
            Just (FramePushPromise, fh, p) -> block s fh FramePushPromise (B.drop 4 p) []
            Just _ -> awaitPromise s
            Nothing -> return ([], "")
    block s fh ftyp frag acc
        | testEndHeader (flags fh) = return (map fst acc', B.concat $ map snd acc')
        | otherwise = do
            mf <- recvFrame s
            case mf of
                Just (ftyp', fh', p) -> block s fh' ftyp' p ((entry, frag) : acc)
                Nothing -> return ([], "")
      where
        entry = (ftyp, payloadLength fh)
        acc' = reverse $ (entry, frag) : acc

-- | A request for /push, which comes with a push, from a peer that has
-- announced room for no streams of the server's.  What the server answers
-- it with first.
-- | The first frame the server sends on stream 1 or a PUSH_PROMISE.
connectWithPush :: [(ByteString, ByteString)] -> IO String
connectWithPush hdr = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let einfo = EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing
    sendAll s $ encodeFrame einfo $ HeadersFrame Nothing $ hpackEncode hdr
    answer s
  where
    answer s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return "closed"
            Just (FrameHeaders, fh, _) | streamId fh == 1 -> return "HEADERS"
            Just (FramePushPromise, _, _) -> return "PUSH_PROMISE"
            Just (FrameRSTStream, fh, _) | streamId fh == 1 -> return "RST_STREAM"
            Just _ -> answer s

pushNoRoom :: IO (Maybe String)
pushNoRoom = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            SettingsFrame [(SettingsMaxConcurrentStreams, 0)]
    -- The server takes our SETTINGS on board once it has acknowledged them,
    -- and before it goes on to what comes next: the answer to a PING sent
    -- after them.
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            PingFrame "12345678"
    awaitPingAck s
    let sid = 1
        einfoH = EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing
        hdr =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/push")
                , (":method", "GET")
                ]
    sendAll s $ encodeFrame einfoH $ HeadersFrame Nothing hdr
    answer s sid
  where
    awaitPingAck s = do
        mf <- recvFrame s
        case mf of
            Just (FramePing, fh, _) | testAck (flags fh) -> return ()
            Just _ -> awaitPingAck s
            Nothing -> return ()
    answer s sid = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameHeaders, fh, _)
                | streamId fh == sid -> return $ Just "HEADERS"
            Just (FramePushPromise, _, _) -> return $ Just "PUSH_PROMISE"
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return $ Just $ "GOAWAY " ++ show err
            Just _ -> answer s sid

-- | Two requests that are answered for ever, then SETTINGS that are a
-- connection error.  The last stream identifier and the error of the
-- server's GOAWAY.
goAwayLastStream :: IO (Maybe (StreamId, ErrorCode))
goAwayLastStream = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    forM_ [1, 3] $ \sid ->
        sendAll s $
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing $
                    hpackEncode
                        [ (":scheme", "http")
                        , (":authority", "127.0.0.1")
                        , (":path", "/endless")
                        , (":method", "GET")
                        ]
    -- SETTINGS_ENABLE_PUSH can only be 0 or 1.
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            SettingsFrame [(SettingsEnablePush, 2)]
    answer s
  where
    answer s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame sid err _) <- decodeGoAwayFrame fh p ->
                    return $ Just (sid, err)
            Just _ -> answer s

-- | A request with an upper-case field name on stream 1, then a good one
-- on stream 3.  What the server sends on them, up to the answer on 3.
malformedRequest :: IO [String]
malformedRequest = malformedRequestWith $ getRequest ++ [("X-Upper", "1")]

getRequest :: [(ByteString, ByteString)]
getRequest =
    [ (":scheme", "http")
    , (":authority", "127.0.0.1")
    , (":path", "/")
    , (":method", "GET")
    ]

badRequests :: [[(ByteString, ByteString)]]
badRequests =
    map
        (\kv -> getRequest ++ [kv])
        [ ("connection", "close")
        , ("transfer-encoding", "chunked")
        , ("keep-alive", "timeout=5")
        , ("proxy-connection", "keep-alive")
        , ("upgrade", "h2c")
        , ("te", "gzip")
        , ("x-value", "a\r\nb: c")
        , ("x-value", "a\nb")
        , ("x-value", "a\0b")
        , ("x: y", "a")
        , ("x y", "a")
        , ("x\r\ny", "a")
        , ("content-length", "abc")
        , ("content-length", "0abc")
        , ("content-length", "-0")
        , ("content-length", "+0")
        , ("content-length", "")
        , ("content-length", "99999999999999999999")
        ]
        ++ [ getRequest ++ [("te", "gzip"), ("te", "trailers")]
           , getRequest ++ [("content-length", "1"), ("content-length", "0")]
           , with ":path" "/ HTTP/1.1\r\nx: y"
           , with ":path" "/a b"
           , with ":method" "GET /a"
           ]
  where
    with k v = [(k', if k' == k then v else v') | (k', v') <- getRequest]

-- | Stream 1 with the given fields, then a valid request on stream 3.
malformedRequestWith :: [(ByteString, ByteString)] -> IO [String]
malformedRequestWith bad = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let request sid hdr =
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing $
                    hpackEncode hdr
    sendAll s $ request 1 bad
    sendAll s $ request 3 getRequest
    collect s
  where
    collect s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return []
            Just (FrameHeaders, fh, _)
                | streamId fh == 3 -> return ["HEADERS 3"]
            Just (FrameRSTStream, fh, p)
                | Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p ->
                    (("RST_STREAM " ++ show (streamId fh) ++ " " ++ show err) :) <$> collect s
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return ["GOAWAY " ++ show err]
            Just _ -> collect s

-- | A request whose 4000-octet field is inserted into the dynamic table
-- and referred to 16 times more, about 68 KiB decoded, then one referring
-- to it once: the SETTINGS_MAX_HEADER_LIST_SIZE the server advertises, and
-- what it answers.
bombRequest :: IO [String]
bombRequest = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let pseudo =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/")
                , (":method", "GET")
                ]
        request sid blk =
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing blk
        big = C8.replicate 4000 'a'
        -- A literal with a new name, with incremental indexing (RFC 7541,
        -- section 6.2.1): index 62 from now on.
        insert =
            B.singleton 0x40
                <> unsafePerformIO (encodeInteger 7 5)
                <> "x-big"
                <> unsafePerformIO (encodeInteger 7 (B.length big))
                <> big
        ref = B.singleton 0xbe
    sendAll s $ request 1 $ pseudo <> insert <> mconcat (replicate 16 ref)
    sendAll s $ request 3 $ pseudo <> ref
    collect s
  where
    collect s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return []
            Just (FrameSettings, fh, p)
                | not (testAck (flags fh))
                , Right (SettingsFrame alist) <- decodeSettingsFrame fh p ->
                    let lim = lookup SettingsMaxHeaderListSize alist
                     in (maybe id (\x -> (("SETTINGS_MAX_HEADER_LIST_SIZE " ++ show x) :)) lim)
                            <$> collect s
            Just (FrameHeaders, fh, _)
                | streamId fh == 3 -> return ["HEADERS 3"]
            Just (FrameRSTStream, fh, p)
                | Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p ->
                    (("RST_STREAM " ++ show (streamId fh) ++ " " ++ show err) :) <$> collect s
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return ["GOAWAY " ++ show err]
            Just _ -> collect s

-- | A request to a handler that fails, and once its stream is reset, a
-- request to one that answers: what the server says about each.
--
-- The second request goes out only after the first stream is reset, so
-- that a server with room for one stream has given the slot back if it
-- ever will.  PINGs keep the connection from timing out meanwhile.
failingHandler :: ByteString -> IO [String]
failingHandler path = runTCPClient host port $ \s -> do
    lock <- newMVar ()
    let sendFrame bs = withMVar lock $ \_ -> sendAll s bs
        request sid p =
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing $
                    hpackEncode
                        [ (":scheme", "http")
                        , (":authority", "127.0.0.1")
                        , (":path", p)
                        , (":method", "GET")
                        ]
        ping = encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ PingFrame "01234567"
        pinger = forever $ threadDelay 300000 >> sendFrame ping
    sendFrame connectionPreface
    sendFrame $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    sendFrame $ request 1 path
    withAsync pinger $ \_ -> collect s sendFrame request False
  where
    collect s sendFrame request sent = do
        mf <- recvFrame s
        case mf of
            Nothing -> return []
            Just (FrameHeaders, fh, _)
                | streamId fh == 1 -> return ["HEADERS 1"]
                | streamId fh == 3 -> return ["HEADERS 3"]
            Just (FrameRSTStream, fh, p)
                | Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p -> do
                    unless (sent || streamId fh /= 1) $ sendFrame $ request 3 "/"
                    (("RST_STREAM " ++ show (streamId fh) ++ " " ++ show err) :)
                        <$> collect s sendFrame request (sent || streamId fh == 1)
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return ["GOAWAY " ++ show err]
            Just _ -> collect s sendFrame request sent

-- | Never reading, an endless response with all the room it wants, then
-- 200000 streams over the limit: whether they all go out within 5 seconds.
unreadFlood :: IO (Maybe ())
unreadFlood = runTCPClient host port $ \s -> do
    let maxWindow = 2147483647
        request sid path =
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing $
                    hpackEncode
                        [ (":scheme", "http")
                        , (":authority", "127.0.0.1")
                        , (":path", path)
                        , (":method", "GET")
                        ]
    sendAll s connectionPreface
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            SettingsFrame [(SettingsInitialWindowSize, maxWindow)]
    sendAll s $
        encodeFrame (EncodeInfo defaultFlags 0 Nothing) $
            WindowUpdateFrame (maxWindow - defaultWindowSize)
    sendAll s $ request 1 "/endless"
    -- Time for the response to fill the socket.
    threadDelay 200000
    timeout 5000000 $
        forM_ [3, 5 .. 400001] $
            \sid -> sendAll s $ request sid "/"

-- | A literal field with a new name and incremental indexing (RFC 7541,
-- section 6.2.1): index 62 once decoded.
indexedTrailer :: ByteString
indexedTrailer = B.pack [0x40, 9] <> "x-trailer" <> B.pack [1] <> "1"

-- | HEADERS with END_STREAM on stream 1: trailers.
trailerBlock :: FrameFlags -> ByteString -> ByteString
trailerBlock flags' frag =
    encodeFrame (EncodeInfo (setEndStream flags') 1 Nothing) $
        HeadersFrame Nothing frag

-- | A GET on stream 1, and once its response is over, another HEADERS on
-- stream 1: what the server says to that.
reuseClosedStream :: IO String
reuseClosedStream = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    sendAll s $ openStreamFrame' 1
    let awaitEnd = do
            mf <- recvFrame s
            case mf of
                Just (FrameData, fh, _) | testEndStream (flags fh) -> return ()
                Just _ -> awaitEnd
                Nothing -> return ()
        collect = do
            mf <- recvFrame s
            case mf of
                Nothing -> return "closed"
                Just (FrameGoAway, fh, p)
                    | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                        return $ "GOAWAY " ++ show err
                Just _ -> collect
    awaitEnd
    -- The stream is closed once the response is out; a moment for the
    -- server to have taken it out of the table.
    threadDelay 100000
    sendAll s $ openStreamFrame' 1
    collect

-- | A GET on a stream, ending it.
openStreamFrame' :: StreamId -> ByteString
openStreamFrame' sid =
    encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
        HeadersFrame Nothing $
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/")
                , (":method", "GET")
                ]

-- | A body outgrowing its content-length, which the server resets; once it
-- has, the given trailers on that stream, then a request referring to index
-- 62 of the dynamic table.  What the server says.
trailersAfterReset :: [ByteString] -> IO [String]
trailersAfterReset trailers = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    sendAll s $ recordRequest "5"
    sendAll s $ dataFrame 1 "0123456789" False
    collect s
  where
    sendTrailers s = do
        mapM_ (sendAll s) trailers
        sendAll s $
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) 3 Nothing) $
                HeadersFrame Nothing $
                    hpackEncode
                        [ (":scheme", "http")
                        , (":authority", "127.0.0.1")
                        , (":path", "/")
                        , (":method", "GET")
                        ]
                        <> B.singleton 0xbe
    collect s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return []
            Just (FrameHeaders, fh, _)
                | streamId fh == 3 -> return ["HEADERS 3"]
            Just (FrameRSTStream, fh, p)
                | Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p -> do
                    when (streamId fh == 1) $ sendTrailers s
                    (("RST_STREAM " ++ show (streamId fh) ++ " " ++ show err) :) <$> collect s
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return ["GOAWAY " ++ show err]
            Just _ -> collect s

-- | What the handler of /record made of the body it was sent.
recordedBody :: MVar (Either String Int)
recordedBody = unsafePerformIO newEmptyMVar
{-# NOINLINE recordedBody #-}

-- | Send raw frames, and what the handler of /record made of the body.
--
-- The connection stays open until the handler has said, or it would take
-- the connection closing under it for what it is told.
recordExchange :: [ByteString] -> IO (Maybe (Either String Int))
recordExchange out = runTCPClient host port $ \s -> do
    _ <- tryTakeMVar recordedBody
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    mapM_ (sendAll s) out
    timeout 5000000 $ takeMVar recordedBody

-- | A POST to /record with the given content-length, its body to follow.
recordRequest :: ByteString -> ByteString
recordRequest cl =
    encodeFrame (EncodeInfo (setEndHeader defaultFlags) 1 Nothing) $
        HeadersFrame Nothing $
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/record")
                , (":method", "POST")
                , ("content-length", cl)
                ]

dataFrame :: StreamId -> ByteString -> Bool -> ByteString
dataFrame sid body end =
    encodeFrame (EncodeInfo flags' sid Nothing) $ DataFrame body
  where
    flags' = if end then setEndStream defaultFlags else defaultFlags

trailersFrame :: StreamId -> ByteString
trailersFrame sid =
    encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
        HeadersFrame Nothing $
            hpackEncode [("x-trailer", "1")]

-- | /endless until the server has used up the connection window, which we
-- do not open, then a request whose answer has no body: what the server
-- sends for it.  Then the windows opened a little: whether the body held
-- back goes on.
shutWindow :: IO (Maybe String)
shutWindow = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    let request sid path =
            encodeFrame (EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing) $
                HeadersFrame Nothing $
                    hpackEncode
                        [ (":scheme", "http")
                        , (":authority", "127.0.0.1")
                        , (":path", path)
                        , (":method", "GET")
                        ]
    sendAll s $ request 1 "/endless"
    used <- untilShut s 0
    if not used
        then return Nothing
        else do
            sendAll s $ request 3 "/not-modified"
            ma <- answer s
            case ma of
                Just "HEADERS 3" -> do
                    forM_ [0, 1] $ \sid ->
                        sendAll s $
                            encodeFrame (EncodeInfo defaultFlags sid Nothing) $
                                WindowUpdateFrame 1000
                    fmap ("HEADERS 3, then " ++) <$> resumed s
                _ -> return ma
  where
    resumed s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameData, fh, _)
                | streamId fh == 1 -> return $ Just "DATA 1"
            Just _ -> resumed s
    untilShut s n
        | n >= defaultWindowSize = return True
        | otherwise = do
            mf <- recvFrame s
            case mf of
                Nothing -> return False
                Just (FrameData, fh, _) -> untilShut s (n + payloadLength fh)
                Just _ -> untilShut s n
    answer s = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameHeaders, fh, _)
                | streamId fh == 3 -> return $ Just "HEADERS 3"
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return $ Just $ "GOAWAY " ++ show err
            Just _ -> answer s

-- | PRIORITY frames for 100 streams that are never opened, then a request.
-- What the server answers the request with.
idlePriority :: IO (Maybe String)
idlePriority = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    forM_ [3, 5 .. 201] $ \sid ->
        sendAll s $
            encodeFrame (EncodeInfo defaultFlags sid Nothing) $
                PriorityFrame $
                    Priority False 0 16
    let sid = 203
        einfoH = EncodeInfo (setEndStream $ setEndHeader defaultFlags) sid Nothing
        hdr =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/")
                , (":method", "GET")
                ]
    sendAll s $ encodeFrame einfoH $ HeadersFrame Nothing hdr
    answer s sid
  where
    answer s sid = do
        mf <- recvFrame s
        case mf of
            Nothing -> return Nothing
            Just (FrameHeaders, fh, _)
                | streamId fh == sid -> return $ Just "HEADERS"
            Just (FrameRSTStream, fh, p)
                | streamId fh == sid
                , Right (RSTStreamFrame err) <- decodeRSTStreamFrame fh p ->
                    return $ Just $ "RST_STREAM " ++ show err
            Just (FrameGoAway, fh, p)
                | Right (GoAwayFrame _ err _) <- decodeGoAwayFrame fh p ->
                    return $ Just $ "GOAWAY " ++ show err
            Just _ -> answer s sid

-- | Exactly so many octets off a raw connection, or fewer once it is closed.
recvAll :: Socket -> Int -> IO ByteString
recvAll s n0 = go n0 []
  where
    go 0 acc = return $ B.concat $ reverse acc
    go k acc = do
        bs <- recv s k
        if B.null bs
            then return $ B.concat $ reverse acc
            else go (k - B.length bs) (bs : acc)

-- | One frame off a raw connection, or 'Nothing' once it is closed.
recvFrame :: Socket -> IO (Maybe (FrameType, FrameHeader, ByteString))
recvFrame s = do
    mh <- recvExactly frameHeaderLength
    case mh of
        Nothing -> return Nothing
        Just h -> do
            let (ftyp, fh) = decodeFrameHeader h
            fmap (\p -> (ftyp, fh, p)) <$> recvExactly (payloadLength fh)
  where
    recvExactly n = go n []
      where
        go 0 acc = return $ Just $ B.concat $ reverse acc
        go k acc = do
            bs <- recv s k
            if B.null bs
                then return Nothing
                else go (k - B.length bs) (bs : acc)

-- | Open a stream, reset it, then open two more.  The server announced room
-- for one concurrent stream, so the third one here must be refused.
--
-- Closing a stream used to give its slot back twice -- a RST_STREAM carrying a
-- non-critical error code is closed by both 'stream' and 'processState' -- so
-- the count drifted down by one on every reset and this sequence went through
-- unchallenged.
-- | A HEADERS frame opening a stream and leaving it open, so that it goes on
-- holding a concurrency slot.
--
-- Stream identifiers are written out rather than taken from
-- 'C.cioCreateStream': the limit being overrun is the one the server
-- announced, and asking for a stream the proper way would block on that same
-- limit on this side.
openStreamFrame :: StreamId -> ByteString
openStreamFrame sid = encodeFrame einfo $ HeadersFrame Nothing hdr
  where
    einfo = EncodeInfo (setEndHeader defaultFlags) sid Nothing
    hdr =
        hpackEncode
            [ (":scheme", "http")
            , (":authority", "127.0.0.1")
            , (":path", "/")
            , (":method", "GET")
            ]

-- | A GET ending its stream, whose field block ends here or not.
headersFrame :: StreamId -> Bool -> ByteString
headersFrame sid endOfHeader =
    encodeFrame (EncodeInfo flgs sid Nothing) $
        HeadersFrame Nothing $
            hpackEncode getRequest
  where
    flgs = setEndStream $ (if endOfHeader then setEndHeader else id) defaultFlags

lastContinuation :: StreamId -> ByteString
lastContinuation sid =
    encodeFrame (EncodeInfo (setEndHeader defaultFlags) sid Nothing) $
        ContinuationFrame $
            hpackEncode [("x-last", "1")]

-- | Frames which must not come between HEADERS and CONTINUATION on stream 1.
intruders :: [(String, ByteString)]
intruders =
    [ ("PING", on 0 $ PingFrame "01234567")
    , ("SETTINGS", on 0 $ SettingsFrame [])
    , ("WINDOW_UPDATE on 0", on 0 $ WindowUpdateFrame 1)
    , ("WINDOW_UPDATE on 1", on 1 $ WindowUpdateFrame 1)
    , ("HEADERS on 3", headersFrame 3 True)
    , ("CONTINUATION on 3", lastContinuation 3)
    , ("unknown", B.pack [0, 0, 0, 0xfa, 0, 0, 0, 0, 0])
    ]
  where
    on sid = encodeFrame (EncodeInfo defaultFlags sid Nothing)

-- | Speak raw frames to the server and collect what it says back.
rawExchange :: [ByteString] -> IO [(FrameType, StreamId, ByteString)]
rawExchange out = runTCPClient host port $ \s -> do
    sendAll s connectionPreface
    sendAll s $ encodeFrame (EncodeInfo defaultFlags 0 Nothing) $ SettingsFrame []
    mapM_ (sendAll s) out
    splitFrames <$> collect mempty s
  where
    collect acc s = do
        mbs <- timeout 300000 $ recv s 4096
        case mbs of
            Just bs | not (B.null bs) -> collect (acc `B.append` bs) s
            _ -> return acc

splitFrames :: ByteString -> [(FrameType, StreamId, ByteString)]
splitFrames bs
    | B.length bs < frameHeaderLength = []
    | otherwise =
        let (h, rest) = B.splitAt frameHeaderLength bs
            (typ, FrameHeader{payloadLength, streamId}) = decodeFrameHeader h
            (body, rest') = B.splitAt payloadLength rest
         in (typ, streamId, body) : splitFrames rest'

-- | The RST_STREAM and GOAWAY frames among them, with their error codes.
resets
    :: [(FrameType, StreamId, ByteString)] -> [(FrameType, StreamId, ErrorCode)]
resets frames =
    [ (typ, sid, ec)
    | (typ, sid, body) <- frames
    , typ == FrameRSTStream || typ == FrameGoAway
    , Just ec <- [errorCodeOf typ sid body]
    ]
  where
    errorCodeOf FrameRSTStream sid body =
        case decodeRSTStreamFrame (FrameHeader (B.length body) defaultFlags sid) body of
            Right (RSTStreamFrame ec) -> Just ec
            _ -> Nothing
    errorCodeOf FrameGoAway sid body =
        case decodeGoAwayFrame (FrameHeader (B.length body) defaultFlags sid) body of
            Right (GoAwayFrame _ ec _) -> Just ec
            _ -> Nothing
    errorCodeOf _ _ _ = Nothing

-- | Open a stream and cancel it straight away, while the server is still
-- working on the response.
--
-- The sender skips a stream that is already half-closed, and used to return
-- without telling the thread that enqueued the output.  That thread sat in
-- 'syncWithSender'' on an MVar nothing would fill, so 'sendResponse' never
-- returned and the worker was only reclaimed when the timeout manager killed
-- it, seconds later.
cancelInFlight :: C.ClientIO -> IO ()
cancelInFlight C.ClientIO{..} = do
    -- setEndStream for HalfClosedRemote, so that CANCEL is accepted as a
    -- stream error rather than taken down the connection.
    let einfoH = EncodeInfo (setEndStream $ setEndHeader defaultFlags) 1 Nothing
        hdr =
            hpackEncode
                [ (":scheme", "http")
                , (":authority", "127.0.0.1")
                , (":path", "/")
                , (":method", "GET")
                ]
    cioWriteBytes $ encodeFrame einfoH $ HeadersFrame Nothing hdr
    cioWriteBytes $
        encodeFrame (EncodeInfo defaultFlags 1 Nothing) $
            RSTStreamFrame Cancel

-- | Send a malformed request, then a good one down the same connection.
--
-- RFC 9113 section 8.1.1 makes a malformed request a stream error, so the
-- server must reset that one stream and keep serving: the second request is
-- the point of the test.  The whole connection used to come down with the
-- first, taking every other stream on it along.
runStreamErrorClient :: IO ()
runStreamErrorClient = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf $ \sendRequest _aux -> do
            -- "te" may only ever be "trailers" (section 8.2.2), and unlike
            -- "connection" it is not one of the headers the sender strips.
            let bad = C.requestNoBody methodGet "/" [("te", "gzip")]
            sendRequest bad (\_ -> return ()) `shouldThrow` streamWasReset
            let good = C.requestNoBody methodGet "/" []
            sendRequest good $ \rsp ->
                C.responseStatus rsp `shouldBe` Just ok200
  where
    cliconf = C.defaultClientConfig{C.authority = host}

-- | How many octets of '/drip' arrive.
runDripClient :: IO Int
runDripClient = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf $ \sendRequest _aux -> do
            let req = C.requestNoBody methodGet "/drip" []
                count rsp n = do
                    bs <- C.getResponseBodyChunk rsp
                    if B.null bs then return n else count rsp (n + B.length bs)
            sendRequest req $ \rsp -> count rsp 0
  where
    cliconf = C.defaultClientConfig{C.authority = host}

runAsyncCancelClient :: IO ()
runAsyncCancelClient = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf $ \sendRequest _aux -> do
            let req = C.requestNoBody methodGet "/cancel-async" []
                drain rsp = do
                    bs <- C.getResponseBodyChunk rsp
                    unless (B.null bs) $ drain rsp
            sendRequest req drain `shouldThrow` streamWasReset
            let good = C.requestNoBody methodGet "/" []
            sendRequest good $ \rsp ->
                C.responseStatus rsp `shouldBe` Just ok200
  where
    cliconf = C.defaultClientConfig{C.authority = host}

runStreamThrowClient :: IO ()
runStreamThrowClient = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf $ \sendRequest _aux -> do
            let req = C.requestNoBody methodGet "/stream-throw" []
                drain rsp = do
                    bs <- C.getResponseBodyChunk rsp
                    unless (B.null bs) $ drain rsp
            sendRequest req drain `shouldThrow` resetWith C.InternalError
            let good = C.requestNoBody methodGet "/" []
            sendRequest good $ \rsp ->
                C.responseStatus rsp `shouldBe` Just ok200
  where
    cliconf = C.defaultClientConfig{C.authority = host}

runBuilderThrowClient :: IO ()
runBuilderThrowClient = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf $ \sendRequest _aux -> do
            let req = C.requestNoBody methodGet "/builder-throw" []
                drain rsp = do
                    bs <- C.getResponseBodyChunk rsp
                    unless (B.null bs) $ drain rsp
            sendRequest req drain `shouldThrow` resetWith C.InternalError
            timeout 1000000 (takeMVar builderThrew) `shouldReturn` Just True
  where
    cliconf = C.defaultClientConfig{C.authority = host}

-- | A request whose streaming body throws after "partial-": what
-- the server makes of it must not be an answer to an 8-octet body.
runRequestThrowClient :: IO ()
runRequestThrowClient = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf $ \sendRequest _aux -> do
            let req = C.requestStreaming methodPost "/count" [] $ \write flush -> do
                    write "partial-"
                    flush
                    threadDelay 10000
                    E.throwIO $ userError "body failed"
                body rsp acc = do
                    bs <- C.getResponseBodyChunk rsp
                    if B.null bs then return acc else body rsp (acc <> bs)
            r <- E.try $ sendRequest req $ \rsp -> body rsp ""
            case r :: Either C.HTTP2Error ByteString of
                Left _ -> return ()
                Right bs -> expectationFailure $ "answered: " ++ show bs
            let good = C.requestNoBody methodGet "/" []
            sendRequest good $ \rsp ->
                C.responseStatus rsp `shouldBe` Just ok200
  where
    cliconf = C.defaultClientConfig{C.authority = host}

-- | Three requests, each interrupted by 'timeout' 100 ms in, before any
-- response, on a connection window of 100000 octets.  Then a request for
-- the 60000 octets of /late-big, which must still come in full.
interruptedRequests :: (Int -> C.Request) -> IO ()
interruptedRequests mkreq = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf $ \sendRequest _aux -> do
            let body rsp n = do
                    bs <- C.getResponseBodyChunk rsp
                    if B.null bs then return n else body rsp (n + B.length bs)
            forM_ [1 .. 3] $ \i ->
                timeout 100000 (sendRequest (mkreq i) $ \rsp -> body rsp 0)
                    `shouldReturn` Nothing
            -- The interrupted responses come in meanwhile.
            threadDelay 500000
            let req = C.requestNoBody methodGet "/late-big" []
            timeout 3000000 (sendRequest req $ \rsp -> body rsp 0)
                `shouldReturn` Just 60000
  where
    cliconf =
        C.defaultClientConfig
            { C.authority = host
            , C.connectionWindowSize = 100000
            }

-- | A POST of 200000 octets to a handler that does not read them, then a
-- POST of 100000 octets to /count: what /count says.
unreadBody :: IO ByteString
unreadBody = runTCPClient host port $ \s ->
    E.bracket (allocSimpleConfig s 4096) freeSimpleConfig $ \conf ->
        C.run cliconf conf $ \sendRequest _aux -> do
            let upload path n = C.requestStreaming methodPost path [] $ \write flush ->
                    replicateM_ (n `div` 1000) $
                        write (byteString (C8.replicate 1000 'a')) >> flush
                body rsp acc = do
                    bs <- C.getResponseBodyChunk rsp
                    if B.null bs then return acc else body rsp (acc <> bs)
            -- The response read to the end, or the client would reset the
            -- stream itself ('doneWithStream') and send no more of the body.
            sendRequest (upload "/" 200000) $ \rsp ->
                body rsp ""
                    `shouldReturn` "Hello, world!\n"
            -- Time for the rest of the first body to use up what it can of
            -- the connection window.
            threadDelay 300000
            sendRequest (upload "/count" 100000) $ \rsp -> body rsp ""
  where
    cliconf = C.defaultClientConfig{C.authority = host}

resetWith :: C.ErrorCode -> Selector C.HTTP2Error
resetWith ec (C.StreamResetIsReceived ec' _) = ec == ec'
resetWith _ _ = False

streamWasReset :: Selector C.HTTP2Error
streamWasReset C.StreamResetIsReceived{} = True
streamWasReset _ = False

-- | A HEADERS frame with PADDED and PRIORITY set, six octets of payload and a
-- Pad Length of five, so that the padding covers the whole of the priority
-- fields the flag promises.
--
-- Six octets is the smallest payload the frame header check accepts for those
-- two flags together, so this gets through it; the decoder then took the five
-- priority octets out of what padding had left empty, reading off the end of
-- the buffer.  The empty ByteString is the shared one, whose pointer is null,
-- so what died was the process rather than the connection.
paddingOverPriority :: C.ClientIO -> IO ()
paddingOverPriority C.ClientIO{..} = do
    let flags = setPadded $ setPriority $ setEndHeader defaultFlags
        header = encodeFrameHeader FrameHeaders $ FrameHeader 6 flags 1
        payload = B.pack [5, 0, 0, 0, 0, 0] -- Pad Length 5, then the padding
    cioWriteBytes $ header `B.append` payload

connectionError :: C.ReasonPhrase -> C.HTTP2Error -> Bool
connectionError phrase (C.ConnectionErrorIsReceived _ _ p)
    | phrase == p = True
connectionError _ _ = False

hpackEncode :: [(ByteString, ByteString)] -> ByteString
hpackEncode kvs = foldr cat "" kvs
  where
    (k, v) `cat` b =
        B.singleton 0x10
            <> unsafePerformIO (encodeInteger 7 (B.length k))
            <> k
            <> unsafePerformIO (encodeInteger 7 (B.length v))
            <> v
            <> b

-- | Running a test server for the duration of the action, then telling it
--   to stop.  'killThread' is no good here: it does not reach a thread
--   blocked in @accept@ on Windows, where the call is a safe foreign one,
--   so the whole suite used to hang on the first of these.
-- | Closing gracefully, as an HTTP/2 server should: a reset for what
--   the peer sends after GOAWAY can wipe GOAWAY out.
gracefulSettings :: ServerSettings
gracefulSettings = defaultServerSettings{settingsClose = \s -> unsafeGracefulClose s 5000}

withServer :: (ServerSettings -> IO ()) -> IO a -> IO a
withServer runIt action = do
    stopVar <- newEmptyMVar
    done <- newEmptyMVar
    let set = gracefulSettings{settingsInstallShutdownHandler = putMVar stopVar}
    _ <- forkIO $ runIt set `E.finally` putMVar done ()
    action `E.finally` do
        join $ takeMVar stopVar
        takeMVar done
