{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Network.HTTP2.Client.Run where

import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import qualified Data.ByteString.UTF8 as UTF8
import Data.IORef
import Data.IP (IPv6)
import Network.Control (RxFlow (..), defaultMaxData)
import Network.HTTP.Semantics.Client
import Network.HTTP.Semantics.Client.Internal
import Network.HTTP.Semantics.IO
import Network.HTTP2.H2.Watchdog
import Network.Socket (SockAddr)
import qualified System.ThreadManager as T
import Text.Read (readMaybe)

import Imports
import Network.HTTP2.Frame
import Network.HTTP2.H2
import Network.HTTP2.H2.OutBodyIface

-- | Client configuration
data ClientConfig = ClientConfig
    { scheme :: Scheme
    -- ^ https or http
    , authority :: Authority
    -- ^ Server name
    , cacheLimit :: Int
    -- ^ The maximum number of incoming streams on the net
    , connectionWindowSize :: WindowSize
    -- ^ The window size of the connection.  65535 is used if smaller.
    , settings :: Settings
    -- ^ Settings
    }
    deriving (Eq, Show)

-- | The default client config.
--
-- The @authority@ field will be used to set the HTTP2 @:authority@
-- pseudo-header. In most cases you will want to override it to be equal to
-- @host@.
--
-- Further background on @authority@:
-- [RFC 3986](https://datatracker.ietf.org/doc/html/rfc3986#section-3.2) also
-- allows @host:port@, and most servers will accept this too. However, when
-- using TLS, many servers will expect the TLS SNI server name and the
-- @:authority@ pseudo-header to be equal, and for TLS SNI the server name
-- should not include the port. Note that HTTP2 explicitly /disallows/ using
-- @userinfo\@@ as part of the authority.
--
-- >>> defaultClientConfig
-- ClientConfig {scheme = "http", authority = "localhost", cacheLimit = 64, connectionWindowSize = 16777216, settings = Settings {headerTableSize = 4096, enablePush = True, maxConcurrentStreams = Just 64, initialWindowSize = 262144, maxFrameSize = 16384, maxHeaderListSize = Just 65536, pingRateLimit = 10, emptyFrameRateLimit = 4, settingsRateLimit = 4, rstRateLimit = 33, rstBurstLimit = 100}}
defaultClientConfig :: ClientConfig
defaultClientConfig =
    ClientConfig
        { scheme = "http"
        , authority = "localhost"
        , cacheLimit = 64
        , connectionWindowSize = defaultMaxData
        , settings = defaultSettings
        }

-- | Running HTTP/2 client.
run :: ClientConfig -> Config -> Client a -> IO a
run cconf conf client = runClientWith cconf conf client retry

-- | 'run', giving up once the 'STM' action succeeds: the connection is
--   closed with a GOAWAY of NO_ERROR, and what the action gave is returned
--   as 'Left'.  A client already done by then is not given up on.  The
--   action is run wherever the connection waits, and once more for what it
--   gave: it should go on succeeding once it has, as a deadline does.
--
--   The client function is the caller's code: given up on, what it waits
--   for on the connection fails, and it is killed if it has not returned
--   a second later.
--
-- @since 5.5.0
runWith :: ClientConfig -> Config -> Client a -> STM g -> IO (Either g a)
runWith cconf conf client giveUp = do
    r <- E.try $ runClientWith cconf conf client $ void giveUp
    case r of
        Right x -> return $ Right x
        -- Whatever the connection ended with, it was given up on.  Not
        -- the caller being killed, though: that goes on.
        Left (e :: E.SomeException)
            | isAsyncException e -> E.throwIO e
            | otherwise -> do
                mg <- atomically $ (Just <$> giveUp) `orElse` return Nothing
                maybe (E.throwIO e) (return . Left) mg

runClientWith :: ClientConfig -> Config -> Client a -> STM () -> IO a
runClientWith cconf@ClientConfig{..} conf client giveUp = do
    ctx <- setup cconf conf
    runH2 giveUp conf ctx $ runClient ctx
  where
    serverMaxStreams ctx = do
        mx <- maxConcurrentStreams <$> readTVarIO (peerSettings ctx)
        case mx of
            Nothing -> return maxBound
            Just x -> return x
    possibleClientStream ctx = do
        x <- serverMaxStreams ctx
        n <- oddConc <$> readTVarIO (oddStreamTable ctx)
        return (x - n)
    aux ctx =
        defaultAux
            { auxPossibleClientStreams = possibleClientStream ctx
            , auxSendPing =
                sendPing
                    ctx
                    False
                    "Haskell!" -- 8 bytes
            }
    -- The server answering is an application running (rule 3 of
    -- "Network.HTTP2.H2.Watchdog"): it may take its time, and the server
    -- is asked whether it is still there meanwhile.
    -- Masked until the stream's cleanup is in place: an asynchronous
    -- exception in between leaked its slot and the turn of its id, which
    -- every later request waits for.
    clientCore ctx req processResponse = runningApp (watchdog ctx) $ counted ctx $ E.mask $ \restore -> do
        (strm, moutobj) <- makeStream ctx scheme authority req
        case moutobj of
            Nothing -> return ()
            Just outobj -> sendRequest conf ctx strm outobj False
        -- Waiting for the response is in it too: a request interrupted
        -- there -- by 'timeout', say -- left its stream open just the same.
        restore (getResponse strm >>= processResponse) `E.finally` doneWithStream ctx strm
    -- After a GOAWAY, the connection lasts as long as a request is in
    -- 'activeRequests' ('drained').
    counted ctx =
        E.bracket_
            (atomically $ modifyTVar' (activeRequests ctx) (+ 1))
            (atomically $ modifyTVar' (activeRequests ctx) (subtract 1))
    runClient ctx = client (clientCore ctx) $ aux ctx

-- | Launching a receiver and a sender.
runIO :: ClientConfig -> Config -> (ClientIO -> IO (IO a)) -> IO a
runIO cconf@ClientConfig{..} conf@Config{..} action = do
    ctx@Context{..} <- setup cconf conf
    let putB bs = enqueueControl controlQ $ CFrames Nothing [bs]
        putR req = do
            (strm, moutobj) <- makeStream ctx scheme authority req
            case moutobj of
                Nothing -> return ()
                Just outobj -> sendRequest conf ctx strm outobj True
            return (streamNumber strm, strm)
        get = getResponse
        create = openOddStreamWait ctx
    runClient <-
        action $ ClientIO confMySockAddr confPeerSockAddr putR get putB create
    runH2 retry conf ctx runClient

-- | Called once a request is done with its stream, however it ended: once
-- 'processResponse' is, or once waiting for the response was interrupted.
--
-- A response it did not read to the end left its stream open.  The server
-- went on sending the rest of the body, which nobody would read: it held
-- the stream's slot of the server's SETTINGS_MAX_CONCURRENT_STREAMS, and
-- the octets that came in were never given back to the connection window.
-- Enough such requests, or ones whose 'processResponse' threw, and new
-- requests waited for a slot, or the connection stalled.  So such a stream
-- is reset (CANCEL), and what was left of its body is given back.
--
-- A stream still idle is one whose request is still being sent: its
-- HEADERS may not have gone out yet, and a RST_STREAM ahead of them would
-- be one on an idle stream, a connection error (RFC 9113, section 5.1).
-- So that is left until the stream opens -- the request sent, or the
-- response begun -- or closes.
doneWithStream :: Context -> Stream -> IO ()
doneWithStream ctx strm = do
    idle <- isIdle <$> readTVarIO (streamState strm)
    if idle
        then T.forkManaged (threadManager ctx) label $ do
            nowOpen <-
                atomically $
                    (True <$ (readTVar (streamState strm) >>= check . not . isIdle))
                        `orElse` (False <$ abandonedSTM ctx)
            when nowOpen $ doneWithOpenStream ctx strm
        else doneWithOpenStream ctx strm
  where
    label = "H2 done with stream " ++ show (streamNumber strm)

doneWithOpenStream :: Context -> Stream -> IO ()
doneWithOpenStream ctx strm = do
    cancelled <-
        closeIfReceiving ctx strm $ ResetByMe $ E.toException CancelledStream
    if cancelled
        then do
            enqueueControl (controlQ ctx) $
                CFrames Nothing [resetFrame Cancel $ streamNumber strm]
            giveBackUnread ctx strm
        else adjustRxWindow ctx strm

getResponse :: Stream -> IO Response
getResponse strm = do
    mRsp <-
        atomically $
            takeTMVar (streamInput strm)
                `orElse` (join (readTVar $ streamGiveUp strm) >> throwSTM RequestGivenUp)
    case mRsp of
        Left err -> E.throwIO err
        Right rsp -> return $ Response rsp

setup :: ClientConfig -> Config -> IO Context
setup ClientConfig{..} conf = do
    let clientInfo = newClientInfo scheme authority
    -- Nothing is read from the peer before 'runH2' starts the watchdog:
    -- 'exchangeSettings' only queues what this end sends.
    wd <- newH2Watchdog $ confTimeout conf
    ctx <-
        newContext
            clientInfo
            conf
            wd
            cacheLimit
            connectionWindowSize
            settings
            Nothing
    exchangeSettings ctx
    return ctx

runH2 :: STM () -> Config -> Context -> IO a -> IO a
runH2 giveUp conf ctx runClient = do
    tid <- myThreadId
    -- The last resort, if the connection does not finish by itself after
    -- it timed out: only when 'confReadN' or 'confSendAll' cannot give up.
    let lastResort
            | isJust (confReadNWith conf) && isJust (confSendAllWith conf) = return ()
            | otherwise = E.throwTo tid $ LastResort ConnectionIsTimeout
        supervised =
            withWatchdog (watchdog ctx) lastResort $
                E.try runAll >>= closureClient conf ctx
    lastResortAsError $ stopAfterAndWait ctx supervised $ \res -> do
        closeUnprocessed ctx
        closeAllStreams (oddStreamTable ctx) (evenStreamTable ctx) res
  where
    runReceiver = frameReceiver ctx conf
    runSender = frameSender ctx conf
    runClientReceiver = do
        labelMe "H2 ClientReceiver"
        -- The receiver is a library thread, stopped with a grace; the
        -- client is the user's, killed when the connection ends.  They were
        -- async's, which no manager saw, and killed at once on leaving.
        ar <- forkCore ctx "H2 receiver" runReceiver
        ac <- T.forkManagedResult (appThreadManager ctx) "H2 client" runClient
        er <- T.waitEitherManaged ar ac
        case er of
            -- Stopped rather than killed, so that what it was reading
            -- is not cut short; the sender ends once it has.
            Right r -> do
                stopReceiver ctx $ T.managedThreadId ar
                return r
            Left err -> do
                -- Unused for the timeout: the connection goes away
                -- as if the server had said so.
                unused <- case E.fromException err of
                    Just ConnectionIsTimeout -> isIdling $ watchdog ctx
                    _ -> return False
                when unused $ void $ goingAway ctx 0
                goingaway <- isJust <$> readTVarIO (peerGoAway ctx)
                case E.fromException err of
                    -- The connection has run its course after the
                    -- server's GOAWAY.  The client function is let
                    -- finish, rather than killed with it: every
                    -- request it makes from here is refused, and
                    -- one still waiting is failed now.
                    Just e
                        | goingaway
                        , closedNormally e || unused -> do
                            closeUnprocessed ctx
                            closeAllStreams
                                (oddStreamTable ctx)
                                (evenStreamTable ctx)
                                (Just err)
                            givingUpOn ac
                    _ -> E.throwIO err
              where
                closedNormally ConnectionIsClosed = True
                closedNormally _ = False

    -- When 'runClientReceiver' terminates, it is important we give the sender
    -- a chance to terminate cleanly also (it's possible the client terminated
    -- but there are still some messages in the queue to be sent).
    --
    -- If the client terminated successfully, we ignore any other errors in the
    -- sender (indeed, any exception here might simply be that the background
    -- threads were cancelled /because/ the client terminated).
    --
    -- If the sender terminates first, it failed, and no request can go out
    -- any more: the client is stopped and the sender's error reported, rather
    -- than the client left waiting on a connection nothing sends on.
    -- Waiting for a thread still given up on.
    givingUpOn m =
        atomically $
            (T.waitManagedSTM m >>= either throwSTM return)
                `orElse` (giveUp >> throwSTM givenUpConnection)
    runAll = do
        as <- forkCore ctx "H2 sender" runSender
        -- Ending abnormally, the sender is stopped before the caller
        -- closes the connection with GOAWAY.
        (`E.onException` abandonConnection ctx as) $ do
            ac <- forkCore ctx "H2 client receiver" runClientReceiver
            r <-
                atomically $
                    T.waitEitherManagedSTM as ac `orElse` (giveUp >> throwSTM givenUpConnection)
            case r of
                -- The sender's last writes still give up: a server which
                -- stops reading would otherwise hold the client for ever.
                Right x -> givingUpOn as >> return x
                Left e -> do
                    -- The sender also finishes, normally, as soon as the
                    -- receiver is done and the queues are empty, and may
                    -- get there before the client side is seen to.  Only
                    -- with the receiver still running did it fail.
                    done <- readTVarIO $ receiverDone ctx
                    case done of
                        Just _ -> givingUpOn ac
                        Nothing -> E.throwIO e

makeStream
    :: Context
    -> Scheme
    -> Authority
    -> Request
    -> IO (Stream, Maybe OutObj)
makeStream ctx@Context{..} scheme auth (Request req) = do
    -- Checking push promises
    let hdr0 = outObjHeaders req
        method = fromMaybe (error "makeStream:method") $ lookup ":method" hdr0
        path = fromMaybe (error "makeStream:path") $ lookup ":path" hdr0
    mstrm0 <- atomically $ takeEvenCache evenStreamTable method path
    case mstrm0 of
        Just strm0 -> do
            atomically $ writeTVar (streamGiveUp strm0) $ outObjGiveUp req
            return (strm0, Nothing)
        Nothing -> do
            -- Arch/Sender is originally implemented for servers where
            -- the ordering of responses can be out-of-order.
            -- But for clients, the ordering must be maintained.
            -- To implement this, 'outputQStreamID' is used.
            let isIPv6 = isJust (readMaybe auth :: Maybe IPv6)
                auth'
                    | isIPv6 = "[" <> UTF8.fromString auth <> "]"
                    | otherwise = UTF8.fromString auth
            let hdr1, hdr2 :: [Header]
                hdr1
                    | scheme /= "" = (":scheme", scheme) : hdr0
                    | otherwise = hdr0
                hdr2
                    | auth /= "" = (":authority", auth') : hdr1
                    | otherwise = hdr1
                req' = req{outObjHeaders = hdr2}
            -- FLOW CONTROL: SETTINGS_MAX_CONCURRENT_STREAMS: send: respecting peer's limit
            (_sid, newstrm) <- openOddStreamWaitWith ctx $ outObjGiveUp req
            writeIORef (streamRequestMethod newstrm) $ Just method
            atomically $ writeTVar (streamGiveUp newstrm) $ outObjGiveUp req
            return (newstrm, Just req')

sendRequest :: Config -> Context -> Stream -> OutObj -> Bool -> IO ()
sendRequest Config{..} ctx@Context{..} strm OutObj{..} io = do
    let sid = streamNumber strm
    (mnext, mq) <- (`E.onException` abandon sid) $ case outObjBody of
        OutBodyNone -> return (Nothing, Nothing)
        OutBodyFile (FileSpec path fileoff bytecount) -> do
            (pread, sentinel) <- confPositionReadMaker path
            let next = fillFileBodyGetNext pread fileoff bytecount sentinel
            return (Just next, Nothing)
        OutBodyBuilder builder -> do
            let next = fillBuilderBodyGetNext builder
            return (Just next, Nothing)
        OutBodyStreaming strmbdy -> do
            q <- sendStreaming ctx strm $ \iface ->
                outBodyUnmask iface $ strmbdy (outBodyPush iface) (outBodyFlush iface)
            let next = nextForStreaming q
            return (Just next, Just q)
        OutBodyStreamingIface strmbdy -> do
            q <- sendStreaming ctx strm strmbdy
            let next = nextForStreaming q
            return (Just next, Just q)
    let ot = OHeader outObjHeaders mnext outObjTrailers
    if io
        then do
            let out = makeOutputIO ctx strm mq ot
            pushOutput sid out `E.onException` abandon sid
        else do
            (pop, out) <- makeOutput strm mq ot
            pushOutput sid out `E.onException` abandon sid
            lc <- newLoopCheck strm mq
            -- What goes wrong reaches the request through its stream, reset
            -- for it; thrown on here, it was printed as well.
            T.forkManagedUnmask threadManager label $ \unmask ->
                unmask (syncWithSender' ctx pop lc) `E.catch` \(e :: E.SomeException) ->
                    when (isAsyncException e) $ E.throwIO e
  where
    label = "H2 request sender for stream " ++ show (streamNumber strm)
    -- The turn of a stream skipped by 'abandon' never comes once the
    -- connection has ended, so that ends the wait as well.
    pushOutput sid out = atomically $ turn `orElse` giveUp `orElse` waitOddClosed oddStreamTable
      where
        turn = do
            sidOK <- readTVar outputQStreamID
            check (sidOK == sid)
            writeTVar outputQStreamID (sid + 2)
            enqueueOutputSTM outputQ out
        giveUp = outObjGiveUp >> throwSTM RequestGivenUp
    -- The request failed before it was queued -- the file of a
    -- 'requestFile' could not be opened, say, or the thread was killed while
    -- waiting for its turn.  Its stream id was taken but nothing went out on
    -- it, and requests go out in stream id order: 'pushOutput' waits for
    -- 'outputQStreamID' to reach its own id.  Left as it was, that turn never
    -- came, so every later request waited for ever, and the stream held its
    -- concurrency slot.  So the stream is taken out of the table, and a
    -- thread passes its turn on once it arrives; the id goes unused, which a
    -- later, higher one closes implicitly (RFC 9113, section 5.1.1).
    abandon sid = do
        closed ctx strm Killed
        T.forkManaged threadManager ("H2 skipping stream " ++ show sid) $
            atomically $
                T.waitStoppingSTM threadManager `orElse` do
                    sidOK <- readTVar outputQStreamID
                    check (sidOK == sid)
                    writeTVar outputQStreamID (sid + 2)

sendStreaming
    :: Context
    -> Stream
    -> (OutBodyIface -> IO ())
    -> IO StreamingQ
sendStreaming ctx@Context{..} strm strmbdy = do
    q <- newStreamingQ
    T.forkManagedUnmask appThreadManager label $ \unmask ->
        quietOnEnd $ withOutBodyIface ctx strm q unmask strmbdy
    return q
  where
    label = "H2 request streaming sender for stream " ++ show (streamNumber strm)

exchangeSettings :: Context -> IO ()
exchangeSettings Context{..} = do
    connRxWS <- fromIntegral . rxfBufSize <$> readIORef rxFlow
    let frames = makeNegotiationFrames mySettings connRxWS
        setframe = CFrames Nothing (connectionPreface : frames)
    writeIORef myFirstSettings True
    enqueueControl controlQ setframe

data ClientIO = ClientIO
    { cioMySockAddr :: SockAddr
    , cioPeerSockAddr :: SockAddr
    , cioWriteRequest :: Request -> IO (StreamId, Stream)
    , cioReadResponse :: Stream -> IO Response
    , cioWriteBytes :: ByteString -> IO ()
    , cioCreateStream :: IO (StreamId, Stream)
    }
