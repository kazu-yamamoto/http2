{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Network.HTTP2.H2.Context where

import Control.Concurrent (ThreadId, forkIO)
import Control.Concurrent.STM
import qualified Control.Exception as E
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Network.Control
import Network.HTTP.Semantics.Client.Internal (RequestGivenUp (..))
import Network.Socket (SockAddr)
import qualified System.ThreadManager as T

import Imports hiding (insert)
import Network.HPACK
import Network.HTTP2.Frame
import Network.HTTP2.H2.EncodeFrame (pingFrame)
import Network.HTTP2.H2.Queue
import Network.HTTP2.H2.Settings
import Network.HTTP2.H2.Stream
import Network.HTTP2.H2.StreamTable
import Network.HTTP2.H2.TokenBucket
import Network.HTTP2.H2.Types
import Network.HTTP2.H2.Watchdog

data Role = Client | Server deriving (Eq, Show)

----------------------------------------------------------------

-- | Telling a connection's threads to stop, and seeing them out before
--   returning to a caller which tears the connection down under them.
--
-- The cleanup comes first: it closes the streams, which is how the
-- application's threads waiting on the connection are told it has ended
-- ('waitEnded').  They are given 'appGrace' to return, and the ones still
-- running user code after that are killed, as user code is.  An
-- asynchronous exception kills them at once.  The library's threads are
-- then told, and return by themselves; one which has not after
-- 'stopTimeout' is killed as the last resort.
--
-- The waits are capped because an application which never stops would
-- otherwise keep this from ever returning.
stopAfterAndWait
    :: Context -> IO a -> (Maybe E.SomeException -> IO ()) -> IO a
stopAfterAndWait Context{threadManager, appThreadManager} action cleanup =
    T.stopGracefullyAfter threadManager stopTimeout app $ \_ ->
        waitFor threadManager
  where
    app = T.stopAfterWithResult appThreadManager closing $ \r -> do
        waitFor appThreadManager
        either E.throwIO return r
    closing = E.mask $ \restore -> do
        r <- E.try $ restore action
        cleanup $ either Just (const Nothing) r
        case r of
            Left e | isAsyncException e -> return ()
            _ -> void $ T.waitUntilAllGoneFor appThreadManager appGrace
        either E.throwIO return r
    waitFor mgr = void $ T.waitUntilAllGoneFor mgr stopTimeout

-- | Throwing why the connection ended, once it has, rather than waiting:
--   'closeAllStreams' closes the tables.
waitEnded :: Context -> STM a
waitEnded Context{oddStreamTable} = waitOddClosed oddStreamTable

-- | Throwing why the connection ended if it has, and nothing otherwise.
refuseIfEnded :: Context -> STM ()
refuseIfEnded Context{oddStreamTable} = refuseIfOddClosed oddStreamTable

-- | Succeeding once the connection has ended, for a wait ending quietly.
endedSTM :: Context -> STM ()
endedSTM ctx = waitEnded ctx `catchSTM` quiet
  where
    quiet :: E.SomeException -> STM ()
    quiet _ = return ()

-- | Forking one of the connection's own threads: of 'threadManager', so
--   that it is stopped with a grace, but not counted as one of the
--   threads the sender waits for before it closes ('otherThreadsGone').
forkCore :: Context -> String -> IO a -> IO (T.Managed a)
forkCore Context{..} label io =
    -- Counted from inside, so that a thread the stopped manager never
    -- runs is not counted for ever.
    T.forkManagedResult threadManager label $
        E.bracket_
            (atomically $ modifyTVar' coreThreads (+ 1))
            (atomically $ modifyTVar' coreThreads (subtract 1))
            io

-- | Telling the receiver and the sender to stop at once, as the connection
--   ends abnormally, and waiting a second at most for the sender, whose
--   writes give up on it: a last GOAWAY is not to be written alongside it.
abandonConnection :: Context -> T.Managed a -> IO ()
abandonConnection Context{abandoned} sender = do
    atomically $ writeTVar abandoned True
    late <- registerDelay 1000000
    atomically $ void (T.waitManagedSTM sender) `orElse` (readTVar late >>= check)

-- | Fires once the connection is abandoned or its manager stopped.
abandonedSTM :: Context -> STM ()
abandonedSTM Context{abandoned, threadManager} =
    (readTVar abandoned >>= check) `orElse` T.waitStoppingSTM threadManager

-- | Whether the threads of 'threadManager' other than 'forkCore''s are gone.
otherThreadsGone :: Context -> STM Bool
otherThreadsGone Context{..} = do
    n <- T.countManaged threadManager
    core <- readTVar coreThreads
    return $ n <= core

-- | How long the threads are given to end after they have been told to.
--   Unwinding takes milliseconds; this is for one that does not stop.
stopTimeout :: Int
stopTimeout = 5000000

-- | How long the application's threads are given to return once the
--   connection has ended, before they are killed.
appGrace :: Int
appGrace = 1000000

----------------------------------------------------------------

data RoleInfo = RIS ServerInfo | RIC ClientInfo

type Launch = Context -> Stream -> InpObj -> IO ()

newtype ServerInfo = ServerInfo
    { launch :: Launch
    }

data ClientInfo = ClientInfo
    { scheme :: ByteString
    , authority :: Authority
    }

toServerInfo :: RoleInfo -> ServerInfo
toServerInfo (RIS x) = x
toServerInfo _ = error "toServerInfo"

toClientInfo :: RoleInfo -> ClientInfo
toClientInfo (RIC x) = x
toClientInfo _ = error "toClientInfo"

newServerInfo :: Launch -> RoleInfo
newServerInfo = RIS . ServerInfo

newClientInfo :: ByteString -> Authority -> RoleInfo
newClientInfo scm auth = RIC $ ClientInfo scm auth

----------------------------------------------------------------

{- FOURMOLU_DISABLE -}
-- | The context for HTTP/2 connection.
data Context = Context
    { role               :: Role
    , roleInfo           :: RoleInfo
    , -- Settings
      mySettings         :: Settings
    , myFirstSettings    :: IORef Bool
    , mySettingsAcked    :: IORef Bool
    -- ^ Until then, the peer goes by the defaults.
    , peerSettings       :: TVar Settings
    , oddStreamTable     :: TVar OddStreamTable
    , evenStreamTable    :: TVar EvenStreamTable
    , continued          :: IORef (Maybe HeaderContinuation)
    , myStreamId         :: TVar StreamId
    , peerStreamId       :: IORef StreamId
    , peerLastStreamId   :: TVar StreamId
    , outputBufferLimit  :: IORef Int
    , outputQ            :: TQueue Output
    -- ^ Invariant: Each stream will only ever have at most one 'Output'
    -- object in this queue at any moment.
    , outputQStreamID    :: TVar StreamId
    , controlQ           :: ControlQ
    , encodeDynamicTable :: DynamicTable
    , decodeDynamicTable :: DynamicTable
    , -- the connection window for sending data
      txFlow             :: TVar TxFlow
    , rxFlow             :: IORef RxFlow
    , pingRate           :: Rate
    , settingsRate       :: Rate
    , emptyFrameRate     :: Rate
    , rstBucket          :: TokenBucket
    , mySockAddr         :: SockAddr
    , peerSockAddr       :: SockAddr
    , threadManager      :: T.ThreadManager
    -- ^ The library's own threads, which end by themselves once the
    --   manager is stopped ('T.waitStoppingSTM').
    , appThreadManager   :: T.ThreadManager
    -- ^ The threads which run the application's code, which knows
    --   nothing of that: they are killed.
    , coreThreads        :: TVar Int
    -- ^ How many of 'threadManager''s are the connection's own: the
    --   receiver, the sender and the like ('forkCore').
    , receiverDone       :: TVar (Maybe E.SomeException)
    , stopReceiving      :: TVar Bool
    -- ^ Set to end the receiver at the next frame: see 'stopReceiver'.
    , abandoned          :: TVar Bool
    -- ^ Set to end the receiver and the sender at once: see 'abandonConnection'.
    , receiverStoppable  :: Bool
    -- ^ Whether the receiver's reads give up on 'stopReceiving'.
    , appDone            :: STM Bool
    -- ^ Server only: set by 'sioDone' once a 'runIO' application has
    --   nothing more to send.  Never for 'run' and clients.
    , informationalCallback :: StreamId -> TokenHeaderTable -> IO ()
    -- ^ Client only: called when a 1xx informational response (e.g. 103 Early
    --   Hints) is received, ahead of the final response. Copied from
    --   'confOnInformational'; no-op by default.
    , peerGoAway         :: TVar (Maybe StreamId)
    -- ^ The last stream identifier of the peer's GOAWAY(NO_ERROR), once
    --   one has come: see 'goingAway'.
    , myGoAway           :: TVar (Maybe StreamId)
    -- ^ Server only: the last stream identifier of our GOAWAY(NO_ERROR),
    --   once we have sent one: see 'admitPeerStream'.
    , pingAcked          :: TVar ByteString
    -- ^ The payload of the last PING the peer acknowledged.
    , activeRequests     :: TVar Int
    -- ^ Client only: requests whose 'processResponse' has not returned.
    --   A response can be complete, its stream gone from the table, and
    --   its body still being read.
    , resetByMe          :: IORef IntSet.IntSet
    -- ^ Server only: the latest streams of the peer's we have reset, gone
    --   from the stream table: see 'wasResetByMe'.
    , watchdog           :: H2Watchdog
    -- ^ The timeout supervisor of this connection, for 'confTimeout'.
    }
{- FOURMOLU_ENABLE -}

-- | Header/trailer continuation
--
-- RFC 9113 says "Other frames (from any stream) MUST NOT occur between the
-- HEADERS frame and any CONTINUATION frames that might follow". This is used to
-- implement this requirement.
--
-- It also accumulates the fragments of the block. These are connection-level
-- state: the block must be decoded even if its stream is reset before the
-- block is complete, since it may modify the dynamic table.
data HeaderContinuation = HeaderContinuation
    { hcStreamId :: StreamId
    , hcBlock :: PartialHeaderBlock
    , hcEndOfStream :: Bool
    -- ^ END_STREAM, from the HEADERS frame that started the block
    , hcPromised :: Maybe StreamId
    -- ^ The promised stream, if PUSH_PROMISE started the block
    }

----------------------------------------------------------------

{- FOURMOLU_DISABLE -}
newContext
    :: RoleInfo
    -> Config
    -> H2Watchdog
    -> Int
    -> Int
    -> Settings
    -> Maybe (STM Bool)
    -> IO Context
newContext roleInfo Config{..} watchdog cacheSiz connRxWS mySettings mdone = do
    myFirstSettings <- newIORef False
    mySettingsAcked <- newIORef False
    -- Peer: The spec defines max concurrency is infinite unless
    -- SETTINGS_MAX_CONCURRENT_STREAMS is exchanged.
    -- But it is vulnerable, so we set the limitations.
    peerSettings <-
        newTVarIO baseSettings{maxConcurrentStreams = Just defaultMaxStreams}
    oddStreamTable    <- newTVarIO emptyOddStreamTable
    evenStreamTable   <- newTVarIO (emptyEvenStreamTable cacheSiz)
    continued         <- newIORef Nothing
    myStreamId        <- newTVarIO sid0
    peerStreamId      <- newIORef 0
    peerLastStreamId  <- newTVarIO 0
    outputBufferLimit <- newIORef buflim
    outputQ           <- newTQueueIO
    outputQStreamID   <- newTVarIO sid0
    controlQ          <- newControlQ
    -- My SETTINGS_HEADER_TABLE_SIZE.  A smaller one than the default is
    -- applied once it is acknowledged ('onSettingsAck').
    encodeDynamicTable <- newDynamicTableForEncoding defaultDynamicTableSize
    decodeDynamicTable <-
        newDynamicTableForDecoding
            (max defaultDynamicTableSize $ headerTableSize mySettings)
            4096
    -- Bound the decoded size of a field block: a near-empty field or a
    -- Cookie referenced thousands of times is cheap on the wire but large
    -- once decoded (CVE-2026-49975).  Our own advertised limit is enforced
    -- when one is set, and a default is used otherwise.
    setHeaderListSizeLimit
        (Just (headerListSizeLimit mySettings))
        decodeDynamicTable
    txFlow          <- newTVarIO (newTxFlow $ fromIntegral defaultWindowSize) -- 64K
    -- Only WINDOW_UPDATE changes the window of 65535 a connection starts
    -- with, and never makes it smaller (RFC 9113, section 6.9.2).
    rxFlow          <- newIORef (newRxFlow $ fromIntegral $ max defaultWindowSize connRxWS)
    pingRate        <- newRate
    settingsRate    <- newRate
    emptyFrameRate  <- newRate
    rstBucket       <- newTokenBucket $ rstBucketSize mySettings
    let mySockAddr   = confMySockAddr
    let peerSockAddr = confPeerSockAddr
    threadManager   <- T.newThreadManager
    appThreadManager <- T.newThreadManager
    coreThreads     <- newTVarIO 0
    receiverDone    <- newTVarIO Nothing
    stopReceiving   <- newTVarIO False
    abandoned       <- newTVarIO False
    let receiverStoppable = isJust confReadNWith
    let informationalCallback = confOnInformational
    let appDone = fromMaybe (return False) mdone
    peerGoAway      <- newTVarIO Nothing
    myGoAway        <- newTVarIO Nothing
    pingAcked       <- newTVarIO ""
    activeRequests  <- newTVarIO 0
    resetByMe       <- newIORef IntSet.empty
    -- A PING, for the watchdog to ask a quiet peer if it is there.
    setProbe watchdog $
        enqueueControl controlQ $ CFrames Nothing [pingFrame False keepAlivePing]
    return Context{..}
  where
    role = case roleInfo of
        RIC{} -> Client
        _ -> Server
    sid0
        | role == Client = 1
        | otherwise = 2
    dlim = defaultPayloadLength + frameHeaderLength
    buflim
        | confBufferSize >= dlim = dlim
        | otherwise = confBufferSize
{- FOURMOLU_ENABLE -}

----------------------------------------------------------------

-- | Ending the receiver as at end of input, once the streams it reads for
--   are done: in 'STM' when its reads can give up, by an exception to it
--   otherwise, as the last resort for a 'confReadN' which cannot.
stopReceiver :: Context -> ThreadId -> IO ()
stopReceiver Context{stopReceiving, receiverStoppable} receiver
    | receiverStoppable = atomically $ writeTVar stopReceiving True
    -- Thrown from a thread of its own: a receiver in a foreign call would
    -- hold the caller until it returned.
    | otherwise = void $ forkIO $ E.throwTo receiver $ LastResort ConnectionIsClosed

----------------------------------------------------------------

-- | Fires once the receiver has been told to stop, or the connection is
--   abandoned.
receiverStopped :: Context -> STM ()
receiverStopped ctx@Context{stopReceiving} =
    (readTVar stopReceiving >>= check) `orElse` abandonedSTM ctx

----------------------------------------------------------------

isClient :: Context -> Bool
isClient ctx = role ctx == Client

isServer :: Context -> Bool
isServer ctx = role ctx == Server

----------------------------------------------------------------

getMyNewStreamId :: Context -> STM StreamId
getMyNewStreamId Context{..} = do
    n <- readTVar myStreamId
    -- Used up: a new connection is needed (RFC 9113, section 5.1.1).
    when (n > maxStreamId) $ throwSTM $ RequestIsUnprocessed Nothing
    writeTVar myStreamId $ n + 2
    return n
  where
    maxStreamId = 2147483647 -- 31 bits

getPeerStreamID :: Context -> IO StreamId
getPeerStreamID ctx = readIORef $ peerStreamId ctx

setPeerStreamID :: Context -> StreamId -> IO ()
setPeerStreamID ctx sid = writeIORef (peerStreamId ctx) sid

----------------------------------------------------------------

getPeerLastStreamId :: Context -> IO StreamId
getPeerLastStreamId ctx = readTVarIO $ peerLastStreamId ctx

-- | Counting a stream of the peer's towards the last stream identifier,
--   unless our GOAWAY has gone out below it.  Answers whether it is
--   admitted; one that is not must be refused, not processed.
admitPeerStream :: Context -> StreamId -> IO Bool
admitPeerStream Context{peerLastStreamId, myGoAway} sid = atomically $ do
    mlast <- readTVar myGoAway
    case mlast of
        Just lastSid | sid > lastSid -> return False
        _ -> do
            modifyTVar' peerLastStreamId $ max sid
            return True

----------------------------------------------------------------

{-# INLINE setStreamState #-}
setStreamState :: Context -> Stream -> StreamState -> IO ()
setStreamState _ Stream{streamNumber, streamState} newState = atomically $ do
    oldState <- readTVar streamState
    informReplaced streamNumber oldState newState
    writeTVar streamState newState

-- | Replacing the open state of a stream as the receiver moves it on, from
-- headers to body.
--
-- The receiver reads a stream's state, works out the next one from the
-- frame, and writes it back -- in a transaction of its own.  In between, the
-- sender may have half-closed the stream on our side ('halfClosedLocal',
-- which records it as @Open (Just cc) _@) or closed it.  Writing the whole
-- state back undid that: the half-close was lost, the peer's END_STREAM then
-- took the stream to half-closed (remote) rather than closed, and it stayed
-- in the stream table, holding its concurrency slot for good.  With both ends
-- streaming at once -- gRPC-style -- a client ran out of streams and a
-- server refused every new one.
--
-- So only the open state is replaced, keeping whatever the sender recorded
-- about our side, and a stream that is no longer open is left alone.
setOpenState :: Context -> Stream -> OpenState -> IO ()
setOpenState _ Stream{streamNumber, streamState} o = atomically $ do
    oldState <- readTVar streamState
    case oldState of
        Open hcl _ -> do
            let newState = Open hcl o
            informReplaced streamNumber oldState newState
            writeTVar streamState newState
        _otherwise -> return ()

-- | Inform consumers of any streams that we close
informReplaced :: StreamId -> StreamState -> StreamState -> STM ()
informReplaced streamNumber oldState newState =
    case (oldState, newState) of
        (Open _ (Body q _ _ _), Open _ (Body q' _ _ _))
            | q == q' ->
                -- The stream stays open with the same body; nothing to do
                return ()
        (Open _ (Body q _ _ _), Closed cc) ->
            writeTQueue q $ Left $ closedCodeToException streamNumber cc
        (Open _ (Body q _ _ _), _) ->
            -- The stream is opened with a /new/ body
            writeTQueue q $ Left $ E.toException ConnectionIsClosed
        _otherwise ->
            -- The stream wasn't open to start with; nothing to do
            return ()

-- | Opening an idle stream.
--
-- Only an idle one: the receiver checks that the stream is idle and then
-- opens it, and a client's request stream stays idle while the request is
-- being sent -- so by the time it opens the stream for the response's
-- HEADERS, the sender may already have half-closed it ('halfClosedLocal'
-- turns an idle stream into @Open (Just cc) JustOpened@).  Opening it over
-- that lost the half-close, with the same result as described at
-- 'setOpenState'.
opened :: Context -> Stream -> IO ()
opened _ Stream{streamState} = atomically $ modifyTVar' streamState open
  where
    open Idle = Open Nothing JustOpened
    open st = st

halfClosedRemote :: Context -> Stream -> IO ()
halfClosedRemote ctx stream = halfClosedRemoteAtomically ctx stream $ return ()

-- | 'halfClosedRemote' in the transaction which hands the end of the body
--   to its reader, so that a reader which has seen the end never finds the
--   stream open, and resets it as one it did not read to the end.
halfClosedRemoteAtomically :: Context -> Stream -> STM a -> IO a
halfClosedRemoteAtomically ctx stream@Stream{streamState} deliver = do
    (a, closingCode) <- atomically $ do
        a <- deliver
        closingCode <- stateTVar streamState closeHalf
        return (a, closingCode)
    traverse_ (closed ctx stream) closingCode
    return a
  where
    closeHalf :: StreamState -> (Maybe ClosedCode, StreamState)
    closeHalf x@(Closed _) = (Nothing, x)
    closeHalf (Open (Just cc) _) = (Just cc, Closed cc)
    closeHalf _ = (Nothing, HalfClosedRemote)

halfClosedLocal :: Context -> Stream -> ClosedCode -> IO ()
halfClosedLocal ctx stream@Stream{streamState} cc = do
    shouldFinalize <- atomically $ stateTVar streamState closeHalf
    when shouldFinalize $
        closed ctx stream cc
  where
    closeHalf :: StreamState -> (Bool, StreamState)
    closeHalf x@(Closed _) = (False, x)
    closeHalf HalfClosedRemote = (True, Closed cc)
    closeHalf (Open Nothing o) = (False, Open (Just cc) o)
    closeHalf _ = (False, Open (Just cc) JustOpened)

-- | Closing a stream whose response is still coming in, and saying
-- whether it was.
--
-- Decided and done in one transaction, so that a stream the peer finishes
-- meanwhile is not taken for one still open.  A response whose END_STREAM
-- the receiver has already queued, and not yet recorded in the state, can
-- still be taken for one coming in; the reset that follows is one RFC 9113
-- section 5.1 has the peer ignore ("for a short period after a DATA or
-- HEADERS frame containing an END_STREAM flag is sent").
closeIfReceiving :: Context -> Stream -> ClosedCode -> IO Bool
closeIfReceiving ctx strm@Stream{streamNumber, streamState} cc = do
    receiving <- atomically $ do
        st <- readTVar streamState
        case st of
            -- END_STREAM came with the headers.
            Open _ (NoBody _) -> return False
            Open{} -> do
                informReplaced streamNumber st (Closed cc)
                writeTVar streamState (Closed cc)
                return True
            _otherwise -> return False
    -- Out of the stream table, giving its concurrency slot back.
    when receiving $ closed ctx strm cc
    return receiving

closed :: Context -> Stream -> ClosedCode -> IO ()
closed ctx@Context{oddStreamTable, evenStreamTable} strm@Stream{streamNumber} cc = do
    if isServerInitiated streamNumber
        then deleteEven evenStreamTable streamNumber err
        else deleteOdd oddStreamTable streamNumber err
    setStreamState ctx strm (Closed cc) -- anyway
    case cc of
        ResetByMe _
            | isServer ctx && not (isServerInitiated streamNumber) ->
                rememberReset ctx streamNumber
        _otherwise -> return ()
  where
    err :: E.SomeException
    err = closedCodeToException streamNumber cc

-- | Remember that we reset a stream of the peer's.
--
-- RFC 9113, section 5.1: "An endpoint MUST ignore frames that it receives
-- on closed streams after it has sent a RST_STREAM frame."  Trailers among
-- them -- the peer sent them before our reset reached it -- but once the
-- stream is gone from the table, HEADERS on it look like the reuse of a
-- stream identifier, a connection error.  So the latest streams we reset
-- are remembered, 'resetByMeLimit' of them, the oldest forgotten first.
rememberReset :: Context -> StreamId -> IO ()
rememberReset Context{resetByMe} sid =
    atomicModifyIORef' resetByMe $ \s ->
        let s' = IntSet.insert sid s
         in (if IntSet.size s' > resetByMeLimit then IntSet.deleteMin s' else s', ())

-- | Whether we reset a stream of the peer's lately: see 'rememberReset'.
wasResetByMe :: Context -> StreamId -> IO Bool
wasResetByMe Context{resetByMe} sid = IntSet.member sid <$> readIORef resetByMe

resetByMeLimit :: Int
resetByMeLimit = 1000

----------------------------------------------------------------
-- From peer

-- Server
--
-- Note that this does not apply SETTINGS_MAX_CONCURRENT_STREAMS.  A stream
-- over the limit still has to be admitted this far, because its field block
-- has to be decoded before it can be refused; 'checkOddConcurrency' does the
-- refusing once that has happened.
openOddStreamCheck :: Context -> StreamId -> FrameType -> IO Stream
openOddStreamCheck ctx@Context{oddStreamTable, mySettings} sid ftyp = do
    newstrm <- newOddStream sid $ initialWindowSize mySettings
    when (ftyp == FrameHeaders || ftyp == FramePushPromise) $ opened ctx newstrm
    withPeerWindow ctx newstrm $ insertOdd oddStreamTable sid newstrm
    return newstrm

-- Client
openEvenStreamCacheCheck :: Context -> StreamId -> Method -> ByteString -> IO ()
openEvenStreamCacheCheck ctx@Context{evenStreamTable, mySettings} sid method path = do
    -- My SETTINGS_MAX_CONCURRENT_STREAMS
    conc <- getEvenConcurrency evenStreamTable
    checkMyConcurrency sid mySettings (conc + 1)
    newstrm <- newEvenStream sid $ initialWindowSize mySettings
    withPeerWindow ctx newstrm $
        insertEvenCache evenStreamTable method path newstrm

-- | Putting a stream in its table with the initial window of the peer's
--   settings, in one transaction: 'updatePeerSettings' changes both the
--   settings and the streams in the tables in one of its own.
withPeerWindow :: Context -> Stream -> STM () -> IO ()
withPeerWindow Context{peerSettings} Stream{streamTxFlow} putIn = atomically $ do
    txws <- initialWindowSize <$> readTVar peerSettings
    writeTVar streamTxFlow $ newTxFlow $ fromIntegral txws
    putIn

-- | Peer SETTINGS_MAX_CONCURRENT_STREAMS, read where it is waited on, so
--   that the wait ends when the peer raises it.
peerMaxStreams :: Context -> STM Int
peerMaxStreams Context{peerSettings} =
    fromMaybe maxBound . maxConcurrentStreams <$> readTVar peerSettings

-- | Refuse a peer-initiated stream that puts us over the limit we advertised
-- in SETTINGS_MAX_CONCURRENT_STREAMS.
--
-- Checked once the stream's field block has been decoded, rather than when
-- its HEADERS frame arrived.  A block has to be decoded whatever becomes of
-- its stream -- RFC 9113 section 10.5.1, "The field block MUST be processed
-- to ensure a consistent connection state" -- and refusing at arrival meant
-- throwing before the frame's payload had even been read, which left nothing
-- to do but drop the connection.  From here the throw lands inside the
-- receiver's per-frame reset handler, so the answer is
-- RST_STREAM(REFUSED_STREAM) and the connection carries on, which is what
-- section 5.1.2 asks for and what section 8.7 lets the peer retry against.
--
-- The stream is in the table by the time we get here, so it counts itself.
checkOddConcurrency :: Context -> StreamId -> IO ()
checkOddConcurrency Context{oddStreamTable, mySettings} sid = do
    conc <- getOddConcurrency oddStreamTable
    checkMyConcurrency sid mySettings conc

checkMyConcurrency
    :: StreamId -> Settings -> Int -> IO ()
checkMyConcurrency sid settings conc = do
    let mMaxConc = maxConcurrentStreams settings
    case mMaxConc of
        Nothing -> return ()
        Just maxConc ->
            when (conc > maxConc) $
                E.throwIO $
                    StreamErrorIsSent RefusedStream sid "exceeds max concurrent"

----------------------------------------------------------------
-- From me

-- Clinet
openOddStreamWait :: Context -> IO (StreamId, Stream)
openOddStreamWait ctx = openOddStreamWaitWith ctx retry

-- | 'openOddStreamWait' which throws 'RequestGivenUp' once the 'STM' action
--   succeeds.
openOddStreamWaitWith :: Context -> STM () -> IO (StreamId, Stream)
openOddStreamWaitWith ctx@Context{oddStreamTable, mySettings} giveUp = do
    sid <- atomically $ orGiveUp $ do
        refuseIfGoingAway ctx
        peerMaxStreams ctx >>= waitIncOdd oddStreamTable
        getMyNewStreamId ctx
    newstrm <- newOddStream sid $ initialWindowSize mySettings
    withPeerWindow ctx newstrm $ insertOdd' oddStreamTable sid newstrm
    return (sid, newstrm)
  where
    orGiveUp = (`orElse` (giveUp >> throwSTM RequestGivenUp))

-- Server

-- | Opening a stream for a push, if the peer's
-- SETTINGS_MAX_CONCURRENT_STREAMS leaves room for one.
--
-- Not waiting for room: the response the push belongs to waits for its
-- PUSH_PROMISE to go out, and with no room -- a peer can announce 0 to
-- refuse pushes (RFC 9113, section 8.4) -- it waited for ever.  A push is
-- only ever an offer, so one there is no room for is not made.
openEvenStreamTry :: Context -> IO (Maybe (StreamId, Stream))
openEvenStreamTry ctx@Context{..} = do
    goingaway <- isJust <$> readTVarIO peerGoAway
    ended <- atomically $ isEvenClosed evenStreamTable
    if goingaway || ended then return Nothing else openEvenStreamTry' ctx

openEvenStreamTry' :: Context -> IO (Maybe (StreamId, Stream))
openEvenStreamTry' ctx@Context{..} = do
    msid <- atomically $ do
        let open = do
                peerMaxStreams ctx >>= waitIncEven evenStreamTable
                Just <$> getMyNewStreamId ctx
            -- No stream identifier is left.
            usedUp (RequestIsUnprocessed _) = return Nothing
            usedUp e = throwSTM e
        (open `catchSTM` usedUp) `orElse` return Nothing
    forM msid $ \sid -> do
        newstrm <- newEvenStream sid $ initialWindowSize mySettings
        withPeerWindow ctx newstrm $ insertEven evenStreamTable sid newstrm
        return (sid, newstrm)

----------------------------------------------------------------
-- GOAWAY from the peer

-- | No new stream once the peer has sent GOAWAY: "Receivers of a GOAWAY
-- frame MUST NOT open additional streams on the connection" (RFC 9113,
-- section 6.8).  A request that has not got a stream yet is answered as
-- one on a stream above the last stream identifier is.
refuseIfGoingAway :: Context -> STM ()
refuseIfGoingAway Context{peerGoAway} = do
    goingaway <- isJust <$> readTVar peerGoAway
    when goingaway $ throwSTM $ RequestIsUnprocessed Nothing

-- | Taking the peer's GOAWAY(NO_ERROR) on board.
--
-- The peer has said it will go no further than the last stream identifier,
-- not that it is going at once.  Streams of ours above it will not be
-- processed, and are closed with 'RequestIsUnprocessed', which a client
-- may retry elsewhere; no stream is opened from now on.  The others go on
-- until they are done, and then so is the connection: 'drained' tells
-- when.  It used to be closed right away, cutting off every stream in
-- flight, even those the peer had promised to finish.
--
-- A later GOAWAY can lower the last stream identifier, not raise it.
-- Answers whether this is the first.
goingAway :: Context -> StreamId -> IO Bool
goingAway ctx@Context{peerGoAway, oddStreamTable, evenStreamTable} lastSid = do
    first <- atomically $ do
        old <- readTVar peerGoAway
        writeTVar peerGoAway $ Just $ maybe lastSid (min lastSid) old
        return $ isNothing old
    mine <-
        if isClient ctx
            then atomically $ getOddStreams oddStreamTable
            else atomically $ getEvenStreams evenStreamTable
    let (_, above) = IntMap.split lastSid mine
    forM_ above $ \strm -> closed ctx strm Unprocessed
    return first

-- | Closing the streams of ours above the peer's GOAWAY which got their
--   identifier too late for 'goingAway', before the rest go with the
--   connection.
closeUnprocessed :: Context -> IO ()
closeUnprocessed ctx@Context{peerGoAway, oddStreamTable} = do
    mlast <- readTVarIO peerGoAway
    forM_ mlast $ \lastSid -> when (isClient ctx) $ do
        odds <- atomically $ getOddStreams oddStreamTable
        let (_, above) = IntMap.split lastSid odds
        forM_ above $ \strm -> closed ctx strm Unprocessed

-- | Waiting until nothing is left in flight after the peer's GOAWAY:
-- neither a stream of the peer's, nor one of ours the peer is to process,
-- nor -- on a client -- a response still being read.  Streams of ours above
-- the last stream identifier are not waited for; those that got their
-- identifier too late to be closed by 'goingAway' are closed by
-- 'closeUnprocessed' with the connection.
drained :: Context -> STM ()
drained ctx@Context{peerGoAway, oddStreamTable, evenStreamTable, activeRequests} = do
    mlast <- readTVar peerGoAway
    case mlast of
        Nothing -> retry
        Just lastSid -> do
            odds <- oddTable <$> readTVar oddStreamTable
            evens <- evenTable <$> readTVar evenStreamTable
            active <- readTVar activeRequests
            let (mine, theirs)
                    | isClient ctx = (odds, evens)
                    | otherwise = (evens, odds)
                noneOfMine = maybe True ((> lastSid) . fst) $ IntMap.lookupMin mine
            check $ IntMap.null theirs && noneOfMine && active == 0

----------------------------------------------------------------
-- GOAWAY of ours

-- | Fixing the last stream identifier of our GOAWAY(NO_ERROR) at the
--   streams admitted so far.  Answers it the first time only.
goingAwayMine :: Context -> STM (Maybe StreamId)
goingAwayMine Context{peerLastStreamId, myGoAway} = do
    old <- readTVar myGoAway
    case old of
        Just _ -> return Nothing
        Nothing -> do
            lastSid <- readTVar peerLastStreamId
            writeTVar myGoAway $ Just lastSid
            return $ Just lastSid

-- | Waiting until the streams below our GOAWAY are done.  Those above it
--   are refused, so none of the peer's is left.
drainedMine :: Context -> STM ()
drainedMine Context{myGoAway, oddStreamTable} = do
    readTVar myGoAway >>= check . isJust
    odds <- oddTable <$> readTVar oddStreamTable
    check $ IntMap.null odds

-- | The payload of the PING asking a quiet peer if it is there.
keepAlivePing :: ByteString
keepAlivePing = "keepaliv"
