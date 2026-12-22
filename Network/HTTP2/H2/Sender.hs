{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Network.HTTP2.H2.Sender (
    frameSender,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BS.Lazy
import Data.IORef (readIORef, writeIORef)
import Data.IntMap.Strict (IntMap)
import Foreign.Ptr (castPtr, minusPtr, plusPtr)
import Network.ByteOrder
import Network.HTTP.Semantics.Client
import Network.HTTP.Semantics.IO

import Imports
import Network.HPACK (setLimitForEncoding, toTokenHeaderTable)
import Network.HTTP2.Frame
import Network.HTTP2.H2.Context
import Network.HTTP2.H2.EncodeFrame
import Network.HTTP2.H2.HPACK
import Network.HTTP2.H2.Queue
import Network.HTTP2.H2.Settings
import Network.HTTP2.H2.Stream
import Network.HTTP2.H2.StreamTable
import Network.HTTP2.H2.Types
import Network.HTTP2.H2.Window
import Network.HTTP2.H2.Watchdog

----------------------------------------------------------------

data Switch
    = C Control
    | O Output
    | Flush
    | TimedOut
    | Abandoned

-- Peer SETTINGS_INITIAL_WINDOW_SIZE
-- Adjusting initial window size for streams, in one transaction with the
-- settings: a stream is put in its table with the window of either the old
-- settings, and is adjusted here, or the new ones ('withPeerWindow').
updatePeerSettings :: Context -> SettingsList -> IO ()
updatePeerSettings Context{peerSettings, oddStreamTable, evenStreamTable} peerAlist = atomically $ do
    old <- readTVar peerSettings
    let new = fromSettingsList old peerAlist
        dif = initialWindowSize new - initialWindowSize old
    writeTVar peerSettings $! new
    when (dif /= 0) $ do
        getOddStreams oddStreamTable >>= updateAllStreamTxFlow dif
        getEvenStreams evenStreamTable >>= updateAllStreamTxFlow dif
  where
    updateAllStreamTxFlow :: WindowSize -> IntMap Stream -> STM ()
    updateAllStreamTxFlow siz strms =
        forM_ strms $ \strm -> increaseStreamWindowSize strm siz `catchSTM` connectionError
    -- RFC 9113, section 6.9.2: "An endpoint MUST treat a change to
    -- SETTINGS_INITIAL_WINDOW_SIZE that causes any flow-control window to
    -- exceed the maximum size as a connection error of type
    -- FLOW_CONTROL_ERROR."  The same overflow from a WINDOW_UPDATE is a stream
    -- error, which is what 'increaseStreamWindowSize' raises.
    connectionError (StreamErrorIsSent err sid msg) =
        throwSTM $ ConnectionErrorIsSent err sid msg
    connectionError e = throwSTM e

-- | Whether the sender is done: nothing left to send, and the receiver
-- done or the application done.  Otherwise it waits for something to send,
-- or for the watchdog to give up on the connection.
--
-- The application is done once outputs waiting for their stream windows,
-- each in a thread of its own, are gone too.  Workers are not waited for
-- when the receiver is done: they wait on streams closed only after this.
--
-- DATA parked for the connection window is something to send once the
-- window opens.  Left out, a sender with nothing else queued waited here
-- for the control or output queue, and a WINDOW_UPDATE opening the window
-- puts nothing in either: everything parked stayed parked, until some
-- other frame happened to come along -- and when none did, the connection
-- stalled.
checkDone :: Context -> TVar [Output] -> Int -> IO (Maybe E.SomeException)
checkDone ctx@Context{..} parked 0 = atomically $
    timedOut <|> (Just (E.toException ConnectionIsClosed) <$ abandonedSTM ctx) <|> do
        isEmptyC <- isEmptyControlQ controlQ
        isEmptyO <- isEmptyTQueue outputQ
        ps <- readTVar parked
        cws <- connectionWindowSizeSTM ctx
        if not isEmptyC || not isEmptyO || (not (null ps) && cws > 0)
            then
                return Nothing
            else do
                app <- appDone
                gone <- otherThreadsGone ctx
                if app && gone && null ps
                    then
                        return $ Just $ E.toException ConnectionIsClosed
                    else do
                        recv <- readTVar receiverDone
                        case recv of
                            Just done ->
                                return $ Just done
                            _otherwise ->
                                retry
  where
    -- The watchdog gave up on this connection: finishing by itself,
    -- the caller closes the connection with GOAWAY.
    timedOut = do
        timedOutSTM watchdog
        return $ Just $ E.toException ConnectionIsTimeout
checkDone _ _ _ = return Nothing

frameSender :: Context -> Config -> IO E.SomeException
frameSender ctx conf = do
    labelMe "H2 sender"
    -- A write is given up on once the watchdog has given up on the
    -- connection: a write in progress must make progress.
    frameSenderWith ctx conf $ \bs ->
        sendAllGivingUp conf bs $ timedOutSTM (watchdog ctx) `orElse` abandonedSTM ctx

frameSenderWith
    :: Context -> Config -> (ByteString -> IO (Either () ())) -> IO E.SomeException
frameSenderWith
    ctx@Context{outputQ, controlQ, encodeDynamicTable, outputBufferLimit}
    Config{..}
    send = do
        -- DATA that has to wait for the connection window, in the order it
        -- came: see 'dequeue'.
        parked <- newTVarIO []
        -- Ending here, told to 'runH2', which rethrows it: so not as an
        -- asynchronous exception.
        loop parked 0 `E.catch` (return . forOthers . unwrapSendFailed)
      where
        ----------------------------------------------------------------
        loop :: TVar [Output] -> Offset -> IO E.SomeException
        loop parked off = do
            -- DATA parked for a shut connection window waits for the peer.
            ps <- readTVarIO parked
            stalled <-
                if null ps
                    then return False
                    else (<= 0) <$> atomically (connectionWindowSizeSTM ctx)
            mDone <-
                (if stalled then waitingForPeer (watchdog ctx) else id) $
                    checkDone ctx parked off
            case mDone of
                Just done ->
                    return done
                Nothing -> do
                    x <-
                        atomically $
                            (timedOutSTM (watchdog ctx) >> return TimedOut)
                                <|> (abandonedSTM ctx >> return Abandoned)
                                <|> dequeue parked off
                    case x of
                        TimedOut -> do
                            flushN off
                            return $ E.toException ConnectionIsTimeout
                        Abandoned -> return $ E.toException ConnectionIsClosed
                        C ctl -> flushN off >> control ctl >> loop parked 0
                        O out ->
                            outputAndSync parked out off
                                >>= flushIfNecessary
                                >>= loop parked
                        Flush -> flushN off >> loop parked 0

        -- Flush the connection buffer to the socket, where the first 'n' bytes of
        -- the buffer are filled.
        flushN :: Offset -> IO ()
        flushN 0 = return ()
        flushN n = unsafeBufferIO confWriteBuffer n sendNow

        sendNow :: ByteString -> IO ()
        sendNow bs =
            sending (watchdog ctx) $
                -- Given up on once the connection has timed out: closed with
                -- GOAWAY like any other timeout.  A failure here ends the
                -- connection, not a stream: 'handler' lets it through.
                sendFailed (send bs)
                    >>= either (\_ -> E.throwIO $ SendFailed $ E.toException ConnectionIsTimeout) return

        -- In pieces no longer than the buffer: the watchdog counts a write
        -- as progress when it returns.
        sendPieces :: ByteString -> IO ()
        sendPieces bs
            | BS.null bs = return ()
            | otherwise = do
                let (piece, rest) = BS.splitAt confBufferSize bs
                sendNow piece
                sendPieces rest

        flushIfNecessary :: Offset -> IO Offset
        flushIfNecessary off = do
            buflim <- readIORef outputBufferLimit
            if off <= buflim - 512
                then return off
                else do
                    flushN off
                    return 0

        -- Only DATA is flow-controlled (RFC 9113, section 6.9), so only DATA
        -- waits for the connection window.  The whole output queue used to:
        -- with the window shut, no HEADERS, PUSH_PROMISE or RST_STREAM went
        -- out either, on any stream -- not even the response to a request
        -- that has no body, or the reset that would have freed some of the
        -- window.  Now outputs are taken as they come, and DATA there is no
        -- connection window for is parked ('outputAndSync') and goes out,
        -- first and in order, once there is.
        dequeue :: TVar [Output] -> Offset -> STM Switch
        dequeue parked off = do
            isEmptyC <- isEmptyControlQ controlQ
            if isEmptyC
                then do
                    ps <- readTVar parked
                    cws <- connectionWindowSizeSTM ctx
                    case ps of
                        -- FLOW CONTROL: WINDOW_UPDATE 0: send: respecting peer's limit
                        p : rest | cws > 0 -> do
                            writeTVar parked rest
                            return $ O p
                        _ -> do
                            isEmptyO <- isEmptyTQueue outputQ
                            if isEmptyO
                                then if off /= 0 then return Flush else retry
                                else O <$> readTQueue outputQ
                else C <$> dequeueControlSTM controlQ

        ----------------------------------------------------------------
        copyAll [] buf = return buf
        copyAll (x : xs) buf = copy buf x >>= copyAll xs

        -- called with off == 0
        control :: Control -> IO ()
        control (CFrames ms xs) = do
            -- 'cioWriteBytes' takes octets of any length.
            if sum (map BS.length xs) > confBufferSize
                then mapM_ sendPieces xs
                else do
                    buf <- copyAll xs confWriteBuffer
                    flushN $ buf `minusPtr` confWriteBuffer
            case ms of
                Nothing -> return ()
                Just peerAlist -> do
                    -- Peer SETTINGS_INITIAL_WINDOW_SIZE
                    updatePeerSettings ctx peerAlist
                    -- Peer SETTINGS_MAX_FRAME_SIZE
                    case lookup SettingsMaxFrameSize peerAlist of
                        Nothing -> return ()
                        Just payloadLen -> do
                            let dlim = payloadLen + frameHeaderLength
                                buflim
                                    | confBufferSize >= dlim = dlim
                                    | otherwise = confBufferSize
                            writeIORef outputBufferLimit buflim
                    -- Peer SETTINGS_HEADER_TABLE_SIZE
                    case lookup SettingsTokenHeaderTableSize peerAlist of
                        Nothing -> return ()
                        Just siz -> setLimitForEncoding siz encodeDynamicTable

        ----------------------------------------------------------------
        -- INVARIANT
        --
        -- Both the stream window and the connection window are open, or
        -- the output is told that there is no room.
        ----------------------------------------------------------------
        outputAndSync :: TVar [Output] -> Output -> Offset -> IO Offset
        -- "handler" catches an asynchronous exception and
        -- re-throws it.
        outputAndSync parked out@Output{outputStream = strm, outputType = otyp, outputSync = sync} off = E.handle (handler out off) $ do
            state <- readStreamState strm
            if isHalfClosedLocal state
                then do
                    case otyp of
                        OReset mErr
                            | not (isClosed state) ->
                                -- RST_STREAM is the only frame we can still send
                                -- after half-closing
                                resetStreamWith strm mErr
                        _otherwise ->
                            return ()
                    -- Nothing more can go out on this stream, but whoever
                    -- enqueued this output is waiting in 'syncWithSender'' to
                    -- be told so.  Dropping the notification parked that
                    -- thread on an MVar nothing would ever fill, until the
                    -- timeout manager killed it -- one stranded worker per
                    -- stream the peer resets while a response is in flight.
                    sync Nothing
                    return off
                else case otyp of
                    OHeader hdr mnext tlrmkr -> do
                        (off', mout') <- outputHeader out hdr mnext tlrmkr off
                        sync mout'
                        return off'
                    OInformational hdr -> do
                        off' <- outputInformational strm hdr off
                        sync Nothing
                        return off'
                    OReset mErr -> do
                        resetStreamWith strm mErr
                        sync Nothing
                        return off
                    _ -> do
                        sws <- getStreamWindowSize strm
                        cws <- getConnectionWindowSize ctx
                        let lim = min cws sws
                        -- The end of a body, or trailers, need no window.
                        windowless <- atomically $ outputWindowless out
                        case otyp of
                            ONext{} | windowless -> do
                                (off', mout') <- output out off $ max 0 lim
                                sync mout'
                                return off'
                            ONext{}
                                | cws <= 0 -> do
                                    -- To wait for the connection window,
                                    -- without holding up anything else.
                                    atomically $ modifyTVar' parked (++ [out])
                                    return off
                                | lim <= 0 -> do
                                    -- No room for any of the body: the
                                    -- window was shut after this was queued
                                    -- (a SETTINGS_INITIAL_WINDOW_SIZE
                                    -- decrease, say).  Filling a DATA frame
                                    -- into no room reads 0 octets of a file,
                                    -- which is taken for its end; handed back
                                    -- instead, it is queued again once the
                                    -- window opens.
                                    sync $ Just out
                                    return off
                            _ -> do
                                (off', mout') <- output out off lim
                                sync mout'
                                return off'

        ----------------------------------------------------------------
        -- The waiter is told, or it waits for the connection's end.
        handler out off e
            | isAsyncException e = E.throwIO e
            | Just (SendFailed _) <- E.fromException e = E.throwIO e
            | otherwise = do
                resetStream (outputStream out) InternalError e
                outputFail out e
                return off

        -- 'e' is the reason for the reset, not something thrown to the
        -- sender.  It may well be asynchronous: a streaming body killed
        -- by 'cancel' passes the exception to 'outBodyCancel'.  Throwing
        -- it here would kill the sender and the whole connection with it.
        -- Asynchronous exceptions actually thrown to the sender are
        -- re-thrown by 'handler'.
        resetStream :: Stream -> ErrorCode -> E.SomeException -> IO ()
        resetStream strm err e = do
            closed ctx strm (ResetByMe e)
            let rst = resetFrame err $ streamNumber strm
            enqueueControl controlQ $ CFrames Nothing [rst]

        resetStreamWith :: Stream -> Maybe E.SomeException -> IO ()
        resetStreamWith strm (Just err) =
            resetStream strm InternalError err
        resetStreamWith strm Nothing =
            resetStream strm Cancel (E.toException CancelledStream)

        ----------------------------------------------------------------
        outputHeader
            :: Output
            -> [Header]
            -> Maybe DynaNext
            -> TrailersMaker
            -> Offset
            -> IO (Offset, Maybe Output)
        outputHeader out0@Output{outputStream = strm} hdr mnext tlrmkr off0 = do
            -- Header frame and Continuation frame
            let sid = streamNumber strm
                endOfStream = isNothing mnext
            (ths, _) <- toTokenHeaderTable $ fixHeaders hdr
            off' <- headerContinue sid ths endOfStream off0
            -- halfClosedLocal calls closed which removes
            -- the stream from stream table.
            off <- flushIfNecessary off'
            case mnext of
                Nothing -> do
                    -- endOfStream
                    halfClosedLocal ctx strm Finished
                    return (off, Nothing)
                Just next -> do
                    let out' = out0{outputType = ONext next tlrmkr}
                    return (off, Just out')

        ----------------------------------------------------------------
        -- Emit an informational (1xx) HEADERS section. Unlike 'outputHeader',
        -- this never sets END_STREAM and never half-closes the stream, so the
        -- final response can still be sent afterwards.
        outputInformational
            :: Stream
            -> [Header]
            -> Offset
            -> IO Offset
        outputInformational strm hdr off0 = do
            let sid = streamNumber strm
            (ths, _) <- toTokenHeaderTable $ fixHeaders hdr
            off' <- headerContinue sid ths False {- not endOfStream -} off0
            flushIfNecessary off'

        ----------------------------------------------------------------
        output :: Output -> Offset -> WindowSize -> IO (Offset, Maybe Output)
        output out@Output{outputStream = strm, outputType = ONext curr tlrmkr} off0 lim = do
            -- Data frame payload
            buflim <- readIORef outputBufferLimit
            let payloadOff = off0 + frameHeaderLength
                datBuf = confWriteBuffer `plusPtr` payloadOff
                datBufSiz = buflim - payloadOff
            curr datBuf (min datBufSiz lim) >>= \case
                Next datPayloadLen reqflush mnext -> do
                    tm <- runTrailersMaker tlrmkr datBuf datPayloadLen
                    let tlrmkr' = case tm of
                            NextTrailersMaker t -> t
                            _ -> defaultTrailersMaker
                    fillDataHeader
                        strm
                        off0
                        datPayloadLen
                        mnext
                        tlrmkr'
                        out
                        reqflush
                CancelNext mErr -> do
                    -- Stream cancelled
                    --
                    -- At this point, the headers have already been sent.
                    -- Therefore, the stream cannot be in the 'Idle' state, so we
                    -- are justified in sending @RST_STREAM@.
                    --
                    -- By the invariant on the 'outputQ', there are no other
                    -- outputs for this stream already enqueued. Therefore, we can
                    -- safely cancel it knowing that we won't try and send any
                    -- more data frames on this stream.
                    resetStreamWith strm mErr
                    return (off0, Nothing)
        output Output{outputStream = strm, outputType = OPush ths pid} off0 _lim = do
            -- Creating a push promise header
            -- Frame id should be associated stream id from the client.
            let sid = streamNumber strm
            off <- pushPromise pid sid ths off0 >>= flushIfNecessary
            return (off, Nothing)
        output _ _ _ = undefined -- never reached

        ----------------------------------------------------------------
        headerContinue :: StreamId -> TokenHeaderList -> Bool -> Offset -> IO Offset
        headerContinue sid ths0 endOfStream =
            fieldBlock FrameHeaders (if endOfStream then setEndStream else id) "" sid ths0

        -- PUSH_PROMISE never has END_STREAM.
        pushPromise :: StreamId -> StreamId -> TokenHeaderList -> Offset -> IO Offset
        pushPromise pid sid = fieldBlock FramePushPromise id (bytestring32 $ fromIntegral sid) pid

        -- A frame of the type, which starts with the given octets and goes
        -- on with the field block, and CONTINUATIONs if it does not fit.
        fieldBlock
            :: FrameType
            -> (FrameFlags -> FrameFlags)
            -> ByteString
            -> StreamId
            -> TokenHeaderList
            -> Offset
            -> IO Offset
        fieldBlock ftyp0 setFlags prefix sid ths0 off0 = do
            buflim <- readIORef outputBufferLimit
            let offpre = off0 + frameHeaderLength
                offkv = offpre + BS.length prefix
                bufkv = confWriteBuffer `plusPtr` offkv
                limkv = buflim - offkv
            -- Most blocks fit where they are going: encode in place, which
            -- is one frame and no copying.
            (rest, kvlen) <- hpackEncodeHeader ctx bufkv limkv ths0
            if null rest
                then do
                    let buf = confWriteBuffer `plusPtr` off0
                        len = BS.length prefix + kvlen
                    void $ copy (confWriteBuffer `plusPtr` offpre) prefix
                    fillFrameHeader ftyp0 len sid (getFlag ftyp0 BS.Lazy.empty) buf
                    return $ offkv + kvlen
                else do
                    -- It did not fit.  What was written is the start of the
                    -- block, and the dynamic table has taken it into
                    -- account, so it is kept; the rest is encoded after it,
                    -- and the whole block then starts in a fresh buffer to
                    -- avoid emitting a tiny frame.
                    start <- BS.packCStringLen (castPtr bufkv, kvlen)
                    ths1 <- hpackEncodeHeaderRest ctx (buflim - frameHeaderLength) rest
                    continue off0 (BS.Lazy.fromChunks [prefix, start] <> ths1) ftyp0
          where
            getFlag ft ths =
                (if ft == ftyp0 then setFlags else id) $
                    if BS.Lazy.null ths then setEndHeader defaultFlags else defaultFlags

            continue :: Offset -> BS.Lazy.ByteString -> FrameType -> IO Offset
            continue off ths _ | BS.Lazy.null ths = return off
            continue off ths ft = do
                flushN off
                -- Now off is 0
                buflim <- readIORef outputBufferLimit
                let bufHeaderPayload = confWriteBuffer `plusPtr` frameHeaderLength

                    headerPayloadLim = buflim - frameHeaderLength
                (ths', kvlen') <-
                    copyFragment bufHeaderPayload headerPayloadLim ths
                let flag = getFlag ft ths'
                    off' = frameHeaderLength + kvlen'
                fillFrameHeader ft kvlen' sid flag confWriteBuffer
                continue off' ths' FrameContinuation

        -- Copy as much of the block as fits; return the rest and the number of bytes copied
        copyFragment
            :: Buffer -> Int -> BS.Lazy.ByteString -> IO (BS.Lazy.ByteString, Int)
        copyFragment buf lim ths = do
            let (frag, rest) = BS.Lazy.splitAt (fromIntegral (max 0 lim)) ths
            _ <- foldM copy buf (BS.Lazy.toChunks frag)
            return (rest, fromIntegral (BS.Lazy.length frag))

        ----------------------------------------------------------------
        fillDataHeader
            :: Stream
            -> Offset
            -> Int
            -> Maybe DynaNext
            -> (Maybe ByteString -> IO NextTrailersMaker)
            -> Output
            -> Bool
            -> IO (Offset, Maybe Output)
        fillDataHeader
            strm@Stream{streamNumber}
            off
            datPayloadLen
            Nothing
            tlrmkr
            _
            reqflush = do
                let buf = confWriteBuffer `plusPtr` off
                (mtrailers, flag) <- do
                    tm <- tlrmkr Nothing
                    let trailers = case tm of
                            Trailers t -> t
                            _ -> []
                    if null trailers
                        then return (Nothing, setEndStream defaultFlags)
                        else return (Just trailers, defaultFlags)
                -- Avoid sending an empty data frame before trailers at the end
                -- of a stream
                off' <-
                    if datPayloadLen /= 0 || isNothing mtrailers
                        then do
                            decreaseWindowSize ctx strm datPayloadLen
                            fillFrameHeader FrameData datPayloadLen streamNumber flag buf
                            return $ off + frameHeaderLength + datPayloadLen
                        else
                            return off
                off'' <- handleTrailers mtrailers off'
                halfClosedLocal ctx strm Finished
                if reqflush
                    then do
                        flushN off''
                        return (0, Nothing)
                    else return (off'', Nothing)
              where
                handleTrailers Nothing off0 = return off0
                handleTrailers (Just trailers) off0 = do
                    (ths, _) <- toTokenHeaderTable trailers
                    headerContinue streamNumber ths True {- endOfStream -} off0
        fillDataHeader
            _
            off
            0
            (Just next)
            tlrmkr
            out
            reqflush = do
                let out' = out{outputType = ONext next tlrmkr}
                if reqflush
                    then do
                        flushN off
                        return (0, Just out')
                    else return (off, Just out')
        fillDataHeader
            strm@Stream{streamNumber}
            off
            datPayloadLen
            (Just next)
            tlrmkr
            out
            reqflush = do
                let buf = confWriteBuffer `plusPtr` off
                    off' = off + frameHeaderLength + datPayloadLen
                    flag = defaultFlags
                fillFrameHeader FrameData datPayloadLen streamNumber flag buf
                decreaseWindowSize ctx strm datPayloadLen
                let out' = out{outputType = ONext next tlrmkr}
                if reqflush
                    then do
                        flushN off'
                        return (0, Just out')
                    else return (off', Just out')

        ----------------------------------------------------------------
        {-# INLINE fillFrameHeader #-}
        fillFrameHeader :: FrameType -> Int -> StreamId -> FrameFlags -> Buffer -> IO ()
        fillFrameHeader ftyp len sid flag buf = encodeFrameHeaderBuf ftyp hinfo buf
          where
            hinfo =
                FrameHeader
                    { payloadLength = len
                    , flags = flag
                    , streamId = sid
                    }

----------------------------------------------------------------

-- | A failure to write to the connection, kept apart from a failure to
--   make an output, which resets only its stream.
newtype SendFailed = SendFailed E.SomeException deriving (Show)

instance E.Exception SendFailed

sendFailed :: IO a -> IO a
sendFailed io = io `E.catch` \e ->
    if isAsyncException e then E.throwIO e else E.throwIO (SendFailed e)

unwrapSendFailed :: E.SomeException -> E.SomeException
unwrapSendFailed e = case E.fromException e of
    Just (SendFailed e') -> e'
    Nothing -> e
