{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}

module Network.HTTP2.H2.OutBodyIface (
    withOutBodyIface,
) where

import Control.Concurrent.STM
import Control.Exception
import Network.HTTP.Semantics
import Network.HTTP.Semantics.IO
import Network.HTTP2.H2.Context
import Network.HTTP2.H2.Sync
import Network.HTTP2.H2.Types

----------------------------------------------------------------

withOutBodyIface
    :: Context
    -> Stream
    -> StreamingQ
    -> (forall a. IO a -> IO a)
    -> (OutBodyIface -> IO r)
    -> IO r
withOutBodyIface ctx@Context{outputQ} strm StreamingQ{sqChunks = tbq} unmask k = do
    terminated <- newTVarIO Nothing
    let checkNotTerminated :: STM ()
        checkNotTerminated = do
            mTerminated <- readTVar terminated
            maybe (return ()) throwSTM mTerminated

        -- Check if the peer is still listening for messages
        --
        -- It is important to call 'checkNotClosed' prior to enqueuing stream
        -- chunks to ensure that 'writeTBQueue' will not block indefinitely
        -- (because nothing is consuming elements from the queue anymore).
        --
        -- Assumes 'checkNotTerminated'.
        checkNotClosed :: STM ()
        checkNotClosed = do
            -- Nor is anything once the connection has ended.
            refuseIfEnded ctx
            mClosed <- getIsClosed
            case mClosed of
                Just code ->
                    -- When the stream is closed, but /we/ did not close it (or
                    -- 'checkNotTerminated' would have thrown an exception), it
                    -- must mean that our peer send us a RST_STREAM, indicating
                    -- that they do not want to receive any further messages.
                    throwSTM $ closedCodeToError (streamNumber strm) code
                _otherwise ->
                    return ()

        getIsClosed :: STM (Maybe ClosedCode)
        getIsClosed = do
            st <- readTVar (streamState strm)
            case st of
                Closed code -> return $ Just code
                _otherwise -> return Nothing

        -- What is queued and not sent is given up on, so that a cancel
        -- needs no room in a queue the peer's shut window keeps full.
        cancelQueued :: Maybe SomeException -> STM ()
        cancelQueued mErr = do
            _ <- flushTBQueue tbq
            writeTBQueue tbq $ StreamingCancelled mErr

        cancelAfterFinish :: Maybe SomeException -> STM ()
        cancelAfterFinish mErr =
            writeTQueue outputQ $ makeOutputIO ctx strm Nothing (OReset mErr)

        iface :: OutBodyIface
        iface =
            OutBodyIface
                { outBodyUnmask = unmask
                , outBodyPush = \b -> atomically $ do
                    checkNotTerminated
                    checkNotClosed
                    writeTBQueue tbq $ StreamingBuilder b NotEndOfStream
                , outBodyPushFinal = \b -> atomically $ do
                    checkNotTerminated
                    checkNotClosed
                    writeTVar terminated (Just StreamPushedFinal)
                    writeTBQueue tbq $ StreamingBuilder b (EndOfStream Nothing)
                    writeTBQueue tbq $ StreamingFinished Nothing
                , outBodyFlush = atomically $ do
                    checkNotTerminated
                    checkNotClosed
                    writeTBQueue tbq StreamingFlush
                , outBodyCancel = \mErr -> atomically $ do
                    mTerminated <- readTVar terminated
                    mClosed <- getIsClosed
                    case (mClosed, mTerminated) of
                        (Nothing, Nothing) -> do
                            writeTVar terminated (Just StreamCancelled)
                            cancelQueued mErr
                        (Nothing, Just StreamCancelled) ->
                            -- Already cancelled
                            return ()
                        (Nothing, Just _) -> do
                            -- We finished streaming (that is, sending messages to the peer),
                            -- but we must still be able to cancel the stream entirely
                            -- (that is, tell the peer that we no longer want to /receive/ messages: RST_STREAM)
                            writeTVar terminated (Just StreamCancelled)
                            cancelAfterFinish mErr
                        (Just _code, _) ->
                            -- Peer already closed
                            return ()
                }

        -- The body is done with: it returned, or it threw.  One that returned
        -- has sent all it had, and END_STREAM goes out.  One that threw has
        -- not: ending the stream all the same delivered a truncated body to
        -- the peer as if it were complete.  So it is cancelled instead, and
        -- the peer gets RST_STREAM (INTERNAL_ERROR).
        -- An abandoned connection's sender drains the queue no more, so a
        -- full one is given up on rather than waited for after the kill.
        finished :: Maybe SomeException -> IO ()
        finished mErr = atomically $ (`orElse` (abandonedSTM ctx `orElse` endedSTM ctx)) $ do
            mTerminated <- readTVar terminated
            mClosed <- getIsClosed
            case (mClosed, mTerminated) of
                (Nothing, Nothing) -> case mErr of
                    Nothing -> do
                        writeTVar terminated (Just StreamOutOfScope)
                        writeTBQueue tbq $ StreamingFinished Nothing
                    Just _ -> do
                        writeTVar terminated (Just StreamCancelled)
                        cancelQueued mErr
                (Nothing, Just _) ->
                    -- We already terminated
                    return ()
                (Just _code, _) ->
                    -- Peer already closed
                    return ()

    -- Like 'finally', telling the two apart.
    mask $ \restore -> do
        r <- restore (k iface) `catch` \e -> finished (Just e) >> throwIO e
        finished Nothing
        return r
