{-# LANGUAGE NamedFieldPuns #-}

module Network.HTTP2.H2.Stream where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import Data.IORef
import Data.Maybe (fromMaybe)
import Network.Control
import Network.HTTP.Semantics.IO

import Network.HTTP2.Frame
import Network.HTTP2.H2.StreamTable
import Network.HTTP2.H2.Types

----------------------------------------------------------------

isIdle :: StreamState -> Bool
isIdle Idle = True
isIdle _ = False

isOpen :: StreamState -> Bool
isOpen Open{} = True
isOpen _ = False

isHalfClosedRemote :: StreamState -> Bool
isHalfClosedRemote HalfClosedRemote = True
isHalfClosedRemote (Closed _) = True
isHalfClosedRemote _ = False

isHalfClosedLocal :: StreamState -> Bool
isHalfClosedLocal (Open (Just _) _) = True
isHalfClosedLocal (Closed _) = True
isHalfClosedLocal _ = False

isClosed :: StreamState -> Bool
isClosed Closed{} = True
isClosed _ = False

isReserved :: StreamState -> Bool
isReserved Reserved = True
isReserved _ = False

----------------------------------------------------------------

-- | The window for sending is shut until the stream is put in its table,
--   where changes of the peer's SETTINGS_INITIAL_WINDOW_SIZE reach it.
newOddStream :: StreamId -> WindowSize -> IO Stream
newOddStream sid rxwin =
    Stream sid
        <$> newTVarIO Idle
        <*> newEmptyTMVarIO
        <*> newTVarIO (newTxFlow 0)
        <*> newIORef (newRxFlow $ fromIntegral rxwin)
        <*> newIORef Nothing
        <*> newIORef Nothing
        <*> newTVarIO False
        <*> newIORef retry

-- | As 'newOddStream'.
newEvenStream :: StreamId -> WindowSize -> IO Stream
newEvenStream sid rxwin =
    Stream sid
        <$> newTVarIO Reserved
        <*> newEmptyTMVarIO
        <*> newTVarIO (newTxFlow 0)
        <*> newIORef (newRxFlow $ fromIntegral rxwin)
        <*> newIORef Nothing
        <*> newIORef Nothing
        <*> newTVarIO False
        <*> newIORef retry

----------------------------------------------------------------

{-# INLINE readStreamState #-}
readStreamState :: Stream -> IO StreamState
readStreamState Stream{streamState} = readTVarIO streamState

----------------------------------------------------------------

closeAllStreams
    :: TVar OddStreamTable -> TVar EvenStreamTable -> Maybe E.SomeException -> IO ()
closeAllStreams ovar evar mErr0 = do
    -- The tables refuse new streams from here, which nothing would end.
    ostrms <- clearOddStreamTable ovar cause
    mapM_ finalize ostrms
    estrms <- clearEvenStreamTable evar cause
    mapM_ finalize estrms
  where
    -- Thrown by the threads reading the streams: not as an asynchronous
    -- exception, which was the caller's.
    mErr = forOthers <$> mErr0
    -- We treat /every/ ending, including 'ConnectionIsClosed', as abnormal
    -- termination: we should only report a clean termination when we receive an
    -- explicit @END_STREAM@ frame.
    finalize strm = do
        st <- readStreamState strm
        void $ atomically $ tryPutTMVar (streamInput strm) err
        case st of
            -- Without END_STREAM the body is cut short, even when the
            -- connection ended normally: not to be read as complete.
            Open _ (Body q _ _ _) -> atomically $ writeTQueue q err
            _otherwise ->
                return ()

    cause = fromMaybe (E.toException ConnectionIsClosed) mErr
    err :: Either E.SomeException a
    err = Left cause

----------------------------------------------------------------

nextForStreaming
    :: TBQueue StreamingChunk
    -> DynaNext
nextForStreaming tbq =
    let takeQ = atomically $ tryReadTBQueue tbq
        next = fillStreamBodyGetNext takeQ
     in next
