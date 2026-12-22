{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}

module Network.HTTP2.H2.Sync (
    LoopCheck (..),
    newLoopCheck,
    syncWithSender,
    syncWithSender',
    makeOutput,
    makeOutputIO,
    enqueueOutputSIO,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import Network.Control
import qualified System.ThreadManager as T

import Network.HTTP2.H2.Context
import Network.HTTP2.H2.Queue
import Network.HTTP2.H2.Types
import Network.HTTP2.H2.Watchdog (H2Watchdog, waitingForPeer)

syncWithSender
    :: Context
    -> Stream
    -> OutputType
    -> LoopCheck
    -> IO ()
syncWithSender ctx@Context{..} strm otyp lc = do
    (pop, out) <- makeOutput strm (lcQ lc) otyp
    enqueueOutput outputQ out
    syncWithSender' ctx pop lc

makeOutput
    :: Stream -> Maybe StreamingQ -> OutputType -> IO (STM Sync, Output)
makeOutput strm mq otyp = do
    var <- newEmptyTMVarIO
    let push mout = case mout of
            Nothing -> atomically $ putTMVar var Done
            Just ot -> atomically $ putTMVar var $ Cont ot
        -- Not blocking the sender, should the result be there already.
        failed e = atomically $ void $ tryPutTMVar var $ Failed e
        pop = takeTMVar var
        out =
            Output
                { outputStream = strm
                , outputType = otyp
                , outputSync = push
                , outputFail = failed
                , outputWindowless = betweenChunks mq
                }
    return (pop, out)

-- | An output for the 'runIO' interfaces, which have no thread waiting to
-- put the rest of a body back on the queue.
--
-- The rest used to go back at once, whatever the stream's window.  With
-- none left, the sender filled a DATA frame into no room; a file read into
-- no room reads 0 octets, which is the end of the file, so a body larger than
-- the window went out cut short with END_STREAM.  A streaming body with
-- nothing queued made the sender spin instead.  So the rest goes back once
-- it can go on, the way 'syncWithSender'' does it for the other interfaces;
-- only when it has to wait is a thread used for it.
makeOutputIO
    :: Context -> Stream -> Maybe StreamingQ -> OutputType -> Output
makeOutputIO ctx@Context{..} strm mq otyp = out
  where
    push mout = case mout of
        Nothing -> return ()
        Just ot -> do
            now <- atomically $ (Just <$> ready (return Nothing)) `orElse` return Nothing
            case now of
                Just (Just True) -> enqueueOutput outputQ ot
                Just (Just False) -> return ()
                _ ->
                    T.forkManaged threadManager "H2 output waiting for its window" $ do
                        ok <- waitToContinue watchdog ready
                        when ok $ enqueueOutput outputQ ot
    ready = readyToContinue (abandonedSTM ctx) strm mq
    out =
        Output
            { outputStream = strm
            , outputType = otyp
            , outputSync = push
            , outputFail = \_ -> return ()
            , outputWindowless = betweenChunks mq
            }

-- | Whether the rest of a stream's body can go on: waiting while a
-- streaming body has nothing queued, and 'False' once the stream is closed.
-- While the stream's window is shut and is needed, it is the last argument.
readyToContinue
    :: STM ()
    -> Stream
    -> Maybe StreamingQ
    -> STM (Maybe Bool)
    -> STM (Maybe Bool)
readyToContinue stopping Stream{streamState, streamTxFlow} mq shut = (Just False <$ stopping) `orElse` do
    state <- readTVar streamState
    case state of
        Closed{} -> return $ Just False
        _ -> do
            waitStreaming' mq
            open <- (||) <$> isStreamWindowOpen streamTxFlow <*> betweenChunks mq
            if open then return (Just True) else shut

-- | Waiting for one of the above to decide.  Only the peer can open a shut
-- window, so that wait is the peer's to end, unlike one for the application.
waitToContinue
    :: H2Watchdog -> (STM (Maybe Bool) -> STM (Maybe Bool)) -> IO Bool
waitToContinue wd ready = do
    now <- atomically $ ready (return Nothing)
    case now of
        Just ok -> return ok
        Nothing -> waitingForPeer wd $ atomically $ ready retry >>= maybe retry return

enqueueOutputSIO :: Context -> Stream -> OutputType -> IO ()
enqueueOutputSIO ctx@Context{..} strm otyp = do
    let out = makeOutputIO ctx strm Nothing otyp
    enqueueOutput outputQ out

-- | Ending with 'Done' as well once the connection is abandoned, stopped
--   or ended.
syncWithSender' :: Context -> STM Sync -> LoopCheck -> IO ()
syncWithSender' ctx@Context{..} pop lc = loop
  where
    over = abandonedSTM ctx `orElse` endedSTM ctx
    loop = do
        s <- atomically $ pop `orElse` (Done <$ over)
        case s of
            Done -> return ()
            -- The stream has been reset for it.
            Failed e -> E.throwIO e
            Cont newout -> do
                cont <- checkLoop watchdog over lc
                when cont $ do
                    enqueueOutput outputQ newout
                    loop

newLoopCheck :: Stream -> Maybe StreamingQ -> IO LoopCheck
newLoopCheck strm mq =
    return $
        LoopCheck
            { lcState = streamState strm
            , lcQ = mq
            , lcWindow = streamTxFlow strm
            }

data LoopCheck = LoopCheck
    { lcState :: TVar StreamState
    , lcQ :: Maybe StreamingQ
    , lcWindow :: TVar TxFlow
    }

-- | Whether the rest of a body can go on, as 'readyToContinue': 'False'
--   as well once the library's threads are stopped, rather than waiting
--   out their grace for a window or a body that will not come.
checkLoop :: H2Watchdog -> STM () -> LoopCheck -> IO Bool
checkLoop wd stopping LoopCheck{..} = waitToContinue wd $ \shut -> (Just False <$ stopping) `orElse` do
    state <- readTVar lcState
    case state of
        Closed{} -> return $ Just False
        _ -> do
            waitStreaming' lcQ
            open <- (||) <$> isStreamWindowOpen lcWindow <*> betweenChunks lcQ
            if open then return (Just True) else shut

waitStreaming' :: Maybe StreamingQ -> STM ()
waitStreaming' Nothing = return ()
waitStreaming' (Just q) = do
    isEmpty <- isEmptyTBQueue $ sqChunks q
    check (not isEmpty)

isStreamWindowOpen :: TVar TxFlow -> STM Bool
isStreamWindowOpen txf = (> 0) . txWindowSize <$> readTVar txf
