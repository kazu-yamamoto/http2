module Monitor (monitor, withMonitor, labelMe) where

import Control.Concurrent (threadDelay)
import Control.Monad
import Data.List
import Data.Maybe
import GHC.Conc.Sync
import qualified System.ThreadManager as T

-- | Running the action with the monitor every second, if wanted, in a
--   thread killed and waited for once the action is done.
withMonitor :: Bool -> IO a -> IO a
withMonitor False action = action
withMonitor True action = T.withThreadManager 1000000 $ \mgr -> do
    T.forkManaged mgr "monitor" $ monitor $ threadDelay 1000000
    action

monitor :: IO () -> IO ()
monitor action = do
    labelMe "monitor"
    forever $ do
        action
        threadSummary >>= mapM_ (putStrLn . showT)
        putStr "\n"
  where
    showT (i, l, s) = i ++ " " ++ l ++ ": " ++ show s

threadSummary :: IO [(String, String, ThreadStatus)]
threadSummary = listThreads >>= mapM summary . sort
  where
    summary t = do
        let idstr = drop 9 $ show t
        l <- fromMaybe "(no name)" <$> threadLabel t
        s <- threadStatus t
        return (idstr, l, s)

labelMe :: String -> IO ()
labelMe lbl = do
    tid <- myThreadId
    labelThread tid lbl
