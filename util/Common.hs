module Common (
    Opt,
    numArg,
    parseOpts,
    exitUsage,
    secondsToMicro,
    reportingIOErrors,
) where

import qualified Control.Exception as E
import Control.Monad (foldM)
import System.Console.GetOpt
import System.Environment (getProgName)
import System.Exit
import System.IO
import Text.Read (readMaybe)

-- | An option, which may refuse its argument.
type Opt o = o -> Either String o

-- | A numeric option, refused unless it reads as a non-negative number.
numArg :: (Read a, Ord a, Num a) => String -> (a -> o -> o) -> String -> Opt o
numArg name set str o = case readMaybe str of
    Just n | n >= 0 -> Right $ set n o
    _ -> Left $ "bad " ++ name ++ ": " ++ str ++ "\n"

-- | Parsing the options, or showing the usage and exiting with 2.
parseOpts :: String -> [OptDescr (Opt o)] -> o -> [String] -> IO (o, [String])
parseOpts usage options def argv = case getOpt Permute options argv of
    (fs, n, []) -> either (exitUsage usage options) (\o -> return (o, n)) $ foldM (flip id) def fs
    (_, _, errs) -> exitUsage usage options $ concat errs

-- | Showing the message and the usage, and exiting with 2.
exitUsage :: String -> [OptDescr a] -> String -> IO b
exitUsage usage options msg = do
    putStr msg
    putStrLn $ usageInfo usage options
    exitWith $ ExitFailure 2

-- | Seconds in microseconds, clamped to what an 'Int' holds.
secondsToMicro :: Int -> Int
secondsToMicro s
    | s >= maxBound `div` 1000000 = maxBound
    | otherwise = s * 1000000

-- | Reporting an 'E.IOException' (a refused connection, a port in use)
--   in one line, without a backtrace, and exiting with 1.  So does the
--   second Ctrl-C on Windows, thrown by "Signal" as 'E.UserInterrupt'.
reportingIOErrors :: IO a -> IO a
reportingIOErrors = E.handleJust interrupt (\_ -> exitWith $ ExitFailure 1) . E.handle report
  where
    interrupt e = if e == E.UserInterrupt then Just () else Nothing
    report e = do
        name <- getProgName
        hPutStrLn stderr $ name ++ ": " ++ show (e :: E.IOException)
        exitWith $ ExitFailure 1
