-- | What every util program shares: option parsing, exit codes and error
--   reports, as ~/work/util-spec/SPEC.md says.
module Common (
    Opt,
    numArg,
    positiveArg,
    parseOpts,
    exitUsage,
    secondsToMicro,
    exitError,
    reportingErrors,
) where

import qualified Control.Exception as E
import Control.Monad (foldM)
import System.Console.GetOpt
import System.Environment (getProgName)
import System.Exit
import System.IO (hPutStr, hPutStrLn, stderr)
import Text.Read (readMaybe)

-- | An option, which may refuse its argument.
type Opt o = o -> Either String o

-- | A numeric option, refused unless it reads as a non-negative number.
numArg :: (Read a, Ord a, Num a) => String -> (a -> o -> o) -> String -> Opt o
numArg name set str o = case readMaybe str of
    Just n | n >= 0 -> Right $ set n o
    _ -> Left $ "bad " ++ name ++ ": " ++ str ++ "\n"

-- | A numeric option, refused unless it reads as a positive number.
positiveArg
    :: (Read a, Ord a, Num a) => String -> (a -> o -> o) -> String -> Opt o
positiveArg name set str o = case readMaybe str of
    Just n | n > 0 -> Right $ set n o
    _ -> Left $ "bad " ++ name ++ ": " ++ str ++ "\n"

-- | Parsing the options, or showing the usage and exiting with 2.
parseOpts :: String -> [OptDescr (Opt o)] -> o -> [String] -> IO (o, [String])
parseOpts usage options def argv = case getOpt Permute options argv of
    (fs, n, []) ->
        either (exitUsage usage options) (\o -> return (o, n)) $ foldM (flip id) def fs
    (_, _, errs) -> exitUsage usage options $ concat errs

-- | Showing the message and the usage on stderr, and exiting with 2.
exitUsage :: String -> [OptDescr a] -> String -> IO b
exitUsage usage options msg = do
    hPutStr stderr msg
    hPutStr stderr $ usageInfo usage options
    exitWith $ ExitFailure 2

-- | Seconds in microseconds, clamped to what an 'Int' holds.
secondsToMicro :: Int -> Int
secondsToMicro s
    | s >= maxBound `div` 1000000 = maxBound
    | otherwise = s * 1000000

-- | Showing the message after the program name on stderr, and exiting
--   with 1.
exitError :: String -> IO b
exitError msg = do
    name <- getProgName
    hPutStrLn stderr $ name ++ ": " ++ msg
    exitWith $ ExitFailure 1

-- | Running the program, reporting an 'E.IOException', or an exception
--   which the selector gives a message for, in one line with 'exitError'.
--   The second Ctrl-C on Windows, thrown by "Signal" as
--   'E.UserInterrupt', exits with 130.  Other exceptions pass through.
reportingErrors :: (E.SomeException -> Maybe String) -> IO a -> IO a
reportingErrors select =
    E.handleJust interrupt (\_ -> exitWith $ ExitFailure 130)
        . E.handleJust reported exitError
  where
    interrupt e = if e == E.UserInterrupt then Just () else Nothing
    reported e = case E.fromException e of
        Just ioe -> Just $ show (ioe :: E.IOException)
        Nothing -> select e
