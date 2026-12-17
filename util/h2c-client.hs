{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Main where

import Control.Concurrent.STM
import qualified Control.Exception as E
import qualified Data.ByteString.Char8 as C8
import qualified Data.List.NonEmpty as NE
import Network.HTTP2.Client
import Network.Run.TCP (openClientSocketWith, resolve)
import Network.Socket
import System.Console.GetOpt
import System.Environment
import System.Exit
import System.IO

import Client
import Common
import Monitor
import Signal

defaultOptions :: Options
defaultOptions =
    Options
        { optPerformance = 0
        , optNumOfReqs = 1
        , optMonitor = False
        , optInteractive = False
        , optTimeout = 30
        , optIdleTimeout = 30
        }

usage :: String
usage = "Usage: h2c-client [OPTION] addr port [path]"

options :: [OptDescr (Opt Options)]
options =
    [ Option
        ['t']
        ["performance"]
        (ReqArg (numArg "size" $ \n o -> o{optPerformance = n}) "<size>")
        "measure performance"
    , Option
        ['n']
        ["number-of-requests"]
        (ReqArg (positiveArg "number of requests" $ \n o -> o{optNumOfReqs = n}) "<n>")
        "specify the number of requests"
    , Option
        ['m']
        ["monitor"]
        (NoArg (\o -> Right o{optMonitor = True}))
        "run thread monitor"
    , Option
        ['i']
        ["interactive"]
        (NoArg (\o -> Right o{optInteractive = True}))
        "enter interactive mode"
    , Option
        ['T']
        ["timeout"]
        (ReqArg (numArg "timeout" $ \n o -> o{optTimeout = n}) "<sec>")
        "give up a connection after this (0: never, default: 30; not with -i)"
    , Option
        ['I']
        ["idle-timeout"]
        (ReqArg (numArg "idle timeout" $ \n o -> o{optIdleTimeout = n}) "<sec>")
        "give up a connection idle for this (0: never, default: 30)"
    ]

showUsageAndExit :: String -> IO a
showUsageAndExit = exitUsage usage options

clientOpts :: [String] -> IO (Options, [String])
clientOpts = parseOpts usage options defaultOptions

main :: IO ()
main = reportingErrors http2Error $ do
    labelMe "h2c-client main"
    args <- getArgs
    (opts, ips) <- clientOpts args
    (host, port, paths) <- case ips of
        [] -> showUsageAndExit ""
        _ : [] -> showUsageAndExit ""
        h : p : [] -> return (h, p, ["/"])
        h : p : ps -> return (h, p, C8.pack <$> ps)
    withMonitor (optMonitor opts) $ do
        let cliconf = defaultClientConfig{authority = host}
        -- On the first Ctrl-C, the connection is closed with GOAWAY.
        interrupted <- newTVarIO False
        onInterrupt $ atomically $ writeTVar interrupted True
        giveUp <- givingUp opts interrupted
        -- Without -T in interactive mode, connecting is bounded by -I.
        connecting <-
            if optInteractive opts
                then (`orElse` giveUp) <$> deadline (optIdleTimeout opts)
                else return giveUp
        r <-
            run'
                cliconf
                host
                port
                (secondsToMicro $ optIdleTimeout opts)
                (client' opts paths)
                connecting
                giveUp
        case r of
            Right () -> return ()
            Left why -> do
                case why of
                    TimedOut -> do
                        hPutStrLn stderr "Gave up: timeout"
                        exitWith $ ExitFailure 124
                    Interrupted -> do
                        hPutStrLn stderr "Gave up: interrupted"
                        exitWith $ ExitFailure 130

-- | Why a connection was given up on.
data GivenUp = TimedOut | Interrupted

-- | What a connection gives up on: its deadline, unless it is interactive,
--   and an interrupt.
givingUp :: Options -> TVar Bool -> IO (STM GivenUp)
givingUp opts interrupted = do
    expired <-
        if optInteractive opts
            then return retry
            else deadline $ optTimeout opts
    return $ expired `orElse` (Interrupted <$ (readTVar interrupted >>= check))

-- | 'TimedOut' once the seconds given have passed; never for 0.
deadline :: Int -> IO (STM GivenUp)
deadline 0 = return retry
deadline n = do
    expired <- registerDelay $ secondsToMicro n
    return $ TimedOut <$ (readTVar expired >>= check)

-- | The library's exceptions, reported in one line.
http2Error :: E.SomeException -> Maybe String
http2Error e = show <$> (E.fromException e :: Maybe HTTP2Error)

-- | Connecting, given up on with the first 'STM', and running the client,
--   given up on with the second.  Closing gracefully after the client, or
--   a reset can wipe out GOAWAY.
run'
    :: ClientConfig
    -> HostName
    -> ServiceName
    -> Int
    -> Client a
    -> STM g
    -> STM g
    -> IO (Either g a)
run' cliconf host port idle f connecting giveUp = do
    addr <- resolve Stream (Just host) port [AI_ADDRCONFIG] NE.head
    E.bracket
        (openClientSocketWith [] addr connecting)
        (either (const $ return ()) (`gracefulClose` 1000)) $ \case
        Left g -> return $ Left g
        Right s ->
            E.bracket
                (allocSimpleConfig' s 4096 idle)
                freeSimpleConfig
                (\conf -> runWith cliconf conf f giveUp)

client' :: Options -> [Path] -> Client ()
client' opts paths sendRequest _aux
    | optInteractive opts = do
        let action = client opts paths sendRequest _aux
        console opts paths action _aux
        return ()
    | otherwise = client opts paths sendRequest _aux
