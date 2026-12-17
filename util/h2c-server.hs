{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Network.HTTP2.Server
import Network.Run.TCP
import Network.Socket (unsafeGracefulClose)
import System.Console.GetOpt
import System.Environment
import System.IO

import Common
import Monitor
import Server
import Signal

options :: [OptDescr (Opt Options)]
options =
    [ Option
        ['m']
        ["monitor"]
        (NoArg (\o -> Right o{optMonitor = True}))
        "run thread monitor"
    , Option
        ['G']
        ["grace"]
        (ReqArg (numArg "grace" $ \n o -> o{optGrace = n}) "<sec>")
        "wait for connections after a stop (0: close at once, default: 30)"
    , Option
        ['I']
        ["idle-timeout"]
        (ReqArg (numArg "idle timeout" $ \n o -> o{optIdleTimeout = n}) "<sec>")
        "give up a connection idle for this (0: never, default: 30)"
    ]

showUsageAndExit :: String -> IO a
showUsageAndExit = exitUsage usage options

serverOpts :: [String] -> IO (Options, [String])
serverOpts = parseOpts usage options defaultOptions

data Options = Options
    { optMonitor :: Bool
    , optGrace :: Int
    , optIdleTimeout :: Int
    }
    deriving (Show)

defaultOptions :: Options
defaultOptions =
    Options
        { optMonitor = False
        , optGrace = 30
        , optIdleTimeout = 30
        }

usage :: String
usage = "Usage: h2c-server [OPTION] addr port"

-- | Errors on a connection are the connection's own; what reaches here
--   is an IOException, such as a port in use.
main :: IO ()
main = reportingErrors (const Nothing) $ do
    labelMe "h2c-server main"
    args <- getArgs
    (opts, ips) <- serverOpts args
    (host, port) <- case ips of
        [h, p] -> return (h, p)
        _ -> showUsageAndExit ""
    withMonitor (optMonitor opts) $ do
        -- On the first Ctrl-C, connections are sent GOAWAY and drained.
        stopping <- newTVarIO False
        let stop accepting = onInterrupt $ do
                hPutStrLn stderr "stopping"
                atomically $ writeTVar stopping True
                accepting
            shutdown = readTVar stopping >>= check
            -- Closing gracefully, or a reset can wipe out GOAWAY.
            tcpSettings =
                defaultServerSettings
                    { settingsClose = \s -> unsafeGracefulClose s 5000
                    , settingsInstallShutdownHandler = stop
                    , settingsGracefulShutdownTimeout = Just $ optGrace opts
                    }
        runTCPServerWithSettings tcpSettings (Just host) port $ \s -> do
            E.bracket
                (allocSimpleConfig' s 4096 $ secondsToMicro $ optIdleTimeout opts)
                freeSimpleConfig
                (\conf -> runGracefully defaultServerConfig conf server shutdown)
        hPutStrLn stderr "stopped"
