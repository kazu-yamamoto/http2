{-# LANGUAGE OverloadedStrings #-}

module ServerSpec (spec) where

import Control.Concurrent
import qualified Control.Exception as E
import Data.ByteString.Builder (byteString)
import Network.HTTP.Types
import Network.Run.TCP
import Network.Socket (unsafeGracefulClose)
import System.Exit
import System.Process.Typed
import Test.Hspec

import Network.HTTP2.Server

port :: String
port = "8080"

host :: String
host = "127.0.0.1"

spec :: Spec
spec = do
    describe "server" $ do
        it "handles error cases" $
            E.bracket (forkIO runServer) killThread $ \_ -> do
                runProcess (proc "h2spec" $ ["-h", host, "-p", port] ++ sections)
                    `shouldReturn` ExitSuccess

-- | h2spec goes by RFC 7540 and cannot leave cases out.  Not here, as RFC
--   9113 does not ask for errors: http2/5.1/8 and 11 (DATA on a closed
--   stream) and http2/5.3.1 (a stream depending on itself).
sections :: [String]
sections =
    ["generic", "hpack"]
        ++ map ("http2/" ++) ["3", "4", "5.1.1", "5.1.2", "5.4", "5.5", "6", "7", "8"]
        ++ ["http2/5.1/" ++ show n | n <- [1 .. 13 :: Int], n `notElem` [8, 11]]

runServer :: IO ()
runServer = runTCPServerWithSettings gracefulSettings (Just host) port runHTTP2Server
  where
    runHTTP2Server s =
        E.bracket
            (allocSimpleConfig s 4096)
            freeSimpleConfig
            (\conf -> run defaultServerConfig conf server)

server :: Server
server req _aux sendResponse = case requestMethod req of
    Just "GET" -> case requestPath req of
        Just "/" -> sendResponse responseHello []
        _ -> sendResponse response404 []
    _ -> sendResponse response405 []

responseHello :: Response
responseHello = responseBuilder ok200 header body
  where
    header = [("Content-Type", "text/plain")]
    body = byteString "Hello, world!\n"

response404 :: Response
response404 = responseNoBody notFound404 []

response405 :: Response
response405 = responseNoBody methodNotAllowed405 []

-- | Closing gracefully, as an HTTP/2 server should.
gracefulSettings :: ServerSettings
gracefulSettings = defaultServerSettings{settingsClose = \s -> unsafeGracefulClose s 5000}
