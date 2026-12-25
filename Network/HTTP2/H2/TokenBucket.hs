-- | A limit which lets a burst pass, but not a rate kept up for long.
module Network.HTTP2.H2.TokenBucket (
    TokenBucket,
    newTokenBucket,
    takeToken,
) where

import Data.IORef
import GHC.Clock (getMonotonicTime)

-- | The tokens left, and when they were counted, in seconds.
data Tokens = Tokens Double Double deriving (Eq, Show)

newtype TokenBucket = TokenBucket (IORef Tokens)

-- | A full bucket, of this many tokens.
newTokenBucket :: Int -> IO TokenBucket
newTokenBucket burst = do
    now <- getMonotonicTime
    TokenBucket <$> newIORef (Tokens (fromIntegral burst) now)

-- | Taking a token from a bucket of this many, which gets this many back
--   per second.  'False' if there is none.  Not atomic: only the receiver
--   takes them.
takeToken :: TokenBucket -> Int -> Int -> IO Bool
takeToken (TokenBucket ref) burst rate = do
    now <- getMonotonicTime
    (ok, tokens) <- takeTokenAt now burst rate <$> readIORef ref
    writeIORef ref tokens
    return ok

-- |
--
-- >>> takeTokenAt 10 100 33 (Tokens 100 0)
-- (True,Tokens 99.0 10.0)
-- >>> takeTokenAt 10 100 33 (Tokens 0 10)
-- (False,Tokens 0.0 10.0)
-- >>> takeTokenAt 11 100 33 (Tokens 0 10)
-- (True,Tokens 32.0 11.0)
takeTokenAt :: Double -> Int -> Int -> Tokens -> (Bool, Tokens)
takeTokenAt now burst rate (Tokens n0 past)
    | n >= 1 = (True, Tokens (n - 1) now)
    | otherwise = (False, Tokens n now)
  where
    n = min (fromIntegral burst) $ n0 + (now - past) * fromIntegral rate
