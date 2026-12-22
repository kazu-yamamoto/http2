{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Network.HTTP2.H2.HPACK (
    hpackEncodeHeader,
    hpackEncodeHeaderRest,
    hpackDecodeHeader,
    hpackDecodePromise,
    hpackDecodeTrailer,
    hpackDiscardHeader,
    just,
    fixHeaders,
) where

import qualified Control.Exception as E
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.ByteString.Internal (create)
import qualified Data.ByteString.Lazy as BS.Lazy
import Data.Char (isDigit)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Utils (copyBytes)
import Network.ByteOrder
import Network.HTTP.Semantics
import Network.HTTP.Types

import Imports
import Network.HPACK
import Network.HTTP2.Frame
import Network.HTTP2.H2.Context
import Network.HTTP2.H2.Types

-- $setup
-- >>> :set -XOverloadedStrings

----------------------------------------------------------------

fixHeaders :: ResponseHeaders -> ResponseHeaders
fixHeaders hdr = deleteUnnecessaryHeaders hdr

deleteUnnecessaryHeaders :: ResponseHeaders -> ResponseHeaders
deleteUnnecessaryHeaders hdr = filter del hdr
  where
    del (k, _) = k `notElem` headersToBeRemoved

headersToBeRemoved :: [HeaderName]
headersToBeRemoved =
    [ hConnection
    , "Transfer-Encoding"
    , "Keep-Alive"
    , "Proxy-Connection"
    , "Upgrade"
    ]

----------------------------------------------------------------

strategy :: EncodeStrategy
strategy = EncodeStrategy{compressionAlgo = Linear, useHuffman = False}

-- Set-Cookie: contains only one cookie value.
-- So, we don't need to split it.
hpackEncodeHeader
    :: Context
    -> Buffer
    -> BufferSize
    -> TokenHeaderList
    -> IO (TokenHeaderList, Int)
hpackEncodeHeader Context{..} buf siz ths =
    encodeTokenHeader buf siz strategy True encodeDynamicTable ths

hpackEncodeHeaderLoop
    :: Context
    -> Buffer
    -> BufferSize
    -> TokenHeaderList
    -> IO (TokenHeaderList, Int)
hpackEncodeHeaderLoop Context{..} buf siz hs =
    encodeTokenHeader buf siz strategy False encodeDynamicTable hs

-- | Encode the rest of a header block whose start 'hpackEncodeHeader' wrote
--
-- For a block that did not fit where it was being written.  Grows the buffer
-- as needed: a header that does not fit is retried with a larger buffer (the
-- encoder does not modify the dynamic table for a header it could not write).
hpackEncodeHeaderRest
    :: Context
    -> BufferSize
    -- ^ Initial buffer size
    -> TokenHeaderList
    -> IO BS.Lazy.ByteString
hpackEncodeHeaderRest ctx = go []
  where
    go acc _ [] = return $ BS.Lazy.fromChunks (reverse acc)
    go acc siz ths = do
        (chunk, ths') <- E.bracket (mallocBytes siz) free $ \buf -> do
            (ths', len) <- hpackEncodeHeaderLoop ctx buf siz ths
            chunk <- create len $ \p -> copyBytes p buf len
            return (chunk, ths')
        if BS.null chunk
            then go acc (siz * 2) ths -- no progress: grow
            else go (chunk : acc) siz ths'

----------------------------------------------------------------

-- | A request on a server and a response on a client.
hpackDecodeHeader
    :: HeaderBlockFragment -> StreamId -> Context -> IO TokenHeaderTable
hpackDecodeHeader hdrblk sid ctx = hpackDecodeValid "illegal header" valid hdrblk sid ctx
  where
    valid
        | isClient ctx = checkResponseHeader
        | otherwise = checkRequestHeader

-- | The request in a PUSH_PROMISE.
hpackDecodePromise
    :: HeaderBlockFragment -> StreamId -> Context -> IO TokenHeaderTable
hpackDecodePromise = hpackDecodeValid "illegal promise" checkRequestHeader

hpackDecodeTrailer
    :: HeaderBlockFragment -> StreamId -> Context -> IO TokenHeaderTable
hpackDecodeTrailer = hpackDecodeValid "illegal trailer" checkTrailer

-- | Decode a field block, and refuse a malformed message with a stream
--   error (RFC 9113, section 8.1.1).
hpackDecodeValid
    :: ReasonPhrase
    -> (TokenHeaderTable -> Bool)
    -> HeaderBlockFragment
    -> StreamId
    -> Context
    -> IO TokenHeaderTable
hpackDecodeValid illegal valid hdrblk sid ctx = do
    tbl <- hpackDecode illegal hdrblk sid ctx
    unless (valid tbl) $
        E.throwIO $
            StreamErrorIsSent ProtocolError sid illegal
    return tbl

-- | Decode a field block for a stream we no longer have, and discard the result
--
-- The block must still be decoded: it may modify the dynamic table.
hpackDiscardHeader :: HeaderBlockFragment -> StreamId -> Context -> IO ()
hpackDiscardHeader hdrblk sid ctx =
    void (hpackDecode "illegal header" hdrblk sid ctx) `E.catch` ignore
  where
    -- Decoded to the end, so there is nothing to refuse: the message goes
    -- nowhere anyway.
    ignore StreamErrorIsSent{} = return ()
    ignore e = E.throwIO e

-- | Decode a field block, reporting a block we could not get through as a
-- connection error, and a malformed message in a block decoded to the end
-- as a stream error.
--
-- The first argument says which kind of block it was, since the peer reads
-- this in the GOAWAY and "illegal trailer" about a request's headers is a
-- confusing thing to be told.
hpackDecode
    :: ReasonPhrase
    -> HeaderBlockFragment
    -> StreamId
    -> Context
    -> IO TokenHeaderTable
hpackDecode illegal hdrblk sid Context{..} =
    decodeTokenHeader decodeDynamicTable hdrblk `E.catch` handl
  where
    -- A malformed message: 'decodeTokenHeader' says so only once it has
    -- decoded the whole block, so the dynamic table is up to date and the
    -- connection can go on.  A stream error, as RFC 9113 section 8.1.1 has
    -- it.  This used to be a connection error, as the block was abandoned
    -- at the malformed field; one request with an upper-case field name
    -- closed the connection, every other stream on it with it.
    handl IllegalHeaderName =
        E.throwIO $ StreamErrorIsSent ProtocolError sid illegal
    -- Too many fields, or too large a decoded size (RFC 9113 section
    -- 6.5.2): either way, the header list is too large.
    handl TooLargeHeader =
        E.throwIO $ StreamErrorIsSent ProtocolError sid "header list too large"
    -- A block we could not get through: our dynamic table now holds the
    -- entries decoded before the throw and nothing after them -- no longer
    -- what the peer's encoder believes we have.  Section 10.5.1: "The field
    -- block MUST be processed to ensure a consistent connection state,
    -- unless the connection is closed."  We did not, so it must be.
    handl e = do
        let msg = fromString $ show e
        E.throwIO $ ConnectionErrorIsSent CompressionError sid msg

checkRequestHeader :: TokenHeaderTable -> Bool
checkRequestHeader (ths, reqvt)
    | isJust mStatus = False
    | isNothing mMethod = False
    | not (all checkField ths) = False
    | not (all visible [mMethod, mScheme, mPath, mAuthority]) = False
    | not (checkContentLength ths) = False
    -- RFC 9113 Section 8.5: :authority only, no :scheme nor :path.
    | mMethod == Just "CONNECT" =
        isNothing mPath
            && isNothing mScheme
            && isJust mAuthority
            && checkAuth mAuthority mHost
    | isNothing mScheme = False
    | isNothing mPath = False
    | mPath == Just "" = False
    | otherwise = checkAuth mAuthority mHost
  where
    mStatus = getFieldValue tokenStatus reqvt
    mScheme = getFieldValue tokenScheme reqvt
    mPath = getFieldValue tokenPath reqvt
    mMethod = getFieldValue tokenMethod reqvt
    mAuthority = getFieldValue tokenAuthority reqvt
    mHost = getFieldValue tokenHost reqvt
    -- No spaces or controls in the parts of a request line, which they
    -- would break up in HTTP/1.1.
    visible = maybe True $ BS.all $ \w -> w > 0x20 && w /= 0x7f

-- | The pseudo-header fields of a request.  The decoder leaves
--   pseudo-header fields in the 'ValueTable' only.
requestPseudos :: [Token]
requestPseudos = [tokenMethod, tokenScheme, tokenPath, tokenAuthority]

hasAny :: ValueTable -> [Token] -> Bool
hasAny vt = any $ \t -> isJust $ getFieldValue t vt

-- | :status is the only pseudo-header field of a response, and a must
--   (RFC 9113, section 8.3.2).
checkResponseHeader :: TokenHeaderTable -> Bool
checkResponseHeader (ths, vt) =
    maybe False isStatus (getFieldValue tokenStatus vt)
        && not (vt `hasAny` requestPseudos)
        && all checkField ths
        && checkContentLength ths
  where
    isStatus v = BS.length v == 3 && C8.all isDigit v

-- | No pseudo-header fields in trailers (RFC 9113, section 8.1).
checkTrailer :: TokenHeaderTable -> Bool
checkTrailer (ths, vt) =
    not (vt `hasAny` (tokenStatus : requestPseudos)) && all checkField ths

-- | What RFC 9113 asks of a regular field: a valid name and value (section
--   8.2.1), and not a connection-specific one (section 8.2.2).
checkField :: TokenHeader -> Bool
checkField (t, v)
    | BS.any isForbidden v = False
    | t == tokenTE = v == "trailers"
    | t == tokenConnection || t == tokenTransferEncoding = False
    -- Only a name out of the static table can be a bad one.
    | isMaxTokenIx (tokenIx t) =
        BS.all isNameOctet name && name `notElem` connectionSpecific
    | otherwise = True
  where
    name = tokenFoldedKey t
    isForbidden w = w == 0x00 || w == 0x0a || w == 0x0d
    -- Upper-case letters are refused by the decoder.
    isNameOctet w = w > 0x20 && w < 0x7f && w /= 0x3a
    connectionSpecific = ["keep-alive", "proxy-connection", "upgrade"]

-- | Every Content-Length is a number, and the same one.
checkContentLength :: TokenHeaderList -> Bool
checkContentLength ths = case [v | (t, v) <- ths, t == tokenContentLength] of
    [] -> True
    v : vs -> isLength v && all (== v) vs
  where
    isLength v = case C8.readInteger v of
        Just (n, "") -> C8.all isDigit v && n <= toInteger (maxBound :: Int)
        _ -> False

checkAuth :: Maybe ByteString -> Maybe ByteString -> Bool
checkAuth Nothing Nothing = False
checkAuth (Just a) (Just h) | a /= h = False
checkAuth _ _ = True

{-# INLINE just #-}
just :: Maybe a -> (a -> Bool) -> Bool
just Nothing _ = False
just (Just x) p
    | p x = True
    | otherwise = False
