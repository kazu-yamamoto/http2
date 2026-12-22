{-# LANGUAGE CPP #-}

module HPACK.EncodeSpec where

#if __GLASGOW_HASKELL__ < 709
import Control.Applicative ((<$>))
#endif
import qualified Control.Exception as E
import Data.Bits
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Maybe (fromMaybe)
import Data.String (fromString)
import Data.Word (Word8)
import GHC.ForeignPtr (mallocPlainForeignPtrBytes)
import Network.ByteOrder (withReadBuffer, withWriteBuffer)
import Network.HPACK
import Network.HPACK.Internal (decodeH, decodeS, encodeS)
import Test.Hspec

spec :: Spec
spec = do
    describe "encodeHeader and decodeHeader" $ do
        it "works for Naive" $
            run Nothing EncodeStrategy{compressionAlgo = Naive, useHuffman = False} []
        it "works for NaiveH" $
            run Nothing EncodeStrategy{compressionAlgo = Naive, useHuffman = True} []
        it "works for Static" $
            run Nothing EncodeStrategy{compressionAlgo = Static, useHuffman = False} []
        it "works for StaticH" $
            run Nothing EncodeStrategy{compressionAlgo = Static, useHuffman = True} []
        it "works for Linear" $
            run Nothing EncodeStrategy{compressionAlgo = Linear, useHuffman = False} [] -- linearLens
        it "works for LinearH" $
            run Nothing EncodeStrategy{compressionAlgo = Linear, useHuffman = True} []
    describe "encodeHeader with a 0-size table" $ do
        it "works for Linear" $
            run (Just 0) EncodeStrategy{compressionAlgo = Linear, useHuffman = False} []
        it "does not use indexed fields" $ do
            runNotIndexed EncodeStrategy{compressionAlgo = Linear, useHuffman = False}
    describe "setLimitForEncoding" $ do
        -- RFC 7541, section 4.2: the smallest limit since the last field
        -- block is signaled, and then the final one.
        it "signals the smallest limit and the final one" $ do
            sizeUpdates [0, 4096] `shouldReturn` [0x20, 0x3f, 0xe1, 0x1f]
            sizeUpdates [100, 0, 50] `shouldReturn` [0x20, 0x3f, 0x13]
        it "signals a single limit once" $ do
            sizeUpdates [0] `shouldReturn` [0x20]
            sizeUpdates [4096, 0] `shouldReturn` [0x20]
        it "does not go over its own table size" $ do
            sizeUpdates [8192] `shouldReturn` [0x3f, 0xe1, 0x1f]
            sizeUpdates [0, 8192] `shouldReturn` [0x20, 0x3f, 0xe1, 0x1f]
        it "does not refer to what the smallest limit evicted" $
            withDynamicTableForEncoding 4096 $ \etbl ->
                withDynamicTableForDecoding 4096 4096 $ \dtbl -> do
                    let send = do
                            bs <- encodeHeader linear 4096 etbl field
                            decodeHeader dtbl bs `shouldReturn` field
                            return $ BS.length bs
                    full <- send
                    send `shouldReturn` 1
                    setLimitForEncoding 0 etbl
                    setLimitForEncoding 4096 etbl
                    send `shouldReturn` (4 + full)
                    send `shouldReturn` 1
    describe "encodeS" $ do
        it "round-trips a Huffman-coded string whose length needs four octets" $ do
            -- 'a' is a five-bit code, so these come to 5/8 of their length
            -- when Huffman-coded: 26416 is the first to need a four-octet
            -- length with a 7-bit prefix.  The fourth octet used to overwrite
            -- the first octet of the code.
            sequence_
                [ roundTripS n len
                | n <- [3, 5, 7]
                , len <- [100, 20000, 26415, 26416, 30000, 100000]
                ]

linear :: EncodeStrategy
linear = EncodeStrategy{compressionAlgo = Linear, useHuffman = False}

field :: [Header]
field = [(fromString "x-key", C8.pack "value")]

-- | What comes before the field in the field block after the limits are set.
-- The one after that has nothing to signal.
sizeUpdates :: [Int] -> IO [Word8]
sizeUpdates lims = withDynamicTableForEncoding 4096 $ \tbl -> do
    mapM_ (`setLimitForEncoding` tbl) lims
    first <- encode tbl
    second <- encode tbl
    BS.take 1 second `shouldSatisfy` BS.all (\w -> w .&. 0xe0 /= 0x20)
    return $ BS.unpack $ BS.dropEnd (BS.length literal) first
  where
    encode tbl = encodeHeader linear 4096 tbl field
    -- 0x40: a literal with incremental indexing, and a new name.
    literal = C8.pack "\x40\5x-key\5value"

run :: Maybe Int -> EncodeStrategy -> [Int] -> Expectation
run msz stgy lens0 = do
    let sz = fromMaybe defaultDynamicTableSize msz
    hdrs <- read <$> readFile "bench-hpack/headers.hs"
    withDynamicTableForEncoding sz $ \etbl ->
        withDynamicTableForDecoding sz 4096 $ \dtbl ->
            go etbl dtbl hdrs lens0 `shouldReturn` True
  where
    go :: DynamicTable -> DynamicTable -> [[Header]] -> [Int] -> IO Bool
    go _ _ [] _ = return True
    go etbl dtbl (h : hs) lens = do
        bs <-
            encodeHeader stgy 4096 etbl h `E.catch` \(E.SomeException e) -> do
                putStrLn $ "encodeHeader: " ++ show e
                print h
                E.throwIO e
        lens' <- case lens of
            l : ls
                | BS.length bs == l -> return ls
                | otherwise ->
                    error $
                        "The length of encoded headers should be "
                            ++ show l
                            ++ " but "
                            ++ show (BS.length bs)
            [] -> return []
        h' <-
            decodeHeader dtbl bs `E.catch` \(E.SomeException e) -> do
                putStrLn $ "decodeHeader: " ++ show e
                print h
                E.throwIO e
        if h == h'
            then go etbl dtbl hs lens'
            else do
                return False

runNotIndexed :: EncodeStrategy -> Expectation
runNotIndexed stgy = do
    hdrs <- read <$> readFile "bench-hpack/headers.hs"
    withDynamicTableForEncoding 0 $ \etbl ->
        withDynamicTableForDecoding 0 4096 $ \dtbl ->
            mapM_ (go etbl dtbl) (hdrs :: [[Header]])
  where
    go etbl _dtbl h = do
        print h
        bs <-
            encodeHeader stgy 4096 etbl h `E.catch` \(E.SomeException e) -> do
                putStrLn $ "encodeHeader: " ++ show e
                print h
                E.throwIO e
        findIndexed bs `shouldBe` False

-- check whether indexed fields are used (HPACK spec 6.1)
findIndexed :: BS.ByteString -> Bool
findIndexed = go . BS.unpack
  where
    go [] = False
    go (b : bs)
        | testBit b 7 = if clearBit b 7 <= 61 then go bs else True
        | b == 0x40 || b == 0 = go (skip (skip bs))
        | otherwise = go (skip bs)
    skip (b : bs) = drop (fromIntegral (clearBit b 7)) bs
    skip [] = []

{- fixme: form where these values come?
linearLens :: [Int]
linearLens = [250,312,26,390,288,204,224,204,200,202,204,204,206,206,228,100,204,204,218,208,228,434,208,608,232,208,208,208,98,202,208,256,168,208,208,224,208,208,382,84,242,208,208,232,208,208,208,210,210,210,210,208,210,222,208,210,400,224,238,206,206,230,252,222,202,202,198,138,250,204,216,204,204,108,96,306,250,242,208,94,226,206,264,222,40,224,810,204,38,266,144,158,254,100,206,110,132,38,254,144,102,132,102,102,102,102,102,210,230,208,204,464,224,142,198,198,410,156,250,218,130,18,26,338,284,238,222,36,142,208,92,34,552,152,206,1020,288,42,490,98,40,1884,434,300,240,206,278,278,268,252,460,632,178,220,298,144,430,746,724,202,330,144,204,206,782,146,206,206,146,240,228,204,206,208,300,144,160,146,146,38,280,220,144,146,100,144,418,206,204,294,144,300,228,204,204,146,144,240,204,244,218,230,286,102,256,202,208,206,144,146,206,836,204,842,300,220,326,182,300,148,150,204,144,144,98,146,204,206,146,100,204,222,202,202,166,268,146,40,38,142,38,206,418,318,226,174,256,246,274,208,208,208,208,208,544,254,146,146,144,268,160,572,362,178,224,590,362,3150,1034,316,402,204,228,206,206,40,146,142,266,158,142,354,380,264,702,74,424,674,410,688,322,250,300,204,188,60,298,204,206,468,230,200,232,222,208,210,272,282,252,218,724,144,238,206,208,210,100,254,146,144,124,38,112,204,204,216,168,208,276,100,206,116,100,326,892,194,102,210,102,210,206,40,126,102,100,208,98,242,206,218,278,282,292,234,144,40,144,202,288,206,98,40,146,148,40,116,850,242,38,40,40,148,204,110,290,162,662,212,218,230,100,100,134,100,1026,100,2442,100,100,100,208,100,100,112,100,164,144,100,100,100,110,100,518,202,232,342,728,46,384,204,230,100,398,100,208,114,102,290,208,246,324,782,296,280,796,636,268,84,74,246,34,38,284,612,1090,332,602,378,84,24,256,204,234,26,226,654,60,206,28,160,220,238,38,204,484,206,440,308,206,246,392,314,814,714,200,244,290,258,50,94,252,572,38,284,1050,286,24,252,24,728,46,400,390,330,214,740,368,244,38,252,32,244,252,246,36,94,22,638,296,206,304,32,34,246,240,20,306,340,28,276,226,814,638,278,40,226,50,38,34,42,630,552,252,84,244,252,240,20,198,346,284,290,202,240,300,206,102,214,204,210,430,210,208,144,252,210,240,208,304,224,208,100,354,102,210,764,102,240,210,208,208,102,208,102,208,208,100,102,208,210,100,100,154,268,222,286,256,260,92,642,232,208,262,204,146,100,260,226,146,72,206,38,98,394,1090,348,2602,112,102,490,526,312,486,366,368,368,368,368,674,46,462,202,220,210,516,906,154,384,300,280,206,102,102,102,102,102,102,102,626,102,160,88,226,50,248,34,36,632,308,1124,684,450,254,252,714,60]
-}

roundTripS :: Int -> Int -> Expectation
roundTripS n len = do
    let bs = C8.replicate len 'a'
        bufsiz = len * 4 + 64
    enc <- withWriteBuffer bufsiz $ \wbuf -> encodeS wbuf True id (`setBit` n) n bs
    gcbuf <- mallocPlainForeignPtrBytes bufsiz
    dec <-
        withReadBuffer enc $
            decodeS (.&. mask) (`testBit` n) n (decodeH gcbuf bufsiz)
    dec `shouldBe` bs
  where
    mask = (1 `shiftL` n) - 1
