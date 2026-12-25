module Main where

import Data.Binary.Get
import Data.Binary.Put
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Word (Word32)

data Record = Record
  { rMagic :: Word32
  , rFloat :: Float
  , rDbl   :: Double
  , rTag   :: BS.ByteString
  } deriving (Eq, Show)

putRec :: Record -> Put
putRec (Record m f d t) = do
  putWord32be m
  putFloatbe f
  putDoublele d
  putWord32be (fromIntegral (BS.length t))
  putByteString t

getRec :: Get Record
getRec = do
  m <- getWord32be
  f <- getFloatbe
  d <- getDoublele
  len <- getWord32be
  t <- getByteString (fromIntegral len)
  pure (Record m f d t)

splitSlices :: [Int] -> BS.ByteString -> [BS.ByteString]
splitSlices _ bs | BS.null bs = []
splitSlices [] bs             = [bs]
splitSlices (k : ks) bs       =
  let (h, t) = BS.splitAt k bs
  in h : splitSlices ks t

feedIncremental :: [BS.ByteString] -> Decoder a -> Either String (a, Int, Int)
feedIncremental [] dec = finish (pushEndOfInput dec)
  where
    finish (Done remBs off val) = Right (val, fromIntegral off, BS.length remBs)
    finish (Fail _ off msg)     = Left ("fail@" ++ show off ++ ":" ++ msg)
    finish (Partial _)          = Left "unexpected-partial"
feedIncremental (c : cs) dec = case dec of
  Done remBs off val -> Right (val, fromIntegral off, BS.length remBs + sum (map BS.length (c : cs)))
  Fail _ off msg     -> Left ("fail@" ++ show off ++ ":" ++ msg)
  Partial _          -> feedIncremental cs (pushChunk dec c)

main :: IO ()
main = do
  let rec = Record 0x1A2B3C4D 12.5 (-45.25) (BS.pack [72, 83, 75, 76, 33])
      raw = LBS.toStrict (runPut (putRec rec))
      -- Feed 1, 2, 3, 1, 2, 3... bytes at a time
      chunks = splitSlices (cycle [1, 2, 3]) raw
  print (BS.length raw, length chunks)
  print (feedIncremental chunks (runGetIncremental getRec))
  -- Also feed trailing extra bytes and verify leftover count
  let chunksExtra = splitSlices (cycle [2, 1]) (raw <> BS.pack [9, 8, 7])
  print (feedIncremental chunksExtra (runGetIncremental getRec))
  -- Truncated stream must report Fail deterministically
  let truncChunks = splitSlices (cycle [2]) (BS.take 7 raw)
  case feedIncremental truncChunks (runGetIncremental getRec) of
    Left _  -> putStrLn "truncated-failed"
    Right _ -> putStrLn "unexpected-ok"
