{-# LANGUAGE DeriveGeneric #-}
module Main (main) where

import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int64)
import Data.Word (Word16)
import GHC.Generics (Generic)

data Tree a
  = Leaf !Int64 !Double
  | Node !Word16 a (Tree a) (Tree a)
  deriving (Eq, Show, Generic)

instance Binary a => Binary (Tree a)

main :: IO ()
main = do
  -- Generic Binary encode/decode round-trip
  let t :: Tree String
      t = Node 7 "root" (Leaf (-123456789012) 3.25) (Node 2 "r" (Leaf 0 (-0.5)) (Leaf 99 1e10))
      enc = encode t
  print (decode enc == t, BSL.length enc > 0)

  -- Low-level Put & Get (big/little endian, float/double, lookAhead, isolate)
  let raw = runPut $ do
        putInt64be (-9876543210)
        putInt64le 1234567890
        putFloatbe 2.5
        putDoublele (-7.125)
        putByteString (BS.pack [10, 20, 30, 40])
      parsed = flip runGet raw $ do
        a <- lookAhead getInt64be
        a2 <- getInt64be
        b <- getInt64le
        f <- getFloatbe
        d <- getDoublele
        bs <- isolate 4 (getByteString 4)
        e <- isEmpty
        pure (a == a2, a, b, f, d, BS.unpack bs, e)
  print parsed

  -- Incremental decoder feeding 3-byte chunks
  let chunks = go (BSL.toStrict enc)
        where
          go bs | BS.null bs = []
                | otherwise  = let (h, r) = BS.splitAt 3 bs in h : go r
      feed (Done rest _ val) _ = (BS.null rest, val == t)
      feed (Fail _ _ msg) _    = error msg
      feed (Partial k) (c:cs)  = feed (k (Just c)) cs
      feed (Partial k) []      = feed (k Nothing) []
  print (feed (runGetIncremental (get :: Get (Tree String))) chunks)
