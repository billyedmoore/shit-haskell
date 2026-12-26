{-# LANGUAGE DeriveGeneric, DeriveAnyClass, DerivingStrategies #-}
module Main where

import Control.DeepSeq (NFData(..), NFData1, force, ($!!), rnf1)
import Control.Exception (ErrorCall, evaluate, try)
import Data.Array (Array, array, ixmap, accum, (!), elems)
import Data.Binary (Binary(..), encode, decode)
import Data.Binary.Get (Decoder(..), runGetIncremental)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import GHC.Generics (Generic, Generic1)

data Packet = Packet
  { pId :: Int
  , pLabel :: String
  , pNums :: [Double]
  , pBig :: Integer
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (Binary, NFData)

data Box a = BEmpty | BPair a a
  deriving stock (Eq, Show, Generic, Generic1)
  deriving anyclass (NFData, NFData1)

feedOneByOne :: Binary a => Decoder a -> [BS.ByteString] -> Either String a
feedOneByOne (Done _ _ v) _ = Right v
feedOneByOne (Fail _ _ msg) _ = Left msg
feedOneByOne (Partial k) [] = feedOneByOne (k Nothing) []
feedOneByOne (Partial k) (c:cs) = feedOneByOne (k (Just c)) cs

main :: IO ()
main = do
  let pkt = Packet 42 "payload" [1.5, -2.25, 0.0] (10 ^ (30 :: Int) + 7)
      enc = encode pkt
      dec = decode enc :: Packet
      chunks = map BS.singleton (BS.unpack (LBS.toStrict enc))
      inc = feedOneByOne (runGetIncremental get) chunks :: Either String Packet
      trunc = feedOneByOne (runGetIncremental get) (take 3 chunks) :: Either String Packet
  print (dec == pkt, inc == Right pkt, either (const "trunc-err") (const "unexpected") trunc)
  r1 <- try (evaluate (force (BPair (1 :: Int) (error "deep-boom")))) :: IO (Either ErrorCall (Box Int))
  r2 <- try (evaluate (rnf1 (BPair (1 :: Int) 2))) :: IO (Either ErrorCall ())
  print (either (const "caught-deep") show r1, r2)
  print ((\x -> x + 1) $!! (41 :: Int))
  let m = array ((0, 0), (1, 2)) [((r, c), r * 10 + c) | r <- [0..1], c <- [0..2]] :: Array (Int, Int) Int
      t = ixmap ((0, 0), (2, 1)) (\(r, c) -> (c, r)) m
      m2 = accum (+) (fmap (* 2) m) [((0, 1), 100), ((1, 2), 200)]
  print (elems t, t ! (2, 1), elems m2)
