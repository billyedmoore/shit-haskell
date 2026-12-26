module Main where

import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)

data Packet = Packet Word32 Int64 String deriving (Eq, Show)

instance Binary Packet where
  put (Packet w i s) = putWord32be w >> putInt64le i >> put s
  get = Packet <$> getWord32be <*> getInt64le <*> get

main :: IO ()
main = do
  let p = Packet 0xDEADBEEF (-1234567890123) "binary-ok"
      bytes = encode p
      dec = decode bytes :: Packet
      peekFirst = runGet (do
        w <- lookAhead getWord32be
        rest <- isolate 4 getWord32be
        pure (w, rest)) bytes
      bad = case decodeOrFail (BL.pack [1, 2]) :: Either (BL.ByteString, ByteOffset, String) (BL.ByteString, ByteOffset, Packet) of
              Left _ -> True
              Right _ -> False
  print (dec == p, peekFirst, bad)
