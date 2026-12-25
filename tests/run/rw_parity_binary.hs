{-# LANGUAGE DeriveGeneric #-}
module Main where

import Data.Binary (Binary (..), decode, encode)
import Data.Binary.Get
import Data.Binary.Put
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int32)
import Data.Word (Word16, Word32, Word64)
import GHC.Generics (Generic)

data Packet
  = Ping Word32
  | DataFrame
      { frameId      :: Word16
      , frameFlags   :: Bool
      , framePayload :: BS.ByteString
      , frameTags    :: [Int]
      }
  | Ack Word64 String
  deriving (Eq, Show, Generic)

instance Binary Packet

encodeEndian :: Put
encodeEndian = do
  putWord16be 0x1234
  putWord16le 0x1234
  putWord32be 0xDEADBEEF
  putWord32le 0xCAFEBABE
  putWord64be 0x0102030405060708
  putWord64le 0x0102030405060708
  putInt32be (-123456)
  putFloatbe 3.25
  putDoublele (-6.5)
  putByteString (BS.pack [65, 66, 67, 68])

decodeEndian :: Get (Word16, Word16, Word32, Word32, Word64, Word64, Int32, Float, Double, BS.ByteString, Bool)
decodeEndian = do
  a <- getWord16be
  b <- getWord16le
  c <- getWord32be
  d <- getWord32le
  e <- getWord64be
  f <- getWord64le
  g <- getInt32be
  h <- getFloatbe
  i <- getDoublele
  bs <- getByteString 4
  done <- isEmpty
  pure (a, b, c, d, e, f, g, h, i, bs, done)

main :: IO ()
main = do
  let raw = runPut encodeEndian
  print (LBS.length raw, LBS.unpack (LBS.take 8 raw))
  print (runGet decodeEndian raw)
  case runGetOrFail decodeEndian (LBS.take 10 raw) of
    Left (_, offset, _) -> putStrLn ("truncated@" ++ show offset)
    Right _             -> putStrLn "unexpected-ok"

  let packets =
        [ Ping 0x00FF00AA
        , DataFrame 42 True (BS.pack [0, 1, 2, 255]) [-5, 0, 7, 1024]
        , Ack 987654321012345 "done"
        ]
      encoded = encode packets
      decoded = decode encoded :: [Packet]
  print (decoded == packets, LBS.length encoded)
  mapM_ print decoded
