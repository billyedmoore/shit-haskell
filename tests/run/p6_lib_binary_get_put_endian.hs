module Main where
import Data.Binary.Get
import Data.Binary.Put
import Data.Word

main :: IO ()
main = do
  let bs = runPut $ do
        putWord16be 0x1234
        putWord16le 0x1234
        putWord32be 0xdeadbeef
        putWord64le 0x0102030405060708
        putDoublebe 3.25
        putFloatle (-1.5)
      res = flip runGet bs $ do
        a <- getWord16be
        b <- getWord16le
        c <- getWord32be
        d <- getWord64le
        e <- getDoublebe
        f <- getFloatle
        pure (a, b, c, d, e, f)
  print res
