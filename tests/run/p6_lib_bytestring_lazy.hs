module Main where
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL

main :: IO ()
main = do
  -- Multi-chunk lazy ByteString boundary behavior:
  let lbs = BL.fromChunks [B.pack [1, 2], B.empty, B.pack [3, 4, 5], B.pack [6]]
  print (BL.length lbs, BL.unpack lbs)
  print (BL.unpack (BL.take 4 lbs), BL.unpack (BL.drop 2 lbs))
  print (BL.splitAt 3 lbs)
  print (BL.unpack (BL.take 10 (BL.cycle (BL.pack [7, 8, 9]))))
  print (B.unpack (BL.toStrict lbs))
  print (BL.foldl' (\acc w -> acc + fromIntegral w) (0 :: Int) lbs)
