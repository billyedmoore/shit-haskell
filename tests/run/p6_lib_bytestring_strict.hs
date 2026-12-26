module Main where
import qualified Data.ByteString as B

main :: IO ()
main = do
  let bs = B.pack [0, 1, 2, 10, 20, 255]
  print (B.length bs, B.head bs, B.last bs, B.unpack (B.reverse bs))
  print (B.unpack (B.take 3 bs), B.unpack (B.drop 3 bs), B.elem 20 bs)
  print (B.findIndex (> 5) bs, B.unpack (B.filter even bs))
  print (B.isPrefixOf (B.pack [0, 1]) bs, B.isSuffixOf (B.pack [20, 255]) bs, B.isInfixOf (B.pack [2, 10]) bs)
  print (B.unpack (B.intercalate (B.pack [99]) [B.pack [1, 2], B.pack [3], B.pack [4, 5]]))
  print (B.foldl' (\acc w -> acc + fromIntegral w) (0 :: Int) bs)
