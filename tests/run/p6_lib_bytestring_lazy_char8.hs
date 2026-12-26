module Main where
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.Char8 as BLC

main :: IO ()
main = do
  let lbs = BLC.fromChunks [BC.pack "line1\nli", BC.pack "ne2\nline3"]
  print (BLC.lines lbs)
  print (BLC.words (BLC.fromChunks [BC.pack "foo ", BC.pack "bar", BC.pack " baz"]))
  print (BLC.readInt (BLC.fromChunks [BC.pack "-9", BC.pack "87xyz"]))
  print (BLC.readInteger (BLC.fromChunks [BC.pack "123456", BC.pack "78901234567890!"]))
