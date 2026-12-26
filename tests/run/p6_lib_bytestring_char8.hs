module Main where
import qualified Data.ByteString.Char8 as BC

main :: IO ()
main = do
  let s = BC.pack "  hello,world,42,-17  "
  print (BC.words (BC.pack "  alpha   beta\tgamma\n"))
  print (BC.lines (BC.pack "a\nb\nc\n"))
  print (BC.split ',' (BC.pack "one,two,,three"))
  print (BC.break (== ',') s)
  print (BC.readInt (BC.pack "-12345abc"), BC.readInt (BC.pack "nope"))
  print (BC.readInteger (BC.pack "999999999999999999999999rest"))
  print (BC.unpack (BC.strip s))
