module Main where
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL

main :: IO ()
main = do
  let lt = TL.fromChunks [T.pack "hel", T.empty, T.pack "lo ", T.pack "wor", T.pack "ld!"]
  print (TL.length lt, TL.unpack lt)
  print (TL.words lt, TL.splitOn (TL.pack "o") lt)
  print (TL.take 7 lt, TL.drop 4 lt)
  print (TL.toStrict lt == T.pack "hello world!")
  print (TL.take 10 (TL.cycle (TL.pack "abc")))
