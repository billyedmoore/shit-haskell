module Main where
import Control.Monad.ST (runST)
import qualified Data.Text as T
import qualified Data.Text.Array as TA
import qualified Data.Text.IO as TIO
import System.Directory (removeFile)

main :: IO ()
main = do
  let bytes = runST $ do
        ma <- TA.new 4
        TA.unsafeWrite ma 0 0x41
        TA.unsafeWrite ma 1 0x42
        TA.unsafeWrite ma 2 0x43
        TA.unsafeWrite ma 3 0x44
        a <- TA.unsafeFreeze ma
        pure [TA.unsafeIndex a i | i <- [0..3]]
  print bytes
  let path = "p6_text_io_test.tmp"
  TIO.writeFile path (T.pack "hello \x03b1\x03b2\nsecond line\n")
  TIO.appendFile path (T.pack "third\n")
  txt <- TIO.readFile path
  removeFile path
  print (T.lines txt)
