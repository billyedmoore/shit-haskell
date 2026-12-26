module Main where
import qualified Data.ByteString as B
import System.Directory (removeFile)
import System.File.OsPath
import qualified System.OsPath as OP

main :: IO ()
main = do
  p <- OP.encodeUtf "p6_file_io_test.bin"
  let payload = B.pack [0, 1, 2, 253, 254, 255]
  writeFile' p payload
  got <- readFile' p
  removeFile "p6_file_io_test.bin"
  print (got == payload, B.unpack got)
