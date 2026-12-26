module Main where
import System.Directory
import System.FilePath ((</>))

main :: IO ()
main = do
  let dir = "p6_dir_test_root"
      sub = dir </> "nested"
      fp  = sub </> "hello.txt"
  createDirectoryIfMissing True sub
  writeFile fp "content-p6"
  e1 <- doesDirectoryExist sub
  e2 <- doesFileExist fp
  sz <- getFileSize fp
  entries <- listDirectory sub
  removePathForcibly dir
  e3 <- doesDirectoryExist dir
  print (e1, e2, sz, entries, e3)
