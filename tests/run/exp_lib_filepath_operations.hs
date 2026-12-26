module Main where
import System.FilePath.Posix

main :: IO ()
main = do
  let p = "/usr/local" </> "bin" </> "hsc.tar.gz"
  putStrLn p
  print (takeDirectory p, takeFileName p, splitExtension p, replaceExtension p ".xz")
  putStrLn (normalise "/a/./b//c/")
  putStrLn (makeRelative "/usr/local" p)
  print (splitDirectories p)
