module Main where
import System.FilePath

main :: IO ()
main = do
  let p = "/usr/local/bin/my.tool.tar.gz"
  print (splitFileName p, takeDirectory p, takeFileName p, takeBaseName p)
  print (takeExtension p, dropExtension p, splitExtensions p, replaceExtension p ".zip")
  print (splitDirectories "/a/b/c", joinPath ["a", "b", "c"], "dir" </> "sub" <.> "hs")
  print (normalise "/a/./b//c/", isAbsolute p, isRelative "a/b")
