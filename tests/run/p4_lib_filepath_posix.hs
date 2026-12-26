module Main where

import System.FilePath

main :: IO ()
main = do
  let p = "/usr/local" </> "bin" </> "ghc" <.> "exe"
      (base, ext) = splitExtension p
      rel = makeRelative "/usr/local" p
      norm = normalise "/a//b/./c/"
  print (p, base, ext, takeDirectory p, takeFileName p, replaceExtension p ".o", rel, norm, splitDirectories "/a/b/c")
