-- `(~~)` can be a value operator: it is exported and imported like any other
-- (filemanip's System.FilePath.GlobPattern).
import TildeValueOps ((~~), (/~))

main :: IO ()
main = print ("a.hs" ~~ "a.hs", "a.hs" /~ "b.hs", "x" ~~ "y")
