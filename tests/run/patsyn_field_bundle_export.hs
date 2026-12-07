module Main where
import PatSynFieldBundle (LocInfo(..), pattern LocInfo)

main :: IO ()
main = do
  let x = LocInfo "foo.hs" 7
  print (locFile x, locLine x)
