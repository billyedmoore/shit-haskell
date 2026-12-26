module Main where

import qualified Base as B
import Mid hiding (Green)

localShadow :: String
localShadow =
  let shadowed = "local"
  in shadowed ++ "/" ++ Mid.shadowed ++ "/" ++ B.shadowed

main :: IO ()
main = do
  print (1 @@ 2 @@ 3)
  print (Red, Blue, B.Green)
  print (helper (Pub 42), midOnly 9)
  putStrLn localShadow
