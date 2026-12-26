module Main where
import Data.Version
import Text.ParserCombinators.ReadP (readP_to_S)

main :: IO ()
main = do
  let v1 = makeVersion [1, 2, 3]
      v2 = makeVersion [1, 10, 0]
      v3 = makeVersion [1, 2, 3]
  print (showVersion v1, showVersion v2)
  print (v1 < v2, v1 == v3, compare v2 v1)
  print (readP_to_S parseVersion "2.4.11")
