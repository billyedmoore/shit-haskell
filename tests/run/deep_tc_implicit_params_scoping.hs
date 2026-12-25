{-# LANGUAGE ImplicitParams #-}
module Main where

scale :: (?factor :: Int, ?bias :: Int) => Int -> Int
scale x = x * ?factor + ?bias

applyBoth :: (?factor :: Int, ?bias :: Int) => Int -> (Int, Int)
applyBoth x =
  let outer = scale x
      inner = let ?factor = ?factor + 10 in scale x
  in (outer, inner)

formatWithPrefix :: (?prefix :: String) => String -> String
formatWithPrefix msg = ?prefix ++ ":" ++ msg

nestedLog :: (?prefix :: String) => String -> [String]
nestedLog s =
  [ formatWithPrefix s
  , let ?prefix = ?prefix ++ "/sub" in formatWithPrefix s
  , formatWithPrefix "after"
  ]

main :: IO ()
main = do
  let ?factor = 3
      ?bias = 5
  print (scale 4)
  print (applyBoth 4)
  print (let ?bias = 100 in applyBoth 4)
  let ?prefix = "app"
  print (nestedLog "start")
