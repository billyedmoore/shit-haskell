module Main where

{- outer comment {- nested comment -} still comment -}

layoutTest :: Int -> Int
layoutTest x =
  let { a = x + 1; b = a * 2 }
  in case b of
    0 -> 100
    n -> let c = n + 3
             d = c * 2
         in d
  where
    _unused = ()

main :: IO ()
main = print (layoutTest 0, layoutTest (-1), layoutTest 5)
