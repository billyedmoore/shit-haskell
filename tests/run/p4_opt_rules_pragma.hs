module Main where

{-# NOINLINE [1] doubleIt #-}
doubleIt :: Int -> Int
doubleIt x = x + x

{-# NOINLINE [1] myMap #-}
myMap :: (a -> b) -> [a] -> [b]
myMap _ []     = []
myMap f (x:xs) = f x : myMap f xs

{-# RULES
"doubleIt/doubleIt" forall x. doubleIt (doubleIt x) = 4 * x
"myMap/myMap"       forall f g xs. myMap f (myMap g xs) = myMap (f . g) xs
  #-}

main :: IO ()
main = do
  let a = doubleIt (doubleIt 9)
      b = myMap (+ 1) (myMap (* 2) [1, 2, 3, 4, 5 :: Int])
  print (a, b)
