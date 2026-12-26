module Main where

extract :: (Int, (Int, Int)) -> (Int, Int)
extract ~(_, ~(x, y)) = (10, x + y)

fstLazy :: (Int, (Int, Int)) -> Int
fstLazy ~(_, ~(x, _)) = 42

main :: IO ()
main = do
  print (fstLazy (error "outer-pair"))
  print (fst (extract (error "boom-pair")))
  print (extract (error "fst-unused", (3, 4)))
