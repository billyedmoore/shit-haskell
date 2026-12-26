module Main where

f20 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
    -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
f20 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16 a17 a18 a19 a20 =
  a1 + 2*a2 + 3*a3 + 4*a4 + 5*a5 + 6*a6 + 7*a7 + 8*a8 + 9*a9 + 10*a10
  + 11*a11 + 12*a12 + 13*a13 + 14*a14 + 15*a15 + 16*a16 + 17*a17 + 18*a18 + 19*a19 + 20*a20

main :: IO ()
main = do
  let p7  = f20 1 2 3 4 5 6 7
      p14 = p7 8 9 10 11 12 13 14
      r1  = p14 15 16 17 18 19 20
      r2  = f20 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0
  print (r1, r2)
