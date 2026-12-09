-- Without UnboxedTuples, `(#` is a parenthesis followed by the operator `#` (tidal-core:
-- `crunch = (# crush 3)`).
infixl 1 #
(#) :: Int -> Int -> Int
a # b = a * 10 + b

crunch :: Int -> Int
crunch = (# 3)

main :: IO ()
main = do
  print (crunch 4, (4 #) 5, (#) 1 2, (# 7) 8)
  print [(# 1) x | x <- [1, 2]]
