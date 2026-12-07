{-# LANGUAGE UnboxedSums, RoleAnnotations #-}
module Main where

-- 7-way unboxed sum (tests expanded arities > 6) and role annotation shadowing Prelude.Maybe.

data Maybe a = MyNothing | MyJust a
type role Maybe representational

sum7 :: (# Int | Int | Int | Int | Int | Int | Int #) -> Int
sum7 (# a | | | | | | #) = a + 10
sum7 (# | b | | | | | #) = b + 20
sum7 (# | | c | | | | #) = c + 30
sum7 (# | | | d | | | #) = d + 40
sum7 (# | | | | e | | #) = e + 50
sum7 (# | | | | | f | #) = f + 60
sum7 (# | | | | | | g #) = g + 70

main :: IO ()
main = do
  print (sum7 (# 1 | | | | | | #))
  print (sum7 (# | | | | | | 7 #))
  case MyJust (42 :: Int) of
    MyJust x -> print x
    MyNothing -> print (0 :: Int)
