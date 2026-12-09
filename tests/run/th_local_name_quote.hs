{-# LANGUAGE TemplateHaskell, ScopedTypeVariables #-}
-- A name quote of a local variable passed to a splice (vector's tests:
-- `$(testProperties ['prop_eq, ...]) where prop_eq = ...`).
import THNames

f :: Int -> [(String, Int)]
f n = $(pairs ['one, 'two, 'n])
  where
    one = n + 1
    two :: Int = n * 2

g :: Int -> [(String, Int)]
g k = let three = k * 3 in $(pairs ['three, 'k])

main :: IO ()
main = do
  print (f 5)
  print (g 2)
