{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
-- NoFieldSelectors + DuplicateRecordFields + record update disambiguation against non-field values.
module Main (main, foo, R(..), S(..)) where

data R = R { foo :: Int, not :: Bool } deriving (Show)
data S = S { foo :: String } deriving (Show)

foo :: Int
foo = 42

bump :: R -> R
bump r = r { not = not False }

getR :: R -> (Int, Bool)
getR R { foo = x, not = b } = (x, b)

getS :: S -> String
getS S { foo = s } = s

main :: IO ()
main = do
  let r0 = R { foo = 10, not = True }
      r1 = bump r0
      s0 = S { foo = "hello" }
  print foo
  print (not True)
  print r0
  print r1
  print (getR r1)
  putStrLn (getS s0)
