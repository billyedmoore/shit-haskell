{-# LANGUAGE MagicHash #-}
-- Derived Read for constructors and record fields with trailing '#' (MagicHash).
module Main where

data T#
  = T1# Int
  | MkT# { runT# :: Int, val# :: Bool }
  deriving (Eq, Show, Read)

main :: IO ()
main = do
  let a = T1# 42
      b = MkT# { runT# = 7, val# = True }
  putStrLn (show a)
  print (read (show a) == a)
  putStrLn (show b)
  print (read (show b) == b)
