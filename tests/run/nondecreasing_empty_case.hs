{-# LANGUAGE EmptyCase, NondecreasingIndentation #-}
module Main where

data Void
data Box = EmptyBox Void | FullBox Int

extract :: Box -> Int
extract b =
  case b of
    EmptyBox v -> case v of
    FullBox n -> n

nestedDo :: IO Int
nestedDo = do
  let x = 3
  do
  let y = 4
  pure (x + y)

main :: IO ()
main = do
  print (extract (FullBox 42))
  nestedDo >>= print
