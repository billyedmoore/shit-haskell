{-# LANGUAGE DuplicateRecordFields #-}
module Main where

data A = MkA { val :: Int, extraA :: String } deriving Show
data B = MkB { val :: Int, extraB :: Bool }   deriving Show

updateA :: A -> A
updateA r = r { val = 99 }

updateB :: B -> B
updateB r = r { val = 77 }

-- Target type drives disambiguation even when record expression is polymorphic
updateViaExpected :: (A -> A) -> A -> A
updateViaExpected f = f

main :: IO ()
main = do
  print (updateA (MkA 1 "hi"))
  print (updateB (MkB 2 False))
  print (updateViaExpected (\r -> r { val = 123 }) (MkA 0 "ok"))
