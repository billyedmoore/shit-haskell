{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, IncoherentInstances #-}
module Main where

class Pick a b where
  pick :: a -> b -> String

instance Pick Int b where
  pick _ _ = "left-int"

instance Pick a Bool where
  pick _ _ = "right-bool"

-- Without IncoherentInstances, committing to Pick a Bool here is rejected
-- because Pick Int b unifies with it at a ~ Int.
usePick :: a -> String
usePick x = pick x True

main :: IO ()
main = do
  putStrLn (usePick (1 :: Int))
  putStrLn (usePick "hi")
  putStrLn (pick (1 :: Int) 'a')
