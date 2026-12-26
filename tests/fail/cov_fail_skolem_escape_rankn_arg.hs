{-# LANGUAGE RankNTypes #-}
module Main where
useId :: (forall a. a -> a) -> (Int, Bool)
useId f = (f 1, f True)
bad :: (Int, Bool)
bad = useId (\x -> if x then True else False)
main :: IO ()
main = print bad
