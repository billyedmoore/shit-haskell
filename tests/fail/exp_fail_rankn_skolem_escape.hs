{-# LANGUAGE RankNTypes #-}
module Main where

newtype Tag s a = Tag a

runScoped :: (forall s. Tag s Int -> a) -> a
runScoped f = f (Tag 42)

-- Returning `Tag s Int` leaks the universally quantified skolem `s`.
leaked = runScoped id

main :: IO ()
main = case leaked of Tag n -> print n
