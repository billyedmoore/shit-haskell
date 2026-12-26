{-# LANGUAGE MonoLocalBinds #-}
module Main where
f :: a -> (Int, Bool)
f x = let g _ = const () x
      in (g (1 :: Int) `seq` 1, g True `seq` True)
-- Actually force g to require polymorphism over a constrained type:
h :: Eq a => a -> (Bool, Bool)
h x = let k y = (x == x, y == y)
      in (fst (k (1 :: Int)), snd (k True))
main :: IO ()
main = print (h (1 :: Int))
