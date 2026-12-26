{-# LANGUAGE TypeApplications, ScopedTypeVariables #-}
module Main where

mkPair :: forall {k} (a :: k) b. b -> b -> (b, b)
mkPair x y = (x, y)

f :: forall a b c. (Show a, Show b, Show c) => a -> b -> c -> String
f x y z = show x ++ "," ++ show y ++ "," ++ show z

main :: IO ()
main = do
  putStrLn (f @Int @_ @Bool 1 "mid" True)
  print (mkPair @Int (3 :: Int) 4)
  print (Just @Int 42)
