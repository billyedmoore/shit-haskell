{-# LANGUAGE ScopedTypeVariables #-}
module Main where
import Control.Exception (SomeException, evaluate, try)

evalTag :: forall a. a -> IO String
evalTag x = do
  r <- try (evaluate x) :: IO (Either SomeException a)
  pure (either (const "bottom") (const "whnf") r)

{-# NOINLINE mkBot #-}
mkBot :: Int -> Int
mkBot _ = error "boom"

main :: IO ()
main = do
  let f1 :: Int -> Int
      f1 = error "fn-bottom"
      f2 :: Int -> Int
      f2 x = f1 x
  putStrLn =<< evalTag (f1 `seq` (1 :: Int))
  putStrLn =<< evalTag (f2 `seq` (1 :: Int))
  putStrLn =<< evalTag (f2 0)
  putStrLn =<< evalTag ((\x -> mkBot x) `seq` (2 :: Int))
  putStrLn =<< evalTag (mkBot 5)
