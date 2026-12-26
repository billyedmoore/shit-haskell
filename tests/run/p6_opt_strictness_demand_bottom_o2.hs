module Main where
import Control.Exception (SomeException, evaluate, try)

{-# NOINLINE pickFirst #-}
pickFirst :: Int -> Int -> Int
pickFirst x _y = x + 1

{-# NOINLINE strictBoth #-}
strictBoth :: Int -> Int -> Int
strictBoth x y = x `seq` y `seq` (x + y)

{-# NOINLINE diverge #-}
diverge :: Int -> Int
diverge 0 = error "hit-zero"
diverge n = diverge (n - 1)

chk :: Int -> IO String
chk v = do
  r <- try (evaluate v) :: IO (Either SomeException Int)
  pure (either (const "EXN") show r)

main :: IO ()
main = do
  putStrLn =<< chk (pickFirst 10 (error "unused"))
  putStrLn =<< chk (strictBoth 10 (error "used"))
  putStrLn =<< chk (pickFirst 41 (diverge 5))
  putStrLn =<< chk (diverge 3)
