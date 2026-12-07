module Main where

run :: IO Int
run = do
  let x = 10 :: Int
  y <- pure (x + 1)
  {-# SCC "step_one" #-}
    pure ()
  {-# SCC "step_two" #-}
    pure (y * 2)

main :: IO ()
main = run >>= print
