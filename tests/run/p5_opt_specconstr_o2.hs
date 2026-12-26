{-# LANGUAGE BangPatterns #-}
module Main where

data Mode = Idle | Running !Int !Int | Paused !Int

{-# NOINLINE runMachine #-}
runMachine :: Mode -> [Either Int (Maybe Int)] -> (Int, Int)
runMachine Idle [] = (0, 0)
runMachine (Running a b) [] = (a, b)
runMachine (Paused a) [] = (a, -1)
runMachine Idle (Left x : xs) = runMachine (Running x 1) xs
runMachine Idle (Right Nothing : xs) = runMachine Idle xs
runMachine Idle (Right (Just k) : xs) = runMachine (Paused k) xs
runMachine (Running a b) (Left x : xs) = runMachine (Running (a + x) (b + 1)) xs
runMachine (Running a _) (Right Nothing : xs) = runMachine (Paused a) xs
runMachine (Running a b) (Right (Just k) : xs) = runMachine (Running (a * k) (b + 1)) xs
runMachine (Paused a) (Left x : xs) = runMachine (Running (a + x) 1) xs
runMachine (Paused a) (Right Nothing : xs) = runMachine Idle xs
runMachine (Paused a) (Right (Just k) : xs) = runMachine (Paused (a + k)) xs

{-# NOINLINE lastJust #-}
lastJust :: Maybe Int -> [Maybe Int] -> Maybe Int
lastJust acc []            = acc
lastJust acc (Nothing : t) = lastJust acc t
lastJust _   (Just x  : t) = lastJust (Just (x + 1)) t

main :: IO ()
main = do
  let cmds = [Right Nothing, Left 10, Left 5, Right (Just 3), Right Nothing, Right (Just 7), Left 2, Right (Just 4)]
  print (runMachine Idle cmds)
  print (runMachine (Running 1 0) [Right Nothing, Right Nothing])
  print (lastJust Nothing [Nothing, Just 3, Nothing, Just 9, Nothing])
  print (lastJust Nothing [Nothing, Nothing])
