module Main where

stepM :: Maybe Int -> Int -> Int
stepM Nothing acc = acc
stepM (Just 0) acc = acc + 1
stepM (Just n) acc = stepM (if even n then Just (n `div` 2) else Just (n - 1)) (acc + n)

stepE :: Either Int Int -> Int -> Int
stepE (Left 0) acc = acc
stepE (Right 0) acc = acc * 2
stepE (Left n) acc = stepE (Right (n - 1)) (acc + n)
stepE (Right n) acc = stepE (Left (n - 1)) (acc + n * 3)

main :: IO ()
main = print (stepM (Just 37) 0, stepM Nothing 5, stepE (Left 20) 0)
