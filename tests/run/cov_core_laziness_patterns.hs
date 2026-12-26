{-# LANGUAGE BangPatterns, ViewPatterns, ScopedTypeVariables #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)

catchErr :: forall a. a -> IO String
catchErr x = do
  r <- try (evaluate x) :: IO (Either ErrorCall a)
  pure (either (const "BOTTOM") (const "OK") r)

lazyPair :: (Int, Int) -> Int
lazyPair ~(a, _) = 42 + (if True then 0 else a)

strictArg :: Int -> Int -> Int
strictArg !_ y = y

strictLet :: Int -> Int
strictLet x =
  let !y = x
  in 99 + (if False then y else 0)

asPat :: [Int] -> (Int, [Int])
asPat xs@(a:_) = (a, xs)
asPat xs       = (0, xs)

viewGuard :: [Int] -> String
viewGuard (length -> 0) = "empty"
viewGuard xs@(sum -> s)
  | s > 10, (h:_) <- xs = "big:" ++ show h ++ ":" ++ show s
  | otherwise = "small:" ++ show s

main :: IO ()
main = do
  print (lazyPair (error "boom"))
  print (case (error "boom" :: (Int, (Int, Int))) of ~(a, ~(b, c)) -> (1 :: Int) + if False then a + b + c else 0)
  catchErr (strictArg (error "boom") 1) >>= putStrLn
  catchErr (strictArg 5 10) >>= putStrLn
  catchErr (strictLet (error "boom")) >>= putStrLn
  print (asPat [1, 2, 3], asPat [])
  print (map viewGuard [[], [1, 2], [5, 6, 7]])
