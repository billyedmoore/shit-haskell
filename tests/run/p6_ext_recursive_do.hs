{-# LANGUAGE RecursiveDo #-}
module Main where
import Data.IORef

data Node = Node Int (IORef Node)

main :: IO ()
main = do
  let m = mdo
        xs <- Just (1 : take 5 ys)
        ys <- Just (2 : map (+ 10) xs)
        pure (xs, ys :: [Int])
  print m
  rec r1 <- newIORef (Node 10 r2)
      r2 <- newIORef (Node 20 r1)
  Node a nxt <- readIORef r1
  Node b nxt2 <- readIORef nxt
  Node c _ <- readIORef nxt2
  print (a, b, c)
