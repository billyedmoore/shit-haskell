{-# LANGUAGE PatternSynonyms, ViewPatterns #-}
-- Qualified names inside an export item's sub-list (pqueue: `MinPQueue (Data.PQueue.Prio.Min.Empty, (:<))`).
module Main (main, Q (Main.Empty, (Main.:<), Main.Q), Pair (Main.Pair, Main.pfst, psnd)) where

data Q = Q [Int] deriving Show

data Pair = Pair { pfst :: Int, psnd :: Int } deriving Show

pattern Empty :: Q
pattern Empty = Q []

pattern (:<) :: Int -> Q -> Q
pattern x :< q <- Q (x : (Q -> q)) where x :< Q xs = Q (x : xs)

main :: IO ()
main = do
  print (1 :< (2 :< Empty))
  case Q [5, 6] of
    x :< _ -> print x
    Empty -> putStrLn "empty"
  print (pfst (Pair 1 2), Pair 3 4)
