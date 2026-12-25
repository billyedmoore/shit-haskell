{-# LANGUAGE PatternSynonyms, ViewPatterns, ScopedTypeVariables #-}
module Main where

pattern PairS :: a -> b -> (a, b)
pattern PairS a b = (a, b)

unconsView :: [a] -> Maybe (a, [a])
unconsView []       = Nothing
unconsView (x : xs) = Just (x, xs)

unsnocView :: [a] -> Maybe ([a], a)
unsnocView [] = Nothing
unsnocView xs = Just (init xs, last xs)

pattern Empty :: [a]
pattern Empty <- (unconsView -> Nothing)

pattern HeadTail :: a -> [a] -> [a]
pattern HeadTail x xs <- (unconsView -> Just (x, xs))

{-# COMPLETE Empty, HeadTail #-}

pattern Snoc :: [a] -> a -> [a]
pattern Snoc xs x <- (unsnocView -> Just (xs, x))
  where
    Snoc xs x = xs ++ [x]

{-# COMPLETE Empty, Snoc #-}

sumList :: [Int] -> Int
sumList Empty           = 0
sumList (HeadTail x xs) = x + sumList xs

revBySnoc :: [a] -> [a]
revBySnoc Empty        = []
revBySnoc (Snoc xs x)  = x : revBySnoc xs

swapPair :: (a, b) -> (b, a)
swapPair (PairS a b) = PairS b a

main :: IO ()
main = do
  print (swapPair (PairS (1 :: Int) "ok"))
  print (sumList [], sumList [1, 2, 3, 4, 5])
  let built = Snoc (Snoc (Snoc [] (10 :: Int)) 20) 30
  print built
  print (revBySnoc built)
  case built of
    Snoc prefix lst -> print (prefix, lst)
    Empty           -> putStrLn "empty"
