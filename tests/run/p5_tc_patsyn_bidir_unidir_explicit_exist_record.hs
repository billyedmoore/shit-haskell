{-# LANGUAGE PatternSynonyms, ViewPatterns, ExistentialQuantification, RecordWildCards #-}
module Main where

-- Unidirectional pattern synonym with view pattern
pattern Even :: Int -> Int
pattern Even half <- ((\n -> if even n then Just (n `div` 2) else Nothing) -> Just half)

-- Implicitly bidirectional
pattern Single :: a -> [a]
pattern Single x = [x]

-- Explicitly bidirectional
pattern HeadTail :: a -> [a] -> [a]
pattern HeadTail h t <- (h:t)
  where HeadTail h t = h : t

-- Record pattern synonym
pattern RPair :: a -> b -> (a, b)
pattern RPair { rLeft, rRight } = (rLeft, rRight)

-- Existential pattern synonym
data ShowBox = forall a. Show a => MkShowBox a

pattern Showable :: () => Show a => a -> ShowBox
pattern Showable x = MkShowBox x

describe :: Int -> String
describe (Even h) = "even:" ++ show h
describe n        = "odd:" ++ show n

showPair :: (Int, String) -> String
showPair RPair{..} = show rLeft ++ "=" ++ rRight

main :: IO ()
main = do
  putStrLn (describe 14)
  putStrLn (describe 15)
  let s = Single (42 :: Int)
      ht = HeadTail 1 [2, 3 :: Int]
      rp = RPair { rLeft = 9, rRight = "nine" }
      sb = Showable (True, 'x')
  print (s, ht, rLeft rp, rRight rp)
  putStrLn (showPair rp)
  case sb of
    Showable v -> putStrLn (show v)
