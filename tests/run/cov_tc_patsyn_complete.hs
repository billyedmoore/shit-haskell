{-# LANGUAGE PatternSynonyms, GADTs, ViewPatterns, ScopedTypeVariables #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
module Main where

-- COMPLETE pragma on custom pattern synonyms covering Int sign
data Sign = Neg | Zero | Pos deriving Show

signOf :: Int -> Sign
signOf n
  | n < 0     = Neg
  | n == 0    = Zero
  | otherwise = Pos

pattern SNeg, SZero, SPos :: Int
pattern SNeg  <- (signOf -> Neg)
pattern SZero <- (signOf -> Zero)
pattern SPos  <- (signOf -> Pos)
{-# COMPLETE SNeg, SZero, SPos #-}

describeSign :: Int -> String
describeSign SNeg  = "neg"
describeSign SZero = "zero"
describeSign SPos  = "pos"

-- Provided vs required constraints in PatternSynonyms
data AnyShow where
  AnyShow :: Show a => a -> AnyShow

pattern ShowBox :: () => Show a => a -> AnyShow
pattern ShowBox x = AnyShow x
{-# COMPLETE ShowBox #-}

renderBox :: AnyShow -> String
renderBox (ShowBox x) = "box:" ++ show x

-- Infix bidirectional pattern synonym
pattern (:<|) :: a -> [a] -> [a]
pattern x :<| xs = x : xs
infixr 5 :<|

main :: IO ()
main = do
  print (map describeSign [-5, 0, 7])
  print (map renderBox [ShowBox (1 :: Int), ShowBox True, ShowBox "ok"])
  let xs = 1 :<| 2 :<| 3 :<| ([] :: [Int])
  case xs of
    a :<| b :<| rest -> print (a, b, rest)
    _ -> putStrLn "short"
