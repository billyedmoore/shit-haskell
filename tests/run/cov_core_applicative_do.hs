{-# LANGUAGE ApplicativeDo #-}
module Main where

data Acc a = Acc [String] a deriving (Eq, Show)

instance Functor Acc where
  fmap f (Acc log1 x) = Acc log1 (f x)

instance Applicative Acc where
  pure x = Acc [] x
  Acc l1 f <*> Acc l2 x = Acc (l1 ++ l2) (f x)

step :: String -> a -> Acc a
step tag v = Acc [tag] v

pureAppDo :: Acc (Int, String, Bool)
pureAppDo = do
  a <- step "first" (10 :: Int)
  b <- step "second" "hi"
  d <- step "third" True
  pure (a + 1, b ++ "!", a > 5 && d)

mixedMonad :: Maybe Int
mixedMonad = do
  x <- Just 3
  y <- Just 4
  let s = x + y
  z <- if s > 5 then Just (s * 10) else Nothing
  pure (z + x)

main :: IO ()
main = do
  print pureAppDo
  print mixedMonad
