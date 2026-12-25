{-# LANGUAGE TypeAbstractions, ScopedTypeVariables, TypeApplications, RankNTypes #-}
module Main where

import Data.Proxy (Proxy (..))

showAs :: forall a. Show a => a -> String
showAs @t x = show (x :: t)

pairShow :: forall a b. (Show a, Show b) => a -> b -> (String, String)
pairShow @a @b x y = (show (x :: a), show (y :: b))

sndTyped :: forall a b. Show b => a -> b -> String
sndTyped @_ @b _ y = show (y :: b)

applyProxy :: forall a b. (Show a, Show b) => (Proxy a -> b) -> a -> (String, String)
applyProxy @a @b f x = (show (x :: a), show (f (Proxy @a) :: b))

main :: IO ()
main = do
  putStrLn (showAs @Int 42)
  putStrLn (showAs @Bool True)
  putStrLn (showAs ("inferred" :: String))
  print (pairShow @Int @String 7 "seven")
  print (pairShow (True, 1 :: Int) [10, 20 :: Int])
  putStrLn (sndTyped @Int @Char 99 'z')
  putStrLn (sndTyped @String @[Int] "ignored" [1, 2, 3])
  print (applyProxy @Int @Bool (const False) 123)
