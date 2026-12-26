{-# LANGUAGE RebindableSyntax #-}
module Main where
import Prelude hiding (fromInteger)
import qualified Prelude as P

ifThenElse :: Int -> a -> a -> a
ifThenElse n t f = case n P.> P.fromEnum P.False of
  P.True  -> t
  P.False -> f

fromInteger :: P.Integer -> Int
fromInteger n = P.fromInteger n P.+ P.fromInteger n

main :: IO ()
main = do
  print (if (1 :: Int) then ("pos" :: String) else "nonpos")
  print (if (0 :: Int) then ("pos" :: String) else "nonpos")
  print (4 :: Int)
