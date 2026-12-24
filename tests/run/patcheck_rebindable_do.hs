{-# LANGUAGE RebindableSyntax #-}
module Main where

import Prelude (IO, Int, Maybe(..), Monad(..), MonadFail(..), fromInteger, print, (+))

extract :: Maybe (Maybe Int) -> Maybe Int
extract m = do
  Just x <- m
  return (x + 1)

main :: IO ()
main = do
  print (extract (Just (Just 41)))
  print (extract (Just Nothing))
  print (extract Nothing)
