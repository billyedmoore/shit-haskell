{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)

newtype NT = NT Int
data DT = DT Int
data DTS = DTS !Int

matchNT :: NT -> Int
matchNT (NT _) = 1

matchDT :: DT -> Int
matchDT (DT _) = 1

catchErr :: forall a. a -> IO String
catchErr x = do
  r <- try (evaluate x) :: IO (Either ErrorCall a)
  pure (either (const "BOTTOM") (const "OK") r)

main :: IO ()
main = do
  print (matchNT (error "nt-undef"))
  catchErr (matchDT (error "dt-undef")) >>= putStrLn
  catchErr (NT (error "nt-arg") `seq` (1 :: Int)) >>= putStrLn
  catchErr (DT (error "dt-arg") `seq` (1 :: Int)) >>= putStrLn
  catchErr (DTS (error "dts-arg") `seq` (1 :: Int)) >>= putStrLn
  catchErr ((\_ -> error "inside-lam" :: Int) `seq` (1 :: Int)) >>= putStrLn
  catchErr ((error "raw-fn" :: Int -> Int) `seq` (1 :: Int)) >>= putStrLn
