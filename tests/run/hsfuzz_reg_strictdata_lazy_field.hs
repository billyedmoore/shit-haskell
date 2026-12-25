{-# LANGUAGE StrictData #-}
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)

data Pair = Pair !Int ~Int

data Rec = Rec
  { rStrict :: !Int
  , rLazy   :: ~Int
  }

{-# NOINLINE mkPair #-}
mkPair :: Int -> Int -> Pair
mkPair = Pair

{-# NOINLINE mkRec #-}
mkRec :: Int -> Int -> Rec
mkRec = Rec

firstPair :: Pair -> Int
firstPair (Pair a _) = a

secondPair :: Pair -> Int
secondPair (Pair _ b) = b

catchErr :: a -> IO String
catchErr x = do
  r <- try (evaluate x)
  pure $ case r of
    Left (ErrorCall msg) -> "ERR:" ++ msg
    Right _              -> "OK"

main :: IO ()
main = do
  let pLazy = mkPair 10 (error "lazy-pair")
  print (firstPair pLazy)
  catchErr (secondPair pLazy) >>= putStrLn
  catchErr (mkPair (error "strict-pair") 20) >>= putStrLn

  let rLazyOk = mkRec 42 (error "lazy-rec")
  print (rStrict rLazyOk)
  catchErr (rLazy rLazyOk) >>= putStrLn
  catchErr (mkRec (error "strict-rec") 99) >>= putStrLn
