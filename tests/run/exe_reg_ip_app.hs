{-# LANGUAGE ImplicitParams #-}
module Main where

emit :: (?emit :: Int -> IO ()) => Int -> IO ()
emit msg = ?emit msg

applyTwo :: (?op :: Int -> Int -> Int) => Int -> Int -> Int
applyTwo a b = ?op a b

main :: IO ()
main = do
  let ?emit = \x -> putStrLn ("emitted:" ++ show x)
  emit 42
  let ?op = (+)
  print (applyTwo 19 23)
  print (?op 10 32)
