module Main where
import Control.Exception (SomeException, catch, evaluate)
import StrictMod

expectBoom :: a -> IO String
expectBoom x = (evaluate x >> pure "ok") `catch` (\(_ :: SomeException) -> pure "boom")

main :: IO ()
main = do
  putStrLn =<< expectBoom (strictLet 1)
  print (lazyOptOut 1)
  putStrLn =<< expectBoom (strictLam (error "arg") 5)
  print (lazyLam (error "arg") 5)
