{-# LANGUAGE GADTs, StrictData #-}
module Main where
import Control.Exception (SomeException, catch, evaluate)

data Box a where
  StrictBox :: a -> Box a
  LazyBox   :: ~a -> Box a
  MixedBox  :: a -> ~b -> Box (a, b)

expectBoom :: a -> IO String
expectBoom x = (evaluate x >> pure "ok") `catch` (\(_ :: SomeException) -> pure "boom")

main :: IO ()
main = do
  let boom = error "strict-field" :: Int
  print =<< expectBoom (StrictBox boom)
  let LazyBox _ = LazyBox boom
  putStrLn "lazy-ok"
  print =<< expectBoom (MixedBox boom (1 :: Int))
  let MixedBox a _ = MixedBox (42 :: Int) boom
  print a
