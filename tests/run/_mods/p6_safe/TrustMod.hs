{-# LANGUAGE Trustworthy #-}
module TrustMod (pureSum) where
import System.IO.Unsafe (unsafePerformIO)
import Data.IORef

pureSum :: [Int] -> Int
pureSum xs = unsafePerformIO $ do
  r <- newIORef 0
  mapM_ (\x -> modifyIORef' r (+ x)) xs
  readIORef r
