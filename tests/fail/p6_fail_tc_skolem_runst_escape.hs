module Main where
import Control.Monad.ST
import Data.STRef
bad = runST (newSTRef (1 :: Int))
main :: IO ()
main = pure ()
