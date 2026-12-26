module Main (main) where

import qualified Control.Monad.ST.Lazy as STL
import qualified Control.Monad.ST.Strict as STS
import qualified Data.STRef.Lazy as STRL
import qualified Data.STRef.Strict as STRS
import System.Environment.Blank (getEnv, getEnvDefault, setEnv, unsetEnv)

-- Lazy ST can produce an infinite stream incrementally!
lazyCounter :: [Int]
lazyCounter = STL.runST $ do
  r <- STRL.newSTRef 0
  let loop = do
        n <- STRL.readSTRef r
        STRL.writeSTRef r (n + 1)
        rest <- loop
        pure (n * n : rest)
  loop

strictFib :: Int -> Int
strictFib n = STS.runST $ do
  a <- STRS.newSTRef 0
  b <- STRS.newSTRef 1
  let go 0 = STRS.readSTRef a
      go k = do
        x <- STRS.readSTRef a
        y <- STRS.readSTRef b
        STRS.writeSTRef a y
        STRS.modifySTRef' b (+ x)
        go (k - 1)
  go n

main :: IO ()
main = do
  print (take 10 lazyCounter)
  print (map strictFib [0..10])

  -- System.Environment.Blank
  let varName = "HSC_P5_TEST_ENV_VAR"
  unsetEnv varName
  v0 <- getEnv varName
  d0 <- getEnvDefault varName "fallback"
  setEnv varName "hello-blank" True
  v1 <- getEnv varName
  d1 <- getEnvDefault varName "fallback"
  setEnv varName "ignored" False
  v2 <- getEnv varName
  setEnv varName "" True
  v3 <- getEnv varName
  unsetEnv varName
  v4 <- getEnv varName
  print (v0, d0, v1, d1, v2, v3, v4)
