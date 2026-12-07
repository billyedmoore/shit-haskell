{-# LANGUAGE RebindableSyntax, NPlusKPatterns #-}
module Main where

import Prelude (IO, Integer, Bool(..), Maybe(..), String, print, putStrLn, (>=), (==), (++), ($))
import qualified Prelude as P

-- Indexed / non-Monad (>>=) and (>>) for RebindableSyntax do-blocks:
newtype Box i o a = Box { runBox :: (i, o, a) }

(>>=) :: Box i m a -> (a -> Box m o b) -> Box i o b
Box (i, _, a) >>= k = let Box (_, o, b) = k a in Box (i, o, b)

(>>) :: Box i m a -> Box m o b -> Box i o b
ma >> mb = ma >>= \_ -> mb

step :: i -> o -> a -> Box i o a
step i o a = Box (i, o, a)

fail :: String -> Box i o a
fail s = P.error s

testDo :: Box String Integer Integer
testDo = do
  x <- step "start" () 10
  Just y <- step () () (Just (x P.+ 5))
  step () () ()
  step () 99 (y P.* 2)

-- Rebindable NPlusKPatterns (fromInteger doubles integer literals):
fromInteger :: Integer -> Integer
fromInteger n = n P.+ n

(-) :: Integer -> Integer -> Integer
x - y = x P.- y

npk :: Integer -> Integer
npk (n + 5) = n
npk x = P.negate x

main :: IO ()
main = do
  print (runBox testDo)
  print (npk 25)
  print (npk 5)
  putStrLn "ok"
  where
    (>>) = (P.>>)
