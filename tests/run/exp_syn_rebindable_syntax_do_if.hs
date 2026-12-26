{-# LANGUAGE RebindableSyntax #-}
module Main where
import Prelude hiding (return, (>>=), (>>))
import qualified Prelude as P

ifThenElse :: Int -> a -> a -> a
ifThenElse 0 _ f = f
ifThenElse _ t _ = t

newtype Log a = Log { runLog :: ([String], a) }

return :: a -> Log a
return x = Log ([], x)

(>>=) :: Log a -> (a -> Log b) -> Log b
Log (w1, a) >>= k =
  let Log (w2, b) = k a
  in Log (w1 ++ w2, b)

(>>) :: Log a -> Log b -> Log b
m >> n = m >>= \_ -> n

tell :: String -> Log ()
tell s = Log ([s], ())

prog :: Int -> Log Int
prog n = do
  tell ("start:" ++ show n)
  let k = if n then n + 10 else 999
  tell ("val:" ++ show k)
  return (k * 2)

main :: IO ()
main = print (runLog (prog 0)) P.>> print (runLog (prog 5))
