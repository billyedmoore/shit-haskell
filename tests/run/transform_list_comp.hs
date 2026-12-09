-- TransformListComp (dns: `then group by top8 using groupWith`).
{-# LANGUAGE TransformListComp #-}
import GHC.Exts (groupWith, sortWith, the)
import Data.List (sortOn)

emps :: [(String, String, Int)]
emps = [("alice", "dev", 100), ("bob", "ops", 80), ("carol", "dev", 120), ("dan", "ops", 70), ("eve", "hr", 90)]

main :: IO ()
main = do
  print [ (the dept, sum salary, length name)
        | (name, dept, salary) <- emps
        , then group by dept using groupWith ]
  print [ (name, salary) | (name, _, salary) <- emps, then sortWith by salary ]
  print [ x | x <- [1 .. 10 :: Int], then take 3 ]
  print [ (x, y) | x <- [1 .. 4 :: Int], let y = x * x, then reverse, then take 2 ]
  print [ (x, length ys) | x <- "abcabca", let ys = [x], then group using (\l -> [l, take 1 l]) ]
  print [ (the k, vs) | (k, v) <- zip (cycle [1, 2, 3 :: Int]) "hello world"
        , let vs = v, then group by k using groupWith, then sortOn by negate (the k) ]
  print [ length t | t <- [1 .. 5 :: Int], even t || odd t, then group using (\l -> [l, l]) ]
