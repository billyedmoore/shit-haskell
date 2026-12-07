-- Regression test for typechecker meta-level promotion under the monomorphism
-- restriction (minimized from text-2.1.2's Data.Text.Internal.Builder.RealFloat.Functions.roundTo).
-- `base` and `b2` are monomorphic at the outer level; the restricted inner
-- `where` bindings `(c, ds)` and `i'` inside `f` must not promote the shared
-- meta variable upward into `f`'s level and allow `f` to generalize it.
roundTo :: Int -> [Int] -> (Int, [Int])
roundTo d is =
  case f d True is of
    x@(0, _) -> x
    (1, xs)  -> (1, 1 : xs)
    _        -> error "roundTo: bad Value"
 where
  b2 = base `quot` 2
  f n _ []     = (0, replicate n 0)
  f 0 e (x:xs) | x == b2 && e && all (== 0) xs = (0, [])
               | otherwise = (if x >= b2 then 1 else 0, [])
  f n _ (i:xs)
     | i' == base = (1, 0 : ds)
     | otherwise  = (0, i' : ds)
      where
       (c, ds) = f (n - 1) (even i) xs
       i'      = c + i
  base = 10

main :: IO ()
main = do
  print (roundTo 2 [1, 0, 6])
  print (roundTo 6 [4, 8, 7, 4, 5, 1, 5, 6, 0, 2])
  print (roundTo 2 [9, 9, 5])
  print (roundTo 2 [1, 2, 5, 0, 0])
  print (roundTo 2 [1, 3, 5, 0, 0])
