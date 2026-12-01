-- Rank-2 and class-constrained RULES (`and/build`, `or/build`, `any/build`, `all/build`,
-- `elem/build`, `notElem/build`, `lookup/build`, `head/build`, `augment/build`, `^2/Int`):
-- results, short-circuiting on infinite lists, and laziness match GHC.
main :: IO ()
main = do
  print (and [x < 5 | x <- [1 :: Int ..]], and [x < 100 | x <- [1 .. 50 :: Int]])
  print (or [x == 7 | x <- [1 :: Int ..]], or [x < 0 | x <- [1 .. 50 :: Int]])
  print (any (> 10) [1 :: Int ..], all (< 10) [1 :: Int ..])
  print (elem (7 :: Int) [1 ..], elem (99 :: Int) [1 .. 50])
  print (notElem (7 :: Int) [1 ..], notElem (99 :: Int) [1 .. 50])
  print (lookup (4 :: Int) [(x, x * 10) | x <- [1 ..]], lookup (99 :: Int) [(x, x) | x <- [1 .. 20]])
  print (head [x * 3 | x <- [2 :: Int ..]], head ([10, 20 :: Int] ++ undefined))
  print (sum ([1 .. 10 :: Int] ++ [11 .. 20]))
  print (map (\x -> (x ^ (2 :: Int), x ^ (3 :: Int), x ^ (4 :: Int), x ^ (5 :: Int))) [-2 .. 3 :: Int])
