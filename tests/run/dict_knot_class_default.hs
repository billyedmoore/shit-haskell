-- A class default method keeps the instance dictionary live; the instance's own method recurses
-- at another instance type (C (b, b) inside C (a, b)), which must not be tied to the dictionary
-- being built. Found by review of the knot-tying pass; GHC prints False, then pair.
class C a where
  same :: a -> a -> Int -> Bool
  name :: a -> String
  name = label

{-# NOINLINE label #-}
label :: C a => a -> String
label x = if same x x 0 then "pair" else "bad"

instance (Eq a, Ord b) => C (a, b) where
  same (x1, _) (x2, _) 0 = x1 == x2
  same (_, y1) (_, y2) n = same (y1, y1) (y2, y2) (n - 1)

main :: IO ()
main = do
  print (same ((), 1 :: Int) ((), 2) 1)
  putStrLn (name ((), True))
