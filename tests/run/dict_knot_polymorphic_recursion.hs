-- An instance method recursing at another instance of its own class (C (b, b) inside
-- C (a, b), its Eq taken from the Ord b): that call needs its own dictionary, not this one.
class C a where
  same :: a -> a -> Int -> Bool
  name :: a -> String

instance (Eq a, Ord b) => C (a, b) where
  same (x1, _) (x2, _) 0 = x1 == x2
  same (_, y1) (_, y2) n = same (y1, y1) (y2, y2) (n - 1)
  name _ = "pair"

main :: IO ()
main = do
  print (same ((), 1 :: Int) ((), 2) 1)
  print (same ((), 'a') ((), 'a') 1)
  putStrLn (name ((), True))
