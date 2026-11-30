-- An instance whose method recurses at the swapped instance (C (b, a) inside C (a, b)), with
-- both parameters of its own class: the inner call needs the swapped dictionary, not this one.
class C a where
  describe :: a -> Int -> String

instance C Int where
  describe n _ = "int " ++ show n

instance C Bool where
  describe b _ = "bool " ++ show b

instance (C a, C b) => C (a, b) where
  describe (x, y) 0 = describe x 0 ++ " & " ++ describe y 0
  describe (x, y) n = "swap(" ++ describe (y, x) (n - 1) ++ ")"

main :: IO ()
main = do
  putStrLn (describe (1 :: Int, True) 0)
  putStrLn (describe (1 :: Int, True) 1)
  putStrLn (describe (False, 2 :: Int) 3)
