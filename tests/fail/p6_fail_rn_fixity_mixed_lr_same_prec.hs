module Main where
infixl 6 <+>
infixr 6 <->
(<+>), (<->) :: Int -> Int -> Int
x <+> y = x + y
x <-> y = x - y
main :: IO ()
main = print (1 <+> 2 <-> 3)
