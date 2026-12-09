-- A qualified type constructor used infix with backticks (vector's tests:
-- ``deriving via (FooLazy a `VU.As` (Int, a))``).
import qualified QBTypes as Q

swap :: a `Q.Pair` b -> b `Q.Pair` a
swap (Q.Pair a b) = Q.Pair b a

main :: IO ()
main = print (swap (Q.Pair (1 :: Int) "x"))
