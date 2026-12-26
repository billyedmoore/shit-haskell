module Base (Color(..), Secret(Pub), (@@), helper, shadowed) where

infixr 6 @@

data Color = Red | Green | Blue deriving (Eq, Show)
data Secret = Pub Int | Priv Int deriving (Eq, Show)

(@@) :: Int -> Int -> Int
a @@ b = a * 100 + b

helper :: Secret -> Int
helper (Pub n) = n
helper (Priv n) = -n

shadowed :: String
shadowed = "from-Base"
