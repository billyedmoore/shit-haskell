module BaseD (Shared(..), bump) where
data Shared = Shared Int deriving (Show, Eq)
bump :: Shared -> Shared
bump (Shared n) = Shared (n + 1)
