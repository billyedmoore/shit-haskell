module AbsNT (Secret, mkSecret, unSecret, OpenNT(..)) where
newtype Secret = Secret Int deriving (Show, Eq)
mkSecret :: Int -> Secret
mkSecret = Secret
unSecret :: Secret -> Int
unSecret (Secret n) = n

newtype OpenNT = OpenNT Int deriving (Show, Eq)
