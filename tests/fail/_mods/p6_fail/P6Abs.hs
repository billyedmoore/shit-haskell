module P6Abs (Secret, mkSecret) where
newtype Secret = Secret Int
mkSecret :: Int -> Secret
mkSecret = Secret
