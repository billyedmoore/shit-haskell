module HideMod (exportedFn, SecretBox, mkBox) where
exportedFn :: Int
exportedFn = 10
data SecretBox = SecretBox Int deriving Show
mkBox :: Int -> SecretBox
mkBox = SecretBox
