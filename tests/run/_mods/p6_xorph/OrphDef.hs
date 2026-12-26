module OrphDef (Tag(..), Score(..)) where
data Tag = Tag Int deriving Show
class Score a where score :: a -> Int
