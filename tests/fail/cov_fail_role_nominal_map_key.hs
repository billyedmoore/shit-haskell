module Main where
import Data.Coerce (coerce)
import qualified Data.Map as M
newtype Age = Age Int deriving (Eq, Ord, Show)
bad :: M.Map Int String -> M.Map Age String
bad = coerce
main :: IO ()
main = pure ()
