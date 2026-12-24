module Main where

-- Bare capitalized `hiding (Left, Right)` hides the data constructors without hiding Either
import Prelude hiding (Left, Right)
import qualified Prelude as P

data Dir = Left | Right deriving (Eq, Show)

turn :: Dir -> Dir
turn Left = Right
turn Right = Left

main :: IO ()
main = do
  print (turn Left)
  print (turn Right)
  let e :: Either Int String
      e = P.Left 42
  print (case e of P.Left n -> n; P.Right _ -> 0)
