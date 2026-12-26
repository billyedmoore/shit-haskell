module Main where
import ModA hiding (shared)
import qualified ModA as A
import qualified ModB as B
import ModB (gamma, shared)

main :: IO ()
main = print (alpha, beta, gamma, shared, A.shared, B.alpha)
