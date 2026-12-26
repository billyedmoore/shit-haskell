module Main where
import Cls
import Types
import OrphanInst ()

main :: IO ()
main = do
  putStrLn (describe (Wrap (21 :: Int)))
  putStrLn (describe (Wrap True))
  putStrLn (describe (Wrap "hi"))
