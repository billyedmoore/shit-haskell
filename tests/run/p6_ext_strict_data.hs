{-# LANGUAGE StrictData #-}
module Main where
import Control.Exception (SomeException, evaluate, try)

data Box = Box Int ~Int

main :: IO ()
main = do
  r1 <- try (evaluate (Box (error "strict-f1") 1)) :: IO (Either SomeException Box)
  r2 <- try (evaluate (let Box a _ = Box 42 (error "lazy-f2") in a)) :: IO (Either SomeException Int)
  print (either (const "EXN") (const "OK") r1, either (const "EXN") show r2)
