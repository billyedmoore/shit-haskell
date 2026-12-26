module Main where
import Control.Exception

main :: IO ()
main = do
  let thunk = throw DivideByZero :: Int
  -- Lazy binding doesn't throw until evaluated:
  putStrLn "before-eval"
  r1 <- try (evaluate thunk) :: IO (Either ArithException Int)
  print r1
  let mapped = mapException (\(_ :: ArithException) -> Overflow) thunk
  r2 <- try (evaluate mapped) :: IO (Either ArithException Int)
  print r2
  r3 <- try (evaluate (assert True (7 :: Int))) :: IO (Either SomeException Int)
  print r3
