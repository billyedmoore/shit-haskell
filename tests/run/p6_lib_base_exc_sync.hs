module Main where
import Control.Exception

main :: IO ()
main = do
  r1 <- try (evaluate (1 `div` (0 :: Int))) :: IO (Either ArithException Int)
  print r1
  r2 <- catches (throwIO (userError "oops") >> pure "no")
          [ Handler (\(_ :: ArithException) -> pure "arith")
          , Handler (\(e :: IOError) -> pure ("io:" ++ take 12 (show e)))
          ]
  putStrLn r2
  r3 <- tryJust (\e -> case e of DivideByZero -> Just "dbz"; _ -> Nothing)
          (evaluate (5 `quot` (0 :: Int)))
  print r3
  r4 <- handle (\(ErrorCall m) -> pure ("ec:" ++ take 5 m)) (evaluate (error "hello"))
  putStrLn r4
