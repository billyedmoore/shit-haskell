module Main where
import Control.Exception (SomeException, evaluate, try)

data LazyPair = LP Int Int

mk :: Int -> LazyPair
mk 0 = LP 1 (error "second-bottom")
mk n = case mk (n - 1) of
  LP a b -> LP (a + 1) b

main :: IO ()
main = do
  let LP a b = mk 5
  print a
  r <- try (evaluate b) :: IO (Either SomeException Int)
  putStrLn (either (const "EXN") show r)
