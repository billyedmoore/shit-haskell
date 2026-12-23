module Main where

lamIncomplete :: Maybe Int -> Int
lamIncomplete = \(Just x) -> x

letIncomplete :: Maybe Int -> Int
letIncomplete m = let Just x = m in x

doLetIncomplete :: Maybe Int -> IO Int
doLetIncomplete m = do
  let Just x = m
  pure x

lazyIncomplete :: Maybe Int -> Int
lazyIncomplete ~(Just x) = x

-- MonadFail and list comprehension filtering must NOT emit -Wincomplete-uni-patterns
doBindOk :: Maybe Int -> Maybe Int
doBindOk m = do
  Just x <- pure m
  pure x

compOk :: [Maybe Int] -> [Int]
compOk xs = [x | Just x <- xs]

main :: IO ()
main = do
  print (lamIncomplete (Just 1), letIncomplete (Just 2), lazyIncomplete (Just 3))
  doLetIncomplete (Just 4) >>= print
  print (doBindOk (Just 5), compOk [Nothing, Just 6])
