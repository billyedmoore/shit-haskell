module Main where
import Control.Exception (IOException, catch)

maybeFail :: Maybe (Either Int Int) -> Maybe Int
maybeFail mx = do
  Right y <- mx
  pure (y + 1)

listFail :: [Maybe Int] -> [Int]
listFail xs = do
  Just x <- xs
  pure (x * 2)

ioFail :: IO String
ioFail =
  (do
    Just x <- pure (Nothing :: Maybe Int)
    pure (show x)
  ) `catch` (\(_ :: IOException) -> pure "io-fail-caught")

main :: IO ()
main = do
  print (maybeFail (Just (Right 5)), maybeFail (Just (Left 9)), maybeFail Nothing)
  print (listFail [Just 1, Nothing, Just 4, Nothing, Just 9])
  putStrLn =<< ioFail
