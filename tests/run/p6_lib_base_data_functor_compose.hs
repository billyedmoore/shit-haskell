module Main where
import Control.Applicative
import Data.Foldable (toList)
import Data.Functor.Compose

main :: IO ()
main = do
  let c1 = Compose [Just 1, Nothing, Just 3 :: Maybe Int]
      c2 = Compose [Just 10, Just 20 :: Maybe Int]
  print (getCompose (fmap (* 2) c1))
  print (getCompose ((+) <$> c1 <*> c2))
  print (getCompose (pure (5 :: Int) :: Compose [] Maybe Int))
  print (getCompose (c1 <|> c2))
  print (toList c1, sum c1)
  print (traverse (\x -> if x > 0 then Right (x + 1) else Left "neg") c1)
  print (c1 == c1, compare c1 c2)
