module Main where
import Data.Void

fromRightOnly :: Either Void a -> a
fromRightOnly (Left v)  = absurd v
fromRightOnly (Right x) = x

main :: IO ()
main = do
  let xs = [] :: [Void]
      ys = vacuous xs :: [Int]
  print ys
  print (fromRightOnly (Right (42 :: Int)))
  print ((Nothing :: Maybe Void) == Nothing, compare (Nothing :: Maybe Void) Nothing)
  print (show (Right "ok" :: Either Void String))
