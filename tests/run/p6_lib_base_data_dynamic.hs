module Main where
import Data.Dynamic

main :: IO ()
main = do
  let dInt = toDyn (42 :: Int)
      dStr = toDyn ("hello" :: String)
      dFn  = toDyn ((+ (10 :: Int)) :: Int -> Int)
  print (fromDynamic dInt :: Maybe Int)
  print (fromDynamic dInt :: Maybe Bool)
  print (fromDyn dStr "fallback" :: String)
  print (fromDyn dInt "fallback" :: String)
  print (fmap (\d -> fromDynamic d :: Maybe Int) (dynApply dFn dInt))
  print (fmap (\d -> fromDynamic d :: Maybe Int) (dynApply dFn dStr))
  print (show (dynTypeRep dInt), show (dynTypeRep dStr))
