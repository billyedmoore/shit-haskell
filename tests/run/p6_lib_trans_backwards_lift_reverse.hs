module Main where
import Control.Applicative (liftA2)
import Control.Applicative.Backwards
import Control.Applicative.Lift
import Data.Functor.Reverse
import Control.Monad.Trans.Writer.Strict

main :: IO ()
main = do
  let logW s x = tell [s] >> pure x
      fwd = runWriter ((,) <$> logW "first" (1 :: Int) <*> logW "second" (2 :: Int))
      bwd = runWriter (forwards ((,) <$> Backwards (logW "first" (1 :: Int)) <*> Backwards (logW "second" (2 :: Int))))
  print (fwd, bwd)
  let l1 = Pure (+ (1 :: Int)) <*> Other (Just 41)
      l2 = eitherToErrors (Left ["bad"]) :: Errors [String] Int
      l3 = liftA2 (+) (failure ["e1"]) (failure ["e2"]) :: Errors [String] Int
  print (unLift l1, runErrors l2, runErrors l3)
  print (foldr (:) [] (Reverse [1, 2, 3, 4 :: Int]))
