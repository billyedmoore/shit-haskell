{-# LANGUAGE DeriveAnyClass, DeriveGeneric, DerivingStrategies #-}
-- validation-selective's `deriving anyclass (NFData, NFData1)`: liftRnf's default needs `NFData e`.
import Control.DeepSeq
import GHC.Generics
data V e a = F e | S a
  deriving stock (Show, Generic, Generic1)
  deriving anyclass (NFData, NFData1)
main = do
  print (rnf (S 'x' :: V Int Char))
  print (rnf1 (F 3 :: V Int Char))
