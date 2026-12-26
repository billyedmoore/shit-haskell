module Cls (Describe(..)) where
class Describe a where
  describe :: a -> String
