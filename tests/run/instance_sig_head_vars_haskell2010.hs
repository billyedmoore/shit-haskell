{-# LANGUAGE InstanceSigs #-}
-- The instance head's variables scope over an instance signature even without
-- ScopedTypeVariables (tasty-discover: Haskell2010 with InstanceSigs).
class Tasty a where
  tasty :: Int -> a -> IO String
instance Tasty Bool where
  tasty n b = pure (show n ++ show b)
data Flavored a = Flavored { flavoring :: String -> String, unFlavored :: a }
instance Tasty a => Tasty (Flavored a) where
  tasty :: Int -> Flavored a -> IO String
  tasty info (Flavored f a) = do
    t <- tasty info a
    pure $ f t
main = tasty 3 (Flavored reverse True) >>= putStrLn
