{-# LANGUAGE RequiredTypeArguments #-}
module Main where
import Data.Proxy (Proxy(..))
import Data.Typeable (Typeable, typeRep)

-- Passing a term-level value where a visible type argument (`forall a ->`) is required must fail.
showTy :: forall a -> Typeable a => String
showTy t = show (typeRep (Proxy :: Proxy t))

main :: IO ()
main = do
  let x = (42 :: Int)
  putStrLn (showTy x)
