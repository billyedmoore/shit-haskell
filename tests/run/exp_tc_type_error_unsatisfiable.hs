{-# LANGUAGE DataKinds, FlexibleContexts, TypeApplications, TypeOperators, UndecidableInstances #-}
module Main where
import GHC.TypeError (Unsatisfiable, unsatisfiable)
import GHC.TypeLits (ErrorMessage(..), TypeError)

class SafeShow a where
  safeShow :: a -> String

instance SafeShow Int where
  safeShow = show

instance TypeError ('Text "Cannot SafeShow functions") => SafeShow (a -> b) where
  safeShow = error "unreachable"

absurdUse :: Unsatisfiable ('Text "impossible") => a -> b
absurdUse _ = unsatisfiable @('Text "impossible")

unusedAbsurd :: Unsatisfiable ('Text "impossible") => Int -> String
unusedAbsurd = absurdUse

main :: IO ()
main = do
  putStrLn (safeShow (42 :: Int))
  putStrLn "ok"
