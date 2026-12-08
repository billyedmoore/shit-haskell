{-# LANGUAGE DataKinds, TypeOperators, TypeFamilies, UndecidableInstances #-}
-- A promotion tick may be separated from its operator by whitespace (co-log-core).
import GHC.TypeLits
import Data.Kind (Type)

type family Msg :: ErrorMessage where
  Msg = 'Text "first"
    ' :$$: 'Text "second"

data P (m :: ErrorMessage) = P

main :: IO ()
main = do
  let _ = P :: P Msg
  print [' ', 'x', '\'']
  putStrLn "ok"
