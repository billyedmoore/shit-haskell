{-# LANGUAGE DeriveGeneric, TypeOperators, FlexibleContexts #-}
module Main where
import GHC.Generics

data User = User { userId :: Int, userName :: String } deriving (Show, Generic)

class GFields f where
  gfields :: f p -> [String]

instance GFields U1 where gfields _ = []
instance GFields (K1 i c) where gfields _ = []
instance (Selector s) => GFields (M1 S s f) where
  gfields m = [selName m]
instance GFields f => GFields (M1 D d f) where gfields (M1 x) = gfields x
instance GFields f => GFields (M1 C c f) where gfields (M1 x) = gfields x
instance (GFields a, GFields b) => GFields (a :*: b) where
  gfields (a :*: b) = gfields a ++ gfields b

getDatatypeInfo :: (Generic a, Rep a ~ M1 D d f, Datatype d) => a -> (String, String, Bool)
getDatatypeInfo x = let m = from x in (datatypeName m, moduleName m, isNewtype m)

getConInfo :: (Generic a, Rep a ~ M1 D d (M1 C c f), Constructor c) => a -> (String, Bool)
getConInfo x = let M1 c = from x in (conName c, conIsRecord c)

main :: IO ()
main = do
  let u = User 1 "alice"
  print (getDatatypeInfo u)
  print (getConInfo u)
  print (gfields (from u))
