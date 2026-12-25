{-# LANGUAGE TypeFamilies, FlexibleContexts #-}
module Main where

-- Open data family with ADT and newtype instances
data family Store k v

data instance Store Int v = IntStore [(Int, v)] deriving (Eq, Show)
newtype instance Store Bool v = BoolStore (v, v) deriving (Eq, Show)

-- Class with associated data family
class KeyStore k where
  data Entry k :: * -> *
  mkEntry   :: k -> v -> Entry k v
  readEntry :: Entry k v -> (k, v)

instance KeyStore Int where
  data Entry Int v = IntEntry !Int v deriving (Eq, Show)
  mkEntry = IntEntry
  readEntry (IntEntry k v) = (k, v)

instance KeyStore String where
  newtype Entry String v = StrEntry (String, v) deriving (Eq, Show)
  mkEntry k v = StrEntry (k, v)
  readEntry (StrEntry kv) = kv

lookupIntStore :: Int -> Store Int v -> Maybe v
lookupIntStore k (IntStore xs) = lookup k xs

lookupBoolStore :: Bool -> Store Bool v -> v
lookupBoolStore False (BoolStore (f, _)) = f
lookupBoolStore True  (BoolStore (_, t)) = t

describeEntry :: (KeyStore k, Show k, Show v) => Entry k v -> String
describeEntry e =
  let (k, v) = readEntry e
  in show k ++ "=>" ++ show v

main :: IO ()
main = do
  let is = IntStore [(1, "one"), (2, "two")]
      bs = BoolStore ("no", "yes")
  print (lookupIntStore 2 is, lookupIntStore 9 is)
  print (lookupBoolStore False bs, lookupBoolStore True bs)
  let e1 = mkEntry (42 :: Int) True
      e2 = mkEntry "alpha" ([1, 2, 3] :: [Int])
  putStrLn (describeEntry e1)
  putStrLn (describeEntry e2)
