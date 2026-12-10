{-# LANGUAGE RankNTypes, GADTs #-}
-- A wanted under a local given (`Read (Maybe a)` from `has`) whose type is only known after
-- the implication is checked: `val`'s type comes from `tag :=> val`, checked later
-- (dependent-sum's `Read (DSum tag f)`).
data Tag a where
  TInt :: Tag Int
  TBool :: Tag Bool

has :: Tag a -> (Read (Maybe a) => r) -> r
has TInt r = r
has TBool r = r

withTag :: (forall a. Tag a -> b) -> String -> b
withTag k "i" = k TInt
withTag k _ = k TBool

data DS where
  (:=>) :: Tag a -> Maybe a -> DS

instance Show DS where
  show (TInt :=> v) = "int " ++ show v
  show (TBool :=> v) = "bool " ++ show v

readDS :: String -> String -> [(DS, String)]
readDS t s = withTag (\tag -> [ (tag :=> val, rest) | (val, rest) <- has tag (readsPrec 0 s) ]) t

-- Wanteds the given cannot solve still default and resolve as usual under it.
defaulted :: String -> String
defaulted = withTag (\tag -> has tag (show (read "41" + 1)))

listed :: String -> String
listed = withTag (\tag -> has tag (show (head (read "[1,2]") + 1)))

main :: IO ()
main = do
  print (readDS "i" "Just 3")
  print (readDS "b" "Nothing")
  print (readDS "b" "Just True")
  putStrLn (defaulted "i")
  putStrLn (listed "b")
