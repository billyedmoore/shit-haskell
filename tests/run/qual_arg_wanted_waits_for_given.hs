{-# LANGUAGE GADTs, RankNTypes, ScopedTypeVariables, TypeApplications, FlexibleContexts, UndecidableSuperClasses #-}
-- A wanted whose type is fixed only after the constrained argument is checked waits for the
-- given (dependent-sum's `Read (DSum tag f)`: `has' @Read @f tag (readsPrec 1 rest')`,
-- `val`'s type fixed by `tag :=> val` later).

data Tag a where
  TI :: Tag Int
  TB :: Tag Bool

class (Read (f Int), Read (f Bool), Show (f Int), Show (f Bool)) => All f
instance All Maybe

withRead :: forall f a r. All f => Tag a -> (Read (f a) => r) -> r
withRead TI r = r
withRead TB r = r

withShow :: forall f a r. All f => Tag a -> (Show (f a) => r) -> r
withShow TI r = r
withShow TB r = r

data DSum f = forall a. Tag a :=> f a
data Some t = forall a. Some (t a)

withSome :: Some t -> (forall a. t a -> b) -> b
withSome (Some t) k = k t

readTagged :: forall f. All f => Some Tag -> String -> [DSum f]
readTagged st s = withSome st $ \tag ->
  [ tag :=> val | (val, _) <- withRead @f tag (readsPrec 1 s) ]

showD :: forall f. All f => DSum f -> String
showD (tag :=> v) = withShow @f tag (show v)

-- A wanted that only might be given waits, but is still defaulted or generalised as before.
withNum :: (forall a. Num a => a -> a) -> Int
withNum f = f 1

withShow2 :: Show e => (Show e => r) -> e -> r
withShow2 r _ = r

defaulted :: String
defaulted = withShow2 (show (2 ^ 10)) (3 :: Int)

generalised y = withShow2 (show y) (3 :: Int)

main :: IO ()
main = do
  print (withNum (\x -> x + fromIntegral (length [1, 2])))
  putStrLn defaulted
  putStrLn (generalised 'c' ++ generalised True)
  mapM_ (putStrLn . showD) (readTagged @Maybe (Some TI) " (Just 3)")
  mapM_ (putStrLn . showD) (readTagged @Maybe (Some TB) "Nothing")
