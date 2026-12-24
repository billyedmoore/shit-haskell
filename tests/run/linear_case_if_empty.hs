{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE EmptyDataDecls #-}
module Main where

data Void

data Box a = Box a deriving Show

idL :: a %1 -> a
idL x = x

-- Consistent consumption across case branches.
caseLin :: Bool %1 -> a %1 -> (a, Bool)
caseLin b x = case b of
  True  -> (x, True)
  False -> (x, False)

-- Linear condition and linear branches in `if`.
ifLin :: Bool %1 -> a %1 -> a %1 -> (a, a)
ifLin b x y = if b then (x, y) else (y, x)

-- Linear \case.
fromEitherL :: Either a a %1 -> a
fromEitherL = \case
  Left x  -> x
  Right y -> y

-- Multi-clause linear function.
chooseL :: Bool %1 -> a %1 -> a %1 -> (a, a)
chooseL True  x y = (x, y)
chooseL False x y = (y, x)

-- EmptyCase produces Bottom usage, satisfying unused linear variables.
absurdL :: Void %1 -> a
absurdL v = case v of {}

withVoid :: a %1 -> Void %1 -> b
withVoid x v = case v of {}

withVoidLinearWrap :: a %1 -> Void %1 -> b
withVoidLinearWrap x v = idL (case v of {})

withVoidCaseVar :: a %1 -> Void %1 -> b
withVoidCaseVar x v = case x of
  y -> case v of {}

-- Guarded equations with unrestricted guard condition and linear body arg.
guardLin :: Int -> a %1 -> (Int, a)
guardLin n x
  | n > 0     = (n, x)
  | otherwise = (0, x)

main :: IO ()
main = do
  print (caseLin True (1 :: Int))
  print (caseLin False (2 :: Int))
  print (ifLin True (1 :: Int) 2)
  print (ifLin False (1 :: Int) 2)
  print (fromEitherL (Left (10 :: Int)))
  print (fromEitherL (Right (20 :: Int)))
  print (chooseL True 'a' 'b')
  print (chooseL False 'a' 'b')
  print (guardLin 5 (Box (3 :: Int)))
  print (guardLin (-1) (Box (4 :: Int)))
  -- Force the empty-case helpers to be typechecked and kept alive.
  let _ = (absurdL, withVoid, withVoidLinearWrap, withVoidCaseVar)
  putStrLn "ok"
