{-# LANGUAGE ExistentialQuantification, GADTs, TypeOperators #-}
module Main where
import Data.Type.Equality ((:~:)(..), gcastWith, sym, trans)

data ShowBox = forall a. Show a => ShowBox a

showAll :: [ShowBox] -> [String]
showAll = map (\(ShowBox x) -> show x)

data TyRep a where
  TInt  :: TyRep Int
  TBool :: TyRep Bool
  TPair :: TyRep a -> TyRep b -> TyRep (a, b)

eqTy :: TyRep a -> TyRep b -> Maybe (a :~: b)
eqTy TInt TInt = Just Refl
eqTy TBool TBool = Just Refl
eqTy (TPair a1 b1) (TPair a2 b2) = do
  Refl <- eqTy a1 a2
  Refl <- eqTy b1 b2
  Just Refl
eqTy _ _ = Nothing

castWithRep :: TyRep a -> TyRep b -> a -> Maybe b
castWithRep ta tb x = fmap (\pf -> gcastWith pf x) (eqTy ta tb)

main :: IO ()
main = do
  print (showAll [ShowBox (42 :: Int), ShowBox True, ShowBox "hi"])
  let t1 = TPair TInt TBool
      t2 = TPair TInt TBool
      t3 = TPair TBool TInt
  print (castWithRep t1 t2 (7, True))
  print (castWithRep t1 t3 (7, True))
  case (eqTy t1 t2, eqTy t2 t1) of
    (Just p1, Just p2) ->
      let p3 = trans p1 (sym p1)
      in print (gcastWith (trans p3 p2) (99 :: Int, False))
    _ -> putStrLn "unexpected"
