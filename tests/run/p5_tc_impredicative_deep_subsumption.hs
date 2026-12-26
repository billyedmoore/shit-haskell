{-# LANGUAGE ImpredicativeTypes, DeepSubsumption, RankNTypes #-}
module Main where

applyAll :: [forall a. a -> a] -> (Int, String)
applyAll []     = (10, "ok")
applyAll (f:fs) = let (n, s) = applyAll fs in (f n, f s)

-- Under DeepSubsumption, (Int -> (forall a. a -> a)) is a subtype of (forall a. Int -> a -> a)
deepSub :: (Int -> (forall a. a -> a)) -> (forall a. Int -> a -> a)
deepSub f = f

mkConstId :: Int -> (forall a. a -> a)
mkConstId _ x = x

main :: IO ()
main = do
  let fs :: [forall a. a -> a]
      fs = [id, \x -> x]
      m :: Maybe (forall a. a -> a)
      m = Just id
      g = deepSub mkConstId
  print (applyAll fs)
  print (case m of Just f -> (f (42 :: Int), f True); Nothing -> (0, False))
  print (g 1 (7 :: Int), g 2 "hi")
