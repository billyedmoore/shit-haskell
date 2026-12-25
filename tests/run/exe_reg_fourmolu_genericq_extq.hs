{-# LANGUAGE DeepSubsumption, DeriveDataTypeable, RankNTypes, ScopedTypeVariables, TypeApplications #-}
module Main where

import Data.Data (Data, Typeable, cast, gmapQ, toConstr)
import Data.Typeable (typeOf)

type GenericQ r = forall a. Data a => a -> r

extQ :: (Typeable a, Typeable b) => (a -> q) -> (b -> q) -> a -> q
extQ f ext a = maybe (f a) ext (cast a)

data GenericQ' u = GQ { unGQ :: GenericQ u }

gzipWithQ :: GenericQ (GenericQ r) -> GenericQ (GenericQ [r])
gzipWithQ f x y = zipWith (\g h -> h g) (gmapQ (\a -> GQ (f a)) x) (gmapQ (\b g -> unGQ g b) y)

data Ann = Ann Int deriving (Eq, Show, Data, Typeable)
data Node = Node Ann Int deriving (Eq, Show, Data, Typeable)

considerEqual :: forall a. Typeable a => a -> GenericQ Bool
considerEqual _ y = maybe False (const True) (cast y :: Maybe a)

diffTree :: Node -> Node -> Bool
diffTree = genericQuery
  where
    genericQuery :: GenericQ (GenericQ Bool)
    genericQuery x y
      | Just x' <- cast x, Just y' <- cast y = x' == (y' :: Int)
      | typeOf x == typeOf y, toConstr x == toConstr y =
          and $
            gzipWithQ
              ( genericQuery
                  `extQ` considerEqual @Ann
              )
              x
              y
      | otherwise = False

main :: IO ()
main = do
  print (diffTree (Node (Ann 1) 10) (Node (Ann 2) 10))
  print (diffTree (Node (Ann 1) 10) (Node (Ann 1) 20))
