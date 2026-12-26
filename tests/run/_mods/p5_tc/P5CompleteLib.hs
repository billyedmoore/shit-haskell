{-# LANGUAGE PatternSynonyms, ViewPatterns #-}
module P5CompleteLib
  ( Stack
  , emptyStack
  , pushStack
  , pattern EmptyS
  , pattern TopS
  ) where

newtype Stack a = Stack [a] deriving Show

emptyStack :: Stack a
emptyStack = Stack []

pushStack :: a -> Stack a -> Stack a
pushStack x (Stack xs) = Stack (x : xs)

viewStack :: Stack a -> Maybe (a, Stack a)
viewStack (Stack [])     = Nothing
viewStack (Stack (x:xs)) = Just (x, Stack xs)

pattern EmptyS :: Stack a
pattern EmptyS <- (viewStack -> Nothing)

pattern TopS :: a -> Stack a -> Stack a
pattern TopS x rest <- (viewStack -> Just (x, rest))

{-# COMPLETE EmptyS, TopS #-}
