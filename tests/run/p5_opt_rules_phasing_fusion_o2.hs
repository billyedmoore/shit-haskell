{-# LANGUAGE RankNTypes #-}
module Main where

{-# INLINE [1] myBuild #-}
myBuild :: (forall b. (a -> b -> b) -> b -> b) -> [a]
myBuild g = g (:) []

{-# INLINE [0] myFoldr #-}
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f z = go
  where
    go []     = z
    go (x:xs) = f x (go xs)

{-# NOINLINE [1] myMap #-}
myMap :: (a -> b) -> [a] -> [b]
myMap _ []     = []
myMap f (x:xs) = f x : myMap f xs

{-# NOINLINE [1] myFilter #-}
myFilter :: (a -> Bool) -> [a] -> [a]
myFilter _ [] = []
myFilter p (x:xs) = if p x then x : myFilter p xs else myFilter p xs

{-# INLINE [0] myMapFB #-}
myMapFB :: (b -> c -> c) -> (a -> b) -> a -> c -> c
myMapFB c f x ys = c (f x) ys

{-# INLINE [0] myFilterFB #-}
myFilterFB :: (a -> b -> b) -> (a -> Bool) -> a -> b -> b
myFilterFB c p x r = if p x then c x r else r

{-# RULES
"myFoldr/myBuild" [1] forall k z (g :: forall b. (a -> b -> b) -> b -> b).
    myFoldr k z (myBuild g) = g k z
"myMap"           [~1] forall f xs. myMap f xs = myBuild (\c n -> myFoldr (myMapFB c f) n xs)
"myFilter"        [~1] forall p xs. myFilter p xs = myBuild (\c n -> myFoldr (myFilterFB c p) n xs)
"myMapList"       [1]  forall f xs. myFoldr (myMapFB (:) f) [] xs = myMap f xs
"myMap/id"        [2]  forall xs. myMap id xs = xs
  #-}

myEnum :: Int -> Int -> [Int]
myEnum lo hi = myBuild (\c n -> let go k = if k > hi then n else c k (go (k + 1)) in go lo)

main :: IO ()
main = do
  let s1 = myFoldr (+) 0 (myMap (* 3) (myFilter even (myEnum 1 20)))
      s2 = take 5 (myMap (+ 10) (myMap id [1..]))
      s3 = myMap (+ 1) (myFilter (> 3) [1, 2, 3, 4, 5, 6])
  print (s1, s2, s3)
