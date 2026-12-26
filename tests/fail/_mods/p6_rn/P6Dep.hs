module P6Dep (oldFn) where
{-# DEPRECATED oldFn "use newFn" #-}
oldFn :: Int -> Int
oldFn x = x
