{-# LANGUAGE MagicHash #-}
-- With MagicHash a name takes its trailing '#' by maximal munch: `Int#->` is `Int#` `->`
-- (fast-tags writes `go :: Int#-> a -> Addr# -> a`).
import GHC.Exts

twice :: Int#-> Int#
twice x = x +# x

main :: IO ()
main = print (I# (twice 21#))
