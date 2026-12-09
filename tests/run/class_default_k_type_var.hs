{-# LANGUAGE Haskell98 #-}
-- hashtables: a class method default (and an instance method) whose signature names a type
-- variable `k`, which is a type variable, not a kind variable, even though it looks like one.
import Control.Monad.ST
import Data.STRef

class HashTable h where
    new :: ST s (h s k v)
    mutate :: (Eq k, Show k) => h s k v -> k -> (Maybe v -> (Maybe v, a)) -> ST s a
    mutate tbl k f = mutateST tbl k (pure . f)
    mutateST :: (Eq k, Show k) => h s k v -> k -> (Maybe v -> ST s (Maybe v, a)) -> ST s a
    toList :: h s k v -> ST s [(k, v)]

newtype T s k v = T (STRef s [(k, v)])

instance HashTable T where
    new = fmap T (newSTRef [])
    mutateST (T r) k f = do
        xs <- readSTRef r
        (mv, a) <- f (lookup k xs)
        let rest = filter ((/= k) . fst) xs
        writeSTRef r (maybe rest (\v -> (k, v) : rest) mv)
        return a
    toList (T r) = readSTRef r

newT :: ST s (T s Int String)
newT = new

main :: IO ()
main = print (runST (do
    t <- newT
    a <- mutate t 1 (\m -> (Just "one", m))
    b <- mutate t 1 (\m -> (fmap (++ "!") m, m))
    c <- mutate t 2 (\m -> (Nothing, m))
    xs <- toList t
    return (a, b, c, xs)))
