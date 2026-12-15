-- Single-source shortest paths over a deterministic sparse graph using a skew heap and
-- IntMap adjacency lists: priority queues, container lookups, and mixed boxed/unboxed data.
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import qualified Data.IntMap.Strict as IM

data Heap = Empty | Node !Int !Int Heap Heap

merge :: Heap -> Heap -> Heap
merge Empty h = h
merge h Empty = h
merge h1@(Node d1 v1 l1 r1) h2@(Node d2 v2 l2 r2)
  | d1 <= d2  = Node d1 v1 (merge r1 h2) l1
  | otherwise = Node d2 v2 (merge r2 h1) l2

push :: Int -> Int -> Heap -> Heap
push d v h = merge (Node d v Empty Empty) h

pop :: Heap -> Maybe (Int, Int, Heap)
pop Empty = Nothing
pop (Node d v l r) = Just (d, v, merge l r)

buildGraph :: Int -> IM.IntMap [(Int, Int)]
buildGraph n = IM.fromList [(u, edges u) | u <- [0 .. n - 1]]
  where
    edges u =
      let e1 = ((u * 37 + 13) `mod` n, ((u * 17 + 5) `mod` 97) + 1)
          e2 = ((u * 101 + 29) `mod` n, ((u * 23 + 11) `mod` 89) + 1)
          e3 = ((u + 1) `mod` n, ((u * 7 + 3) `mod` 31) + 1)
          e4 = ((u * 53 + 71) `mod` n, ((u * 41 + 19) `mod` 113) + 1)
      in [e1, e2, e3, e4]

dijkstra :: IM.IntMap [(Int, Int)] -> Int -> IM.IntMap Int
dijkstra g src = go (IM.singleton src 0) (push 0 src Empty)
  where
    go !dist h = case pop h of
      Nothing -> dist
      Just (d, u, h') ->
        case IM.lookup u dist of
          Just best | d > best -> go dist h'
          _ ->
            let nbrs = IM.findWithDefault [] u g
                (!dist', !h'') = relax d nbrs dist h'
            in go dist' h''

    relax _ [] !dist !h = (dist, h)
    relax !du ((v, w) : es) !dist !h =
      let !nd = du + w
      in case IM.lookup v dist of
           Just old | nd >= old -> relax du es dist h
           _ -> relax du es (IM.insert v nd dist) (push nd v h)

main :: IO ()
main = do
  let n = 3500
      g = buildGraph n
      go :: Int -> Int -> Int
      go 0 !acc = acc
      go !k !acc =
        let src = (k * 197) `mod` n
            dists = dijkstra g src
            !s = IM.foldl' (+) 0 dists
        in go (k - 1) (acc + s)
  print (go 16 0)
