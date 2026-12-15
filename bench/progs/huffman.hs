-- Huffman tree construction, bit-level encoding, and verified round-trip decoding over
-- synthetic text: IntMap frequency counting, priority tree building, and bit manipulation.
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Data.Bits (shiftL, shiftR, (.|.), (.&.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', insertBy)
import Data.Ord (comparing)
import Data.Word (Word64)

data HTree
  = HLeaf !Int !Int
  | HNode !Int HTree HTree

weight :: HTree -> Int
weight (HLeaf w _) = w
weight (HNode w _ _) = w

buildTree :: [Int] -> HTree
buildTree xs =
  let freqs = foldl' (\m c -> IM.insertWith (+) c 1 m) IM.empty xs
      leaves = foldr (\kv acc -> insertBy (comparing weight) (HLeaf (snd kv) (fst kv)) acc) [] (IM.toList freqs)
  in merge leaves
  where
    merge [t] = t
    merge (a : b : rest) =
      let t = HNode (weight a + weight b) a b
      in merge (insertBy (comparing weight) t rest)
    merge [] = error "empty input"

buildCodes :: HTree -> IM.IntMap (Word64, Int)
buildCodes = go IM.empty 0 0
  where
    go !m !bits !len (HLeaf _ sym) = IM.insert sym (bits, max 1 len) m
    go !m !bits !len (HNode _ l r) =
      let !m1 = go m (bits `shiftL` 1) (len + 1) l
      in go m1 ((bits `shiftL` 1) .|. 1) (len + 1) r

-- Pack symbols into 64-bit words plus total bit count.
encode :: IM.IntMap (Word64, Int) -> [Int] -> ([Word64], Int)
encode codes = go 0 0 0 []
  where
    go !cur !used !total !acc [] =
      if used > 0
        then (reverse ((cur `shiftL` (64 - used)) : acc), total)
        else (reverse acc, total)
    go !cur !used !total !acc (s : ss) =
      let (bits, len) = codes IM.! s
          !total' = total + len
      in if used + len <= 64
           then
             let !cur' = (cur `shiftL` len) .|. bits
                 !used' = used + len
             in if used' == 64
                  then go 0 0 total' (cur' : acc) ss
                  else go cur' used' total' acc ss
           else
             let !take1 = 64 - used
                 !remBits = len - take1
                 !hi = bits `shiftR` remBits
                 !word = (cur `shiftL` take1) .|. hi
                 !mask = (1 `shiftL` remBits) - 1
                 !lo = bits .&. mask
             in go lo remBits total' (word : acc) ss

decode :: HTree -> ([Word64], Int) -> [Int]
decode root (words0, totalBits) = go root words0 0 totalBits []
  where
    go _ _ _ 0 acc = reverse acc
    go (HLeaf _ sym) ws bi remB acc = go root ws bi remB (sym : acc)
    go (HNode _ l r) ws@(w : ws') !bi !remB acc =
      let !bit = (w `shiftR` (63 - bi)) .&. 1
          next = if bit == 0 then l else r
          (!wsNext, !biNext) = if bi == 63 then (ws', 0) else (ws, bi + 1)
      in case next of
           HLeaf _ sym -> go root wsNext biNext (remB - 1) (sym : acc)
           node -> go node wsNext biNext (remB - 1) acc
    go _ [] _ _ _ = error "truncated bitstream"

genInput :: Int -> Int -> [Int]
genInput seed n = go n seed []
  where
    go 0 _ acc = acc
    go !k !s acc =
      let !s' = (s * 1103515245 + 12345) .&. 0x7fffffff
          !r = s' `mod` 100
          !sym = if r < 45 then r `mod` 6
                 else if r < 80 then 6 + (r `mod` 16)
                 else 22 + (r `mod` 42)
      in go (k - 1) s' (sym : acc)

main :: IO ()
main = do
  let runOne :: Int -> (Int, Int)
      runOne seed =
        let inp = genInput seed 35000
            tree = buildTree inp
            codes = buildCodes tree
            enc@(_, totalBits) = encode codes inp
            dec = decode tree enc
            !ok = if dec == inp then 1 else 0
        in (totalBits, ok)
      results = [runOne s | s <- [1 .. 8]]
      totalBits = sum (map fst results)
      allOk = sum (map snd results)
  print (totalBits, allOk)
