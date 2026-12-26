module BadBootA (foo) where
import BadBootB

-- Mismatches BadBootA.hs-boot (`foo :: Int -> Int`).
foo :: Int -> Bool
foo n = bar n > 0
