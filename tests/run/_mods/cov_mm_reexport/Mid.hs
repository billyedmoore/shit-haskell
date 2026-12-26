module Mid (module Base, Color(Red, Blue), midOnly, shadowed) where

import Base hiding (shadowed)

midOnly :: Int -> Int
midOnly x = x + 1

shadowed :: String
shadowed = "from-Mid"
