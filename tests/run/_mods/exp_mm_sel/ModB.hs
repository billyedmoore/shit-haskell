module ModB (gamma, shared, module ModA) where
import ModA (alpha)
gamma :: Int
gamma = 3
shared :: String
shared = "fromB"
