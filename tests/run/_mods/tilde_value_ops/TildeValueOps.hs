-- A value operator spelled like the built-in heterogeneous equality (filemanip's glob `(~~)`).
module TildeValueOps ((~~), (/~)) where

infix 4 ~~, /~

(~~) :: String -> String -> Bool
a ~~ b = a == b

(/~) :: String -> String -> Bool
a /~ b = not (a ~~ b)
