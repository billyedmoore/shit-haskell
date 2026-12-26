{-# LANGUAGE PatternSynonyms #-}
module PatLib (Flag, pattern On, pattern Off) where
newtype Flag = Flag Int deriving (Show, Eq)
pattern On :: Flag
pattern On = Flag 1
pattern Off :: Flag
pattern Off = Flag 0
{-# COMPLETE On, Off #-}
