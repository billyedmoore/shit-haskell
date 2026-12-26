{-# LANGUAGE NoFieldSelectors #-}
module NoFSMod (SecretRec(..)) where

data SecretRec = SecretRec { secretField :: Int }
