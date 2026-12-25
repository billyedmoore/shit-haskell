module UseB (useB) where

import Base (Box, Tag (..))
import OrphanB ()

useB :: Box -> Int
useB = tag
