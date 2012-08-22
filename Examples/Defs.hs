{-# OPTIONS_GHC -XDeriveDataTypeable #-}
module Examples.Defs where 

import Data.Typeable 

data Bin = L | N Bin Bin deriving (Show, Typeable)