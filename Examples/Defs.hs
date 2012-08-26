{-# OPTIONS_GHC -XDeriveDataTypeable -XRank2Types -XGADTs #-}
module Examples.Defs where 

import Data.Typeable 
import qualified Data.Set as S

data Bin = L | N Bin Bin deriving (Show, Typeable, Eq)


data E = Minus E E | Div E E | Add E E | IfZ E E E | One | Zero deriving (Show, Typeable, Eq) 

