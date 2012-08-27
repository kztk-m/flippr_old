{-# OPTIONS_GHC -XDeriveDataTypeable -XRank2Types -XGADTs #-}
module Examples.Defs where 

import Data.Typeable 
import qualified Data.Set as S

data Bin = Lf | Nd Bin Bin deriving (Show, Typeable, Eq)


data Dir = L | R deriving Eq 
data E = Var String | Minus E E | Div E E | Add E E | IfZ E E E | One | Zero deriving (Show, Typeable, Eq) 

