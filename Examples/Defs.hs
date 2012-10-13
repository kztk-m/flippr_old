{-# OPTIONS_GHC -XDeriveDataTypeable -XRank2Types -XGADTs #-}
module Examples.Defs where 

import Data.Typeable 
import qualified Data.Set as S

import Util

data Bin = Lf | Nd Bin Bin deriving (Show, Typeable, Eq)


data Dir = L | R deriving Eq 
data E = Int Int
       | Var String
       | Minus E E
       | Div E E
       | Add E E
       | IfZ E E E
       | One
       | Sub E E 
       | Zero deriving (Show, Typeable, Eq) 

i2a :: Bij Int String 
i2a = Bij (show :: Int -> String) (read :: String -> Int)

data Ex a = ExVar a String 
          | ExInt a Int 
          | ExLet a String (Ex a) (Ex a) 
          | ExSub a (Ex a) (Ex a)
            deriving (Show, Typeable, Eq)