{-# LANGUAGE DeriveDataTypeable #-}
module Name where 

import Data.Typeable 

newtype Name = Name String deriving (Eq,Ord,Typeable)
          
instance Show Name where 
    show (Name s) = s 

