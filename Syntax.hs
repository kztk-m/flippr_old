{-# OPTIONS_GHC -XDeriveDataTypeable #-}

module Syntax where 


import qualified Data.Set as S 
import Data.Typeable 

data Name = Name String deriving (Eq,Ord,Typeable)

          
instance Show Name where 
    show (Name s) = s 
 
type Prog = [ Decl  ] 
data Decl = Decl Name [Pat] Exp -- Pattern is one or zero 
          deriving Show 

data Pat = PVar Name 
         | PCon Name [Pat] 
           deriving Show 

-- TODO :: Consider the case when an input contain a string, integer or other values ... 
-- TODO :: Allow: text s, even though it currently brings ambiguous grammar 
-- TODO :: Syntax Sugars 
-- TODO :: ... 

data Exp = EVar   Name [Exp] -- [Exp] must be of the form of [EVar _ []] or [] 
         | ECon   Name [Exp]   -- Must be eliminated by desugaring 
         | EIf    Exp Exp Exp  -- Must be eliminated by desugaring 
         | EPrim  Name [Exp] -- Must be eliminated by desugaring 
         | ESeq   Exp Exp    -- Wadler's <>
         | ELine             -- Wadler's line
         | EGroup Exp        -- Wadler's group 
         | ENest  Exp Exp    -- Wadler's nest  -- for simplicity we assume that the first Exp is a literal 
         | EText  Exp        -- Wadler's text 
         | EAltL  Exp Exp    -- Left-biased choice
         | EReify Exp Exp    -- reify d x 
         | EInt   Int        -- For ENest 
         | EString String    -- For EText 
           deriving Show 

funcs :: Prog -> [Name]
funcs decls = S.toList $ S.fromList $ concatMap funcsD decls
    where 
      funcsD (Decl f _ e) = f:funcsE e 
      funcsE (EVar f _)   = [f] -- Assume treelessness 
      funcsE (ESeq e1 e2) = funcsE e1 ++ funcsE e2 
      funcsE (ELine)      = []
      funcsE (EGroup e)   = funcsE e
      funcsE (ENest _ e)  = funcsE e 
      funcsE (EText s)    = []
      funcsE (EAltL e1 e2)= funcsE e1 ++ funcsE e2 
      funcsE (EInt _)     = []
      funcsE (EString _)  = []

                
