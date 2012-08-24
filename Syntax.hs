{-# OPTIONS_GHC -XDeriveDataTypeable -XDeriveFunctor -XDeriveFoldable  -XDeriveTraversable #-}

module Syntax where 


import qualified Data.Set as S 
import Data.Typeable 

import Data.Traversable 
import Data.Foldable hiding ( concatMap ) 

import Data.List ( (\\) )

data Name = Name String deriving (Eq,Ord,Typeable)

          
instance Show Name where 
    show (Name s) = s 
 
type Prog a = [ Decl a ] 
data Decl a = Decl a Name [Pat a] (Exp a) -- Pattern is one or zero 
          deriving (Show, Functor, Foldable, Traversable)

data Pat a = PVar a Name 
           | PCon a Name [Pat a] 
           deriving (Show, Functor, Foldable, Traversable) 

-- TODO :: Consider the case when an input contain a string, integer or other values ... 
-- TODO :: Allow: text s, even though it currently brings ambiguous grammar 
-- TODO :: ... 

data Exp a = EVar   a Name [Exp a] -- [Exp] must be of the form of [EVar _ []] or [] 
           | ECon   a Name [Exp a]   -- Must be eliminated by desugaring 
           | EIf    a (Exp a) (Exp a) (Exp a)  -- Must be eliminated by desugaring 
           | EPrim  a Name [Exp a] -- Must be eliminated by desugaring 
           | ESeq   a (Exp a) (Exp a)    -- Wadler's <>
           | ELine  a           -- Wadler's line
           | EGroup a (Exp a)        -- Wadler's group 
           | ENest  a (Exp a) (Exp a)    -- Wadler's nest  -- for simplicity we assume that the first Exp is a literal 
           | EText  a (Exp a)        -- Wadler's text 
           | EAltL  a (Exp a) (Exp a)    -- Left-biased choice
           | EReify a (Exp a) (Exp a)    -- reify d x 
           | EInt   a Int        -- For ENest 
           | EString a String    -- For EText 
             deriving (Show, Functor, Foldable, Traversable) 
 
-- Retreive "additional information"
info :: Exp a -> a 
info (EVar a _ _)   = a
info (ECon a _ _)   = a 
info (EIf  a _ _ _) = a 
info (EPrim a _ _)  = a 
info (ESeq a _ _)   = a
info (ELine a)      = a
info (EGroup a _)   = a 
info (ENest a _ _)  = a
info (EText a _)    = a
info (EAltL a _ _)  = a
info (EReify a _ _) = a
info (EInt a _)     = a
info (EString a _)  = a

infoP (PVar a _)   = a
infoP (PCon a _ _) = a 

infoD (Decl a _ _ _) = a 


funcs :: Prog a -> [Name]
funcs decls = S.toList $ S.fromList $ concatMap funcsD decls
    where 
      funcsD d@(Decl _ f ps e) = f:freeVarsRHS d

freeVarsP :: Pat a -> [Name]
freeVarsP (PVar _  x) = [x]
freeVarsP (PCon _ _ ps) = concatMap freeVarsP ps 

freeVarsRHS :: Decl a -> [Name]
freeVarsRHS (Decl _ f ps e) = S.toList $ S.fromList $
    freeVars e \\ concatMap freeVarsP ps

freeVars :: Exp a -> [Name]
freeVars exp = S.toList $ S.fromList $ f exp
    where
      f (EVar _ n es) = n:concatMap f es 
      f (ECon _ _ es) = concatMap f es 
      f (EIf _ e1 e2 e3) = f e1 ++ f e2 ++ f e3 
      f (EPrim _ _ es) = concatMap f es 
      f (ESeq _ e1 e2) = f e1 ++ f e2 
      f (ELine _)      = []
      f (EGroup _ e)   = f e 
      f (ENest _ e1 e2) = f e1 ++ f e2
      f (EText _ e)     = f e 
      f (EAltL _ e1 e2) = f e1 ++ f e2 
      f (EReify _ e1 e2) = f e1 ++ f e2
      f _            = []

                
