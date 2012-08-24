{-# OPTIONS_GHC -XDeriveDataTypeable -XDeriveFunctor -XDeriveFoldable  -XDeriveTraversable #-}

module Syntax where 


import qualified Data.Set as S 
import Data.Typeable 

import Data.Traversable 
import Data.Foldable hiding ( concatMap ) 

import Data.List ( (\\) )

import WadlerPpr 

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
             deriving (Show, Functor, Foldable, Traversable, Eq, Ord) 
 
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

forgetLayout :: Prog a -> Prog a 
forgetLayout prog = map forgetD prog 
    where
      forgetD (Decl a f ps e) = Decl a f ps (forgetE e)

      forgetE (EVar a f arg) = EVar  a f (map forgetE arg)
      forgetE (ECon a f es)  = ECon  a f $ map forgetE es 
      forgetE (EPrim a f es) = EPrim a f $ map forgetE es 
      forgetE (EIf a e1 e2 e3) = EIf a (forgetE e1) (forgetE e2) (forgetE e3) 
      forgetE (ESeq a e1 e2) = ESeq a (forgetE e1) (forgetE e2)
      forgetE (ELine a)      = EVar a (Name "whites1") []
      forgetE (EGroup _ e)   = forgetE e 
      forgetE (ENest _ _ e)  = forgetE e 
      forgetE (EText a e)    = EText a (forgetE e) 
      forgetE (EReify a e1 e2) = EReify a (forgetE e1) (forgetE e2)
      forgetE (EAltL  a e1 e2) = EAltL  a (forgetE e1) (forgetE e2)
      forgetE (EInt a i) = EInt a i 
      forgetE (EString a s) = EString a s

                


pprProg ds = foldDoc (\x y -> x <> text "\n\n" <> y) (map pprD ds) 
pprD (Decl _ f ps e) = 
    group (text (show f) <+> foldDoc (</>) (map pprPat ps) <+> text "=") <>
          nest 4 (line <> pprExp 0 e)

precAlt = 5
precSeq = 6 
precApp = 9      

pprPat (PVar _ x) = text (show x)
pprPat (PCon _ (Name "Cons") [x,y]) = parens (pprPat x <> text ":" <> pprPat y)
pprPat (PCon _ (Name "Nil")  [])    = text "[]"
pprPat (PCon _ c ps)         = parens (text (show c) <+> 
                                                foldDoc (<+>) (map pprPat ps))

parensWhen b d = if b then parens d else d 
                 
asBin op [x1,x2] = 
    pprExp precApp x1 <+> text op <+> pprExp precApp x2 

pprExp i (EVar _ f [])   = text (show f) 
pprExp i (EVar _ f xs)   = group $ parensWhen (i >= precApp) $ text (show f) <+> foldDoc (<+>) (map (pprExp precApp) xs)
pprExp i (ECon _ c [])   = text (show c) 
pprExp i (ECon _ c xs)   = group $ parensWhen (i >= precApp) $ text (show c) <+> foldDoc (<+>) (map (pprExp precApp) xs)
pprExp i (EIf _ e1 e2 e3)= group $ text "if" <+> pprExp 0 e1 <+> text "then" 
                                        <> nest 4 (line <> pprExp 1 e2)
                                        <> line <> text "else" 
                                        <> nest 4 (line <> pprExp 0 e3)
pprExp i (EPrim _ f [])   = text (show f) 
pprExp i (EPrim _ (Name f) xs)   = 
          case f of 
            "==" -> asBin "==" xs 
            "/=" -> asBin "==" xs 
            "<=" -> asBin "<=" xs 
            ">=" -> asBin ">=" xs
            "<"  -> asBin "<" xs 
            ">"  -> asBin ">" xs 
            _ ->
                group $ parensWhen (i >= precApp) $ text f <+> foldDoc (<+>) (map (pprExp precApp) xs)
pprExp i (ESeq _ e1 e2)  = group $ parensWhen (i >= precSeq) $ 
                                  pprExp (precSeq-1) e1 </> text "<>" <+> nest 3 (pprExp (precSeq-1) e2)
pprExp i (ELine _)       = text "line"
pprExp i (EGroup _ e)    = parensWhen (i >= precApp) $ group $ 
                                text "group" </> nest 2 (pprExp precApp e)
pprExp i (ENest _ e1 e2) = parensWhen (i >= precApp) $ 
                                 group (text "nest" <+> pprExp precApp e1 </> nest 2 (pprExp precApp e2))

pprExp i (EText _ e)     = parensWhen (i >= precApp) $ 
                                 text "text" <+> pprExp precApp e
pprExp i (EAltL _ e1 e2) = parensWhen (i >= precAlt) $ group $ 
                                 pprExp (precAlt-1) e1 </> text "<+" </> pprExp (precAlt-1) e2 
                                        
pprExp i (EReify _ e1 e2) = parensWhen (i >= precAlt) $ group $ 
                                 text "reify" <+> pprExp precApp e1 </> nest 2 (pprExp precApp e2)

pprExp i (EInt _ j)       = text (show j)
pprExp i (EString _ s)    = text (show s)

