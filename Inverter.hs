module Inverter 
    (invert, 
     ParseProg, 
     ParseDecl(..), 
     ParseExp(..), 
     FExp(..),
     PPat(..),
     PChExp(..)) where
      
import Syntax

type ParseProg = [ ParseDecl ]
data ParseDecl = ParseDecl Name ParseExp 

-- "Applicative" parser-combinator 
data ParseExp = ParseFmap   FExp     [ParseExp] -- f <$> e1 <*> e2 <*> .. <*> en 
              | ParseAlt    ParseExp ParseExp   -- e1 <|> e2 
              | ParseText   String              
              | ParseCharOf PChExp               -- charOf n. n must be of Char -> Bool
              | ParsedString ParseExp           -- retriving a parsed string 
              | ParseEmpty                      -- empty 
              | ParseNTerm  Name                

data FExp = FIgnore         -- \_ -> []
          | FAppend         -- (++)
          | FAssignS Name   -- FAssignS x  = \s  -> [(x,s)]
          | FAssignF [Name] -- FAssignF ns = \vs -> zip ns vs
          | FReconst [PPat] -- \env -> ps [ env ] 
          | FBij     Name   -- bijection application 

data PPat = PPVar Name
          | PPCon Name [PPat]
          | PPPlaceHolder -- PlaceHolder of "position information"
            deriving Show 

data PChExp = PChPrim Name 
            | PChAnd  PChExp PChExp 
            | PChOr   PChExp PChExp
            | PChWithout PChExp PChExp 
            | PChIs   Char
            | PChAny
            | PChNone 

invert :: Prog a -> (Name, ParseProg)
invert prog_ = (main, map inv functions)
    where 
      prog = forgetLayout prog_
      main = head [ f | Decl _ f _ _ <- prog ]
      functions = funcs prog 

      alts []     = ParseEmpty 
      alts [x]    = x 
      alts (x:xs) = ParseAlt x (alts xs)

      p2p (PVar _ x)    = PPVar x 
      p2p (PCon _ c ps) = PPCon c (map p2p ps)
      p2p (PWild _)     = PPPlaceHolder 

      inv f = 
          ParseDecl f $ 
            alts 
              [ ParseFmap (FReconst $ map p2p ps) [invE e]
                    | Decl _ g ps e <- prog, f == g ] 
      invE (EVar _ f arg) = 
          let ns = [ n | EVar _ n [] <- arg ] 
          in ParseFmap (FAssignF ns) [ParseNTerm f]
      invE (ESeq _ e1 e2) = 
          ParseFmap FAppend [invE e1,invE e2]
      invE (EText _ (EString _ s))     = ParseFmap FIgnore [ParseText s]
      invE (EReify _ e1 e2) = f e2 
          where f (EVar _ n []) = ParseFmap (FAssignS n) [ParsedString $ invE e1]
                f (EBij _ n  e) = ParseFmap (FBij n)     [f e]
      invE (EAltL _ e1 e2)       = ParseAlt (invE e1) (invE e2)
      invE (ECharOf _ n) = ParseFmap FIgnore [ParseCharOf (invChE n)]

      invE e = error $ show $ pprExp 0 e 
 
      invChE (CEAny _)    = PChAny 
      invChE (CENone _)   = PChNone 
      invChE (CEPrim _ f) = PChPrim f 
      invChE (CEIs _ c)   = PChIs c 
      invChE (CEAnd _ e1 e2) = PChAnd (invChE e1) (invChE e2)
      invChE (CEOr  _ e1 e2) = PChOr  (invChE e1) (invChE e2)
      invChE (CEWithout _ e1 e2) = PChWithout (invChE e1) (invChE e2)
