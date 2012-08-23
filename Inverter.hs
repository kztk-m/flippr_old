module Inverter 
    (invert, 
     ParseProg, 
     ParseDecl(..), 
     ParseExp(..), 
     FExp(..)) where
      
import Syntax

type ParseProg = [ ParseDecl ]
data ParseDecl = ParseDecl Name ParseExp 

-- "Applicative" parser-combinator 
data ParseExp = ParseFmap   FExp     [ParseExp] -- f <$> e1 <*> e2 <*> .. <*> en 
              | ParseAlt    ParseExp ParseExp   -- e1 <|> e2 
              | ParseText   String              
              | ParsedString ParseExp           -- retriving a parsed string 
              | ParseEmpty                      -- empty 
              | ParseNTerm  Name                

data FExp = FIgnore         -- \_ -> []
          | FAppend         -- (++)
          | FAssignS Name   -- FAssignS x  = \s  -> [(x,s)]
          | FAssignF [Name] -- FAssignF ns = \vs -> zip ns vs
          | FReconst [Pat]  -- \env -> ps [ env ] 

forgetLayout :: Prog -> Prog 
forgetLayout prog = map forgetD prog 
    where
      forgetD (Decl f ps e) = Decl f ps (forgetE e)
      forgetE (EVar f arg) = EVar f (map forgetE arg)
      forgetE (ESeq e1 e2) = ESeq (forgetE e1) (forgetE e2)
      forgetE (ELine)      = EVar (Name "whites1") []
      forgetE (EGroup e)   = forgetE e 
      forgetE (ENest _ e)  = forgetE e 
      forgetE (EText e)    = EText (forgetE e) 
      forgetE (EReify e1 e2) = EReify (forgetE e1) (forgetE e2)
      forgetE (EAltL  e1 e2) = EAltL  (forgetE e1) (forgetE e2)
      forgetE (EInt i) = EInt i 
      forgetE (EString s) = EString s

invert :: Prog -> (Name, ParseProg)
invert prog_ = (main, map inv functions)
    where 
      prog = forgetLayout prog_
      main = head [ f | Decl f _ _ <- prog ]
      functions = funcs prog 

      alts []     = ParseEmpty 
      alts [x]    = x 
      alts (x:xs) = ParseAlt x (alts xs)

      inv f = 
          ParseDecl f $ 
            alts 
              [ ParseFmap (FReconst ps) [invE e]
                    | Decl g ps e <- prog, f == g ] 
      invE (EVar f arg) = 
          let ns = [ n | EVar n [] <- arg ] 
          in ParseFmap (FAssignF ns) [ParseNTerm f]
      invE (ESeq e1 e2) = 
          ParseFmap FAppend [invE e1,invE e2]
      invE (EText (EString s))     = ParseFmap FIgnore [ParseText s]
      invE (EReify e1 (EVar n [])) = ParseFmap (FAssignS n) [ParsedString $ invE e1]
      invE (EAltL e1 e2)       = ParseAlt (invE e1) (invE e2)
