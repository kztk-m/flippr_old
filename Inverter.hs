module Inverter 
    (invert, 
     ParseProg, 
     ParseDecl(..), 
     ParseExp(..), 
     FExp(..),
     PPat(..)) where
      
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
          | FReconst [PPat]  -- \env -> ps [ env ] 

data PPat = PPVar Name
          | PPCon Name [PPat]

forgetLayout :: Prog a -> Prog a 
forgetLayout prog = map forgetD prog 
    where
      forgetD (Decl a f ps e) = Decl a f ps (forgetE e)

      forgetE (EVar a f arg) = EVar a f (map forgetE arg)
      forgetE (ESeq a e1 e2) = ESeq a (forgetE e1) (forgetE e2)
      forgetE (ELine a)      = EVar a (Name "whites1") []
      forgetE (EGroup _ e)   = forgetE e 
      forgetE (ENest _ _ e)  = forgetE e 
      forgetE (EText a e)    = EText a (forgetE e) 
      forgetE (EReify a e1 e2) = EReify a (forgetE e1) (forgetE e2)
      forgetE (EAltL  a e1 e2) = EAltL  a (forgetE e1) (forgetE e2)
      forgetE (EInt a i) = EInt a i 
      forgetE (EString a s) = EString a s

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
      invE (EReify _ e1 (EVar _ n [])) = ParseFmap (FAssignS n) [ParsedString $ invE e1]
      invE (EAltL _ e1 e2)       = ParseAlt (invE e1) (invE e2)
