module ParserSyntax 
    (
     ParseProg, 
     ParseDecl(..), 
     ParseExp(..), 
     FExp(..),
     PPat(..),
     PChExp(..)
    ) where

import Name 
import CharSet 

type ParseProg = [ ParseDecl ]
data ParseDecl = ParseDecl Name ParseExp 

-- "Applicative" parser-combinator 
data ParseExp = ParseFmap   FExp     [ParseExp] -- f <$> e1 <*> e2 <*> .. <*> en 
              | ParseAlt    ParseExp ParseExp   -- e1 <|> e2 
              | ParseText   String              
              | ParseCharOf PChExp               -- charOf n. n must be of Char -> Bool
              | ParsedString ParseExp           -- retriving a parsed string 
              | ParseEmpty                      -- empty (always fail)
              | ParseNTerm  Name                

data FExp = FIgnore         -- \_ -> emptyEnv 
          | FAppend         -- \env1 env2 -> env1 ++ env2
          | FAssignS Name   -- FAssignS x  = \s  -> [(x,s)]
          | FAssignF [Name] -- FAssignF ns = \vs -> zip ns vs
          | FReconst [PPat] -- \env -> ps [ env ] 
          | FBij     Name   -- bijection application 
          | SEmpty  -- \_ -> []
          | SAppend -- (++)
          | SSingle -- :[]

data PPat = PPVar Name
          | PPCon Name [PPat]
          | PPPlaceHolder -- PlaceHolder of "position information"
            deriving Show 

data PChExp = PChPrim Name [PChExp]
            | PChIs        Char
            | PChIn        CharSet 
              deriving Show 


