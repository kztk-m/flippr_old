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

data Exp = EVar Name [Exp] -- [Exp] must be of the form of [EVar _ []] or [] 
         | ESeq Exp Exp   -- Wadler's <>
         | ELine          -- Wadler's line
         | EGroup Exp     -- Wadler's group 
         | ENest  Exp Exp -- Wadler's nest  -- for simplicity we assume that the first Exp is a literal
         | EText  Exp     -- Wadler's text 
         | EAltL  Exp Exp -- Left-biased choice
         | EInt   Int     -- For ENest 
         | EString String -- For EText 
           deriving Show 

data Val = VCon Name [Val]
         | VString String
         | VInt    Int 
         deriving (Show, Typeable)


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

                


-- spaces 
--     = memoize TSP0 $ 
--       ( pure () ) 
--       <|> 
--       nzspaces

-- nzspaces 
--     = menoize TSP1 $ (\_ _ -> ()) <$> sp <*> spaces
--     where
--       sp = ( (\_ -> ()) <$> text " " <|> text "\n" <|> text "\t" )
--            <|>
--            comments 
--       comments = (  (\_ _ _ -> ()) <$> text "{-" <*> commentText <*> text "-}" )
--       commentText = memoize TC $ 
--                       ( (\_ _ -> ()) <$> charOf (/= '{') <*> commentText )
--                       <|>
--                       ( (\_ _ -> ()) <$> 
--                           text "{" <*> ( ( (\_ _ _ -> ()) <$> text "-" <*> commentText <*> text "-}" )
--                                          <|>
--                                          ( (\_ _ -> ()) <$> charOf (/= '-') <*> commentText )))
-- parseProg 
--     = memoize TProg $
--       ( (\_ -> []) <$> spaces )
--       <|> 
--       ( (\a _ _ _ b -> a : b) <$> spaces <*> parseDecl <*> spaces <*> text ";" <*> parseProg )

-- parseDecl 
--     = f <$> spaces <*> ident <*> nzspaces <*> parsePattern <*> text "=" <*> spaces <*> parseExp 
--       where 
--         f _ _ g ps _ _ e = Decl g ps e 

-- parens p = (\_ _ x _ _ -> x) <$> text "(" <*> spaces <*> p <*> spaces <*> text ")"

-- parsePattern
--     = ( pure Nothing 
--         <|> 
--         (\a _ -> Just) <$> p <*> spaces )
--     where
--       p = memoize TPat $ 
--           (PVar <$> ident)
--           <|>
--           ( (\c -> PCon c [])  <$> cident ) 
--           <|>
--           (g <$> parens (cident <*> nzspaces <*> ps))          
--           <|>
--           parens p 
--           where
--             g c _ ps = PCon c ps 
--       ps = memoize TPats $
--            ( (\a _ b -> a : b) <$> p <*> nzspaces <*> ps )
--            <|>
--            ( (:[]) <$> p )

-- parseExp 
--     = memoize TExp $ 
--       ((\f -> EFun f []) <$> ident )
--       <|>
--       ((\f _ es -> EFun f es) <$> ident <$> nzspaces ns)
--       <|>
--       ((\e1 _ e2 -> ESeq e1 e2) <$> parseExp <
--        where
--          appExp = memozied TExp $ 
                  
                
        

