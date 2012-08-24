{
module Lexer where 
}

%wrapper "posn"

$digit = 0-9
$alpha = [a-zA-Z]
@ident  = [a-z] ($alpha | $digit | '_')* [']*
@cident = [A-Z] ($alpha | $digit | '_')* [']*

-- $graphic    = $printable # $white
-- @string     = \" ($graphic # \")* \"

@string = \" ( ($printable # [\"\\]) | "\n" | "\t" | "\r" | "\" [\"] )* \" --"
@test = " "

tokens :- 
       $white+ ;
       "--".* ;
       ";"                   { wrap $ \p s -> Semi p } 
       "("                   { wrap $ Sym } 
       ")"                   { wrap $ Sym }
       ","                   { wrap $ Sym }
       ":"                   { wrap $ Sym }
       "["                   { wrap $ Sym }
       "]"                   { wrap $ Sym }
       "if"                  { wrap $ Key }
       "then"                { wrap $ Key }
       "else"                { wrap $ Key }                                                
       [\=\+\-\*\/\<\>\$\|\&]+ { wrap $ Sym }
       @string               { wrap $ \p s -> String p (read s) } 
       $digit+               { wrap $ \p s -> Number p (read s) } 
       @ident                { wrap $ Ident  } 
       @cident               { wrap $ CIdent }

{
data Token a = Sym a String 
             | Key a String 
             | Ident a String 
             | CIdent a String 
             | String a String 
             | Number a Int 
             | Semi a 
               deriving Show 

positionOf (Sym a _)    = a
positionOf (Key a _)    = a 
positionOf (Ident a _)  = a 
positionOf (CIdent a _) = a 
positionOf (String a _) = a 
positionOf (Number a _) = a 
positionOf (Semi a)     = a 

wrap f (AlexPn off l c) s = f (off,l,c) s
}
