{
module Lexer where 

import Syntax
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
       "bij"                 { wrap $ Key } 
       "if"                  { wrap $ Key }
       "then"                { wrap $ Key }
       "else"                { wrap $ Key }                                                    "_"                   { wrap $ \p s -> Wild p }   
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
             | Wild a 
             | Semi a 
               deriving Show 

infoOf (Sym a _)    = a
infoOf (Key a _)    = a 
infoOf (Ident a _)  = a 
infoOf (CIdent a _) = a 
infoOf (String a _) = a 
infoOf (Number a _) = a 
infoOf (Semi a)     = a 
infoOf (Wild a)     = a 

wrap f (AlexPn off l c) s
      = f (SourceRange (off,l,c) (off + length s, l, c + length s)) s
}
