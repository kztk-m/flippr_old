{
module Lexer where 
}

%wrapper "basic"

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
       ";"                   { \s -> Semi } 
       "("                   { Sym } 
       ")"                   { Sym }
       ","                   { Sym }
       ":"                   { Sym }
       "["                   { Sym }
       "]"                   { Sym }
       "if"                  { Key }
       "then"                { Key }
       "else"                { Key }                                                
       [\=\+\-\*\/\<\>\$\|\&]+ { \s -> Sym s }
       @string               { \s -> String (read s) } 
       $digit+               { \s -> Number (read s) } 
       @ident                { \s -> Ident s } 
       @cident               { \s -> CIdent s }

{
data Token = Sym String 
           | Key String 
           | Ident String 
           | CIdent String 
           | String String 
           | Number Int 
           | Semi 
             deriving Show 
}
