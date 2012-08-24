{
module Parser where 

import Lexer
import Syntax 
}

%name pProg Prog 
%name pExp  Exp 

%tokentype { Token }
%error     { parseError }

%token 
    ";"      { Semi } 
    "="      { Sym "="  }
    "<>"     { Sym "<>" }
    "<>*"    { Sym "<>*" }
    "<>+"    { Sym "<>+" }
    "group"  { Ident "group" }
    "line"   { Ident "line" }
    "nest"   { Ident "nest" }
    "text"   { Ident "text" } 
    "reify"  { Ident "reify" }
    "//"     { Sym "//" }
    "<+"     { Sym "<+" }
    "("      { Sym "("  }
    ")"      { Sym ")"  }
    "["      { Sym "["  }
    "]"      { Sym "]"  }
    ":"      { Sym ":"  }
    ","      { Sym ","  }
    "$"      { Sym "$"  }
    "if"     { Key "if" }
    "then"   { Key "then" }
    "else"   { Key "else" }

    "<="     { Sym "<=" }
    ">="     { Sym ">=" }
    "<"      { Sym "<"  }
    ">"      { Sym ">"  }
    "=="     { Sym "==" }
    "/="     { Sym "/=" }

    "&&"     { Sym "&&" }
    "||"     { Sym "||" }
    "not"    { Ident "not" }

    ident    { Ident  $$ } 
    cident   { CIdent $$ }
    string   { String $$ }
    number   { Number $$ }

%%

Prog : Decl Semi Prog  { $1 : $3 }
     | Decl            { $1 : [] }
     |                 {   []    }

Semi : ";" Semi {()}
     | ";"      {()}

Decl : ident ZPats "=" Exp { Decl (Name $1) $2 $4 }

Pat : ident               { PVar (Name $1) } 
    | cident              { PCon (Name $1) [] }
    | "(" cident Pats ")" { PCon (Name $2) $3 }
    | "(" LPat ")"        { $2 }
    | "(" CPats ")"       { case $2 of 
                              []  -> PCon (Name "()") []
                              [x] -> x 
                              xs -> PCon (Name $ replicate (length xs) ',') xs }
    | "[" CPats "]"       { foldr (\x y -> PCon (Name "Cons") [x,y]) (PCon (Name "Nil") []) $2 }

LPat : Pat ":" LPat1 { PCon (Name "Cons") [$1,$3] }

LPat1 : Pat ":" LPat1 { PCon (Name "Cons") [$1,$3] }
      | Pat           { $1 } 

Pats : Pat Pats  { $1 : $2 }
     | Pat       { [$1]  }

ZPats : Pats { $1 }
      |      { [] }

CPats : Pat "," CPats { $1 : $3 }
      | Pat           { $1 : [] }
      |               { [] }

Exp : ident ZAtoms "$" Exp            { EVar (Name $1) ($2++[$4]) }
    | "nest" Atom "$" Exp             { ENest $2 $4 } 
    | "text" "$"   Exp                { EText $3 }
    | "group" "$"  Exp                { EGroup $3 }
    | "reify" Atom "$" Exp            { EReify $2 $4 }
    | "not" "$" Exp                   { EPrim (Name "not") [$3] }
    | "if" Exp "then" Exp "else" Exp { EIf $2 $4 $6 }
    | Cond         { $1 }

 
Cond : App "==" App    { EPrim (Name "==") [$1,$3] }
     | App "<=" App    { EPrim (Name "<=") [$1,$3] }
     | App "/=" App    { EPrim (Name "/=") [$1,$3] }
     | App ">=" App    { EPrim (Name ">=") [$1,$3] }
     | App "<"  App    { EPrim (Name "<")  [$1,$3] }
     | App ">"  App    { EPrim (Name ">")  [$1,$3] }
     | ACond "||" Cond { EPrim (Name "||") [$1,$3] }
     | ACond           { $1 }

ACond : App "&&" ACond { EPrim (Name "&&") [$1,$3] }
      | Alt            { $1 }


Alt : Seq "<+" Alt { EAltL $1 $3 }
    | Seq          { $1 } 

Seq : App "<>" Seq  { ESeq $1 $3 }
    | App "<>*" Seq { ESeq $1 (ESeq (EVar (Name "whites")  []) $3) }
    | App "<>+" Seq { ESeq $1 (ESeq (EVar (Name "whites1") []) $3) }
    | App           { $1 } 

App : ident  Atoms       { EVar (Name $1) $2 } 
    | cident Atoms       { ECon (Name $1) $2 }
    | "nest" Atom Atom   { ENest $2 $3 }
    | "text" Atom        { EText $2 } 
    | "group" Atom       { EGroup $2 } 
    | "reify" Atom Atom  { EReify $2 $3 }
    | "not"   Atom       { EPrim (Name "not") [$2] }
    | Atom               { $1 }

Atom : ident       { EVar (Name $1) [] }
     | cident      { ECon (Name $1) [] }
     |  "line"     { ELine }
     | "(" CExps ")" { case $2 of { [] -> ECon (Name "()") []; [x] -> x; xs -> ECon (Name $ replicate (length xs) ',') xs } }
     | number      { EInt $1 } 
     | string      { EString $1 }

Atoms : Atom Atoms { $1 : $2 }
      | Atom       { $1 : [] } 

ZAtoms : Atoms { $1 }
       |       { [] } 

CExps : Exp "," CExps { $1 : $3 }
      | Exp           { $1 : [] }


{
parseError :: [Token] -> a
parseError _ = error "Parse error"

parseProg = pProg . alexScanTokens
parseExp  = pExp  . alexScanTokens
}
