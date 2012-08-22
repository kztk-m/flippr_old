{
module Parser where 

import Lexer
import Syntax 
}

%name pProg Prog 
%name pVal  Val
%name pExp  Exp 

%tokentype { Token }
%error     { parseError }

%token 
    ";"      { Semi } 
    "="      { Sym "="  }
    "<>"     { Sym "<>" }
    "group"  { Ident "group" }
    "line"   { Ident "line" }
    "nest"   { Ident "nest" }
    "text"   { Ident "text" } 
    "//"     { Sym "//" }
    "("      { Sym "("  }
    ")"      { Sym ")"  }
    ident    { Ident $$ } 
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
    | "(" Pat ")"         { $2 } 

Pats : Pat Pats  { $1:$2 }
     | Pat       { [$1]  }

ZPats : Pats { $1 }
      |      { [] }

Exp : Seq "//" Exp { EAltL $1 $3 }
    | Seq          { $1 } 

Seq : App "<>" Seq { ESeq $1 $3 }
    | App          { $1 } 

App : ident  Atoms     { EVar (Name $1) $2 } 
    | "nest" Atom Atom { ENest $2 $3 }
    | "text" Atom      { EText $2 } 
    | "group" Atom     { EGroup $2 } 
    | Atom             { $1 }

Atom : ident       { EVar (Name $1) [] }
     |  "line"     { ELine }
     | "(" Exp ")" { $2 }
     | number      { EInt $1 } 
     | string      { EString $1 }

Atoms : Atom Atoms { $1 : $2 }
      | Atom       { $1 : [] } 




Val : cident Vals { VCon (Name $1) $2 } 
    | AVal        { $1 }

AVal : cident      { VCon (Name $1) [] }
     | "(" Val ")" { $2 } 

Vals : AVal Vals { $1 : $2 }
     | AVal      { $1 : [] } 

{
parseError :: [Token] -> a
parseError _ = error "Parse error"

parseProg = pProg . alexScanTokens
parseVal  = pVal  . alexScanTokens
parseExp  = pExp  . alexScanTokens
}
