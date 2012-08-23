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
    | "[" CPats "]"       { foldr (\x y -> PCon (Name "Cons") [x,y]) (PCon (Name "Nil") []) $2 }

LPat : Pat ":" LPat { PCon (Name "Cons") [$1,$3] }
     | Pat          { $1 } 

Pats : Pat Pats  { $1 : $2 }
     | Pat       { [$1]  }

ZPats : Pats { $1 }
      |      { [] }

CPats : Pat "," CPats { $1 : $3 }
      | Pat           { $1 : [] }
      |               { [] }


Exp : ident "$" Exp        { EVar (Name $1) [$3] }
    | "nest" Atom "$" Exp  { ENest $2 $4 } 
    | "text" "$"   Exp     { EText $3 }
    | "group" "$"  Exp     { EGroup $3 }
    | "reify" Atom "$" Exp { EReify $2 $4 }
    | Alt          { $1 }

Alt : Seq "<+" Alt { EAltL $1 $3 }
    | Seq          { $1 } 

Seq : App "<>" Seq  { ESeq $1 $3 }
    | App "<>*" Seq { ESeq $1 (ESeq (EVar (Name "whites")  []) $3) }
    | App "<>+" Seq { ESeq $1 (ESeq (EVar (Name "whites1") []) $3) }
    | App           { $1 } 

App : ident  Atoms       { EVar (Name $1) $2 } 
    | "nest" Atom Atom   { ENest $2 $3 }
    | "text" Atom        { EText $2 } 
    | "group" Atom       { EGroup $2 } 
    | "reify" Atom Atom  { EReify $2 $3 }
    | Atom               { $1 }

Atom : ident       { EVar (Name $1) [] }
     |  "line"     { ELine }
     | "(" Exp ")" { $2 }
     | number      { EInt $1 } 
     | string      { EString $1 }

Atoms : Atom Atoms { $1 : $2 }
      | Atom       { $1 : [] } 

Val : AppVal ":" Val { VCon (Name "Cons") [$1,$3] }
    | AppVal         { $1 } 

AppVal : cident Vals { VCon (Name $1) $2 } 
       | AVal        { $1 }

AVal : cident      { VCon (Name $1) [] }
     | "(" Val ")" { $2 } 
     | "[" CVals "]" { foldr (\x y -> VCon (Name "Cons") [x,y]) (VCon (Name "Nil") []) $2 }

Vals : AVal Vals { $1 : $2 }
     | AVal      { $1 : [] } 

CVals : Val "," CVals { $1 : $3 }
      | Val           { $1 : [] }
      |               { [] }

{
parseError :: [Token] -> a
parseError _ = error "Parse error"

parseProg = pProg . alexScanTokens
parseVal  = pVal  . alexScanTokens
parseExp  = pExp  . alexScanTokens
}
