{
module Parser where 

import Lexer
import Syntax 
}

%name pProg Prog 
%name pExp  Exp 

%tokentype { Token (Int,Int,Int) }
%error     { parseError }

%token 
    ";"      { Semi _ } 
    "="      { Sym _ "="  }
    "<>"     { Sym _ "<>" }
    "<>*"    { Sym _ "<>*" }
    "<>+"    { Sym _ "<>+" }
    "group"  { Ident _ "group" }
    "line"   { Ident _ "line" }
    "nest"   { Ident _ "nest" }
    "text"   { Ident _ "text" } 
    "reify"  { Ident _ "reify" }
    "//"     { Sym _ "//" }
    "<+"     { Sym _ "<+" }
    "("      { Sym _ "("  }
    ")"      { Sym _ ")"  }
    "["      { Sym _ "["  }
    "]"      { Sym _ "]"  }
    ":"      { Sym _ ":"  }
    ","      { Sym _ ","  }
    "$"      { Sym _ "$"  }
    "if"     { Key _ "if" }
    "then"   { Key _ "then" }
    "else"   { Key _ "else" }

    "<="     { Sym _ "<=" }
    ">="     { Sym _ ">=" }
    "<"      { Sym _ "<"  }
    ">"      { Sym _ ">"  }
    "=="     { Sym _ "==" }
    "/="     { Sym _ "/=" }

    "&&"     { Sym _ "&&" }
    "||"     { Sym _ "||" }
    "not"    { Ident _ "not" }

    ident    { Ident  _ _ } 
    cident   { CIdent _ _ }
    string   { String _ _ }
    number   { Number _ _ }

%%

Prog : Decl Semi Prog  { $1 : $3 }
     | Decl            { $1 : [] }
     |                 {   []    }

Semi : ";" Semi {()}
     | ";"      {()}

Decl : ident ZPats "=" Exp { Decl (p $1, snd $ info $4) (Name $ str $1) $2 $4 }

Pat : ident               { PVar (p $1,p $1) (Name $ str $1) } 
    | cident              { PCon (p $1,p $1) (Name $ str $1) [] }
    | "(" cident Pats ")" { PCon (p $1,p $4) (Name $ str $2) $3 }
    | "(" LPat ")"        { $2 }
    | "(" CPats ")"       { case $2 of 
                              []  -> PCon (p $1, p $3) (Name "()") []
                              [x] -> x 
                              xs -> PCon  (p $1, p $3) (Name $ replicate (length xs) ',') xs }
    | "[" CPats "]"       { foldr (\x y -> PCon (fst $ infoP x, snd $ infoP y) (Name "Cons") [x,y]) (PCon (p $1, p $3) (Name "Nil") []) $2 }

LPat : Pat ":" LPat1 { PCon (fst $ infoP $1, snd $ infoP $3) (Name "Cons") [$1,$3] }

LPat1 : Pat ":" LPat1 { PCon (fst $ infoP $1, snd $ infoP $3) (Name "Cons") [$1,$3] }
      | Pat           { $1 } 

Pats : Pat Pats  { $1 : $2 }
     | Pat       { [$1]  }

ZPats : Pats { $1 }
      |      { [] }

CPats : Pat "," CPats { $1 : $3 }
      | Pat           { $1 : [] }
      |               { [] }

Exp : ident ZAtoms "$" Exp            { EVar (p $1, snd $ info $4) (Name (str $1)) ($2++[$4]) }
    | "nest" Atom "$" Exp             { ENest (p $1, snd $ info $4) $2 $4 } 
    | "text" "$"   Exp                { EText (p $1, snd $ info $3) $3 }
    | "group" "$"  Exp                { EGroup (p $1, snd $ info $3) $3 }
    | "reify" Atom "$" Exp            { EReify (p $1, snd $ info $4) $2 $4 }
    | "not" "$" Exp                   { EPrim (p $1, snd $ info $3) (Name "not") [$3] }
    | "if" Exp "then" Exp "else" Exp { EIf (p $1, snd $ info $6) $2 $4 $6 }
    | Cond         { $1 }

 
Cond : App "==" App    { EPrim (fst $ info $1, snd $ info $3) (Name "==") [$1,$3] }
     | App "<=" App    { EPrim (fst $ info $1, snd $ info $3) (Name "<=") [$1,$3] }
     | App "/=" App    { EPrim (fst $ info $1, snd $ info $3) (Name "/=") [$1,$3] }
     | App ">=" App    { EPrim (fst $ info $1, snd $ info $3) (Name ">=") [$1,$3] }
     | App "<"  App    { EPrim (fst $ info $1, snd $ info $3) (Name "<")  [$1,$3] }
     | App ">"  App    { EPrim (fst $ info $1, snd $ info $3) (Name ">")  [$1,$3] }
     | ACond "||" Cond { EPrim (fst $ info $1, snd $ info $3) (Name "||") [$1,$3] }
     | ACond           { $1 }

ACond : App "&&" ACond { EPrim (fst $ info $1, snd $ info $3) (Name "&&") [$1,$3] }
      | Alt            { $1 }


Alt : Seq "<+" Alt { EAltL (fst $ info $1, snd $ info $3) $1 $3 }
    | Seq          { $1 } 

Seq : App "<>" Seq  { ESeq (fst $ info $1, snd $ info $3) $1 $3 }
    | App "<>*" Seq { let i = (fst $ info $1, snd $ info $3) in ESeq i $1 (ESeq i (EVar i (Name "whites")  []) $3) }
    | App "<>+" Seq { let i = (fst $ info $1, snd $ info $3) in ESeq i $1 (ESeq i (EVar i (Name "whites1") []) $3) }
    | App           { $1 } 

App : ident  Atoms       { EVar (p $1, snd $ info $ last $2) (Name (str $1)) $2 } 
    | cident Atoms       { ECon (p $1, snd $ info $ last $2) (Name (str $1)) $2 }
    | "nest" Atom Atom   { ENest (p $1, snd $ info $3) $2 $3 }
    | "text" Atom        { EText (p $1, snd $ info $2) $2 } 
    | "group" Atom       { EGroup (p $1, snd $ info $2) $2 } 
    | "reify" Atom Atom  { EReify (p $1, snd $ info $3) $2 $3 }
    | "not"   Atom       { EPrim (p $1, snd $ info $2) (Name "not") [$2] }
    | Atom               { $1 }

Atom : ident       { EVar (p $1, p $1) (Name $ str $1) [] }
     | cident      { ECon (p $1, p $1) (Name $ str $1) [] }
     |  "line"     { ELine (p $1, p $1) }
     | "(" CExps ")" { case $2 of { [] -> ECon (p $1, p $3) (Name "()") []
                                  ; [x] -> x
                                  ; xs -> ECon (p $1, p $3) (Name $ replicate (length xs) ',') xs } }
     | number      { EInt (p $1, p $1) (num $1) } 
     | string      { EString (p $1, p $1) (str $1) }

Atoms : Atom Atoms { $1 : $2 }
      | Atom       { $1 : [] } 

ZAtoms : Atoms { $1 }
       |       { [] } 

CExps : Exp "," CExps { $1 : $3 }
      | Exp           { $1 : [] }


{
p :: Token a -> a 
p = positionOf 
num (Number _ n) = n 
str (String _ n) = n 
str (Ident _ n) = n 
str (CIdent _ n) = n 

parseError :: [Token (Int,Int,Int)] -> a
parseError [] = error $ "Parse error at the end" 
parseError (tok@(t:_)) = error $ 
    let (_,l,c) = positionOf t 
    in "Parse Error at Line: " ++ show l ++ " Column: " ++ show c ++ "\n" ++
       "            near tokens: " ++ show tok 

parseProg = pProg . alexScanTokens
parseExp  = pExp  . alexScanTokens
}
