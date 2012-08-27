{
module Parser where 

import Lexer
import Syntax 
}

%name pProg Prog 
%name pExp  Exp 

%tokentype { Token SourceRange  }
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
    "charOf" { Ident _ "charOf" }
    "//"     { Sym _ "//" }
    "<+"     { Sym _ "<+" }
    "("      { Sym _ "("  }
    ")"      { Sym _ ")"  }
    "["      { Sym _ "["  }
    "]"      { Sym _ "]"  }
    ":"      { Sym _ ":"  }
    ","      { Sym _ ","  }
    "$"      { Sym _ "$"  }

    "bij"    { Key _ "bij" }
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

    "_"      { Wild _ }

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

Decl : ident ZPats "=" Exp { Decl (mTE $1 $4) (Name $ str $1) $2 $4 }

Pat : ident               { PVar (mTT $1 $1) (Name $ str $1) } 
    | cident              { PCon (mTT $1 $1) (Name $ str $1) [] }
    | "_"                 { PWild (p $1) }
    | "(" cident Pats ")" { PCon (mTT $1 $4) (Name $ str $2) $3 }
    | "(" LPat ")"        { $2 }
    | "(" CPats ")"       { case $2 of 
                              []  -> PCon (mTT $1 $3) (Name "()") []
                              [x] -> x 
                              xs -> PCon  (mTT $1 $3) (Name $ replicate (length xs) ',') xs }
    | "[" CPats "]"       { foldr (\x y -> PCon (mergeRange (infoP x) (infoP y)) (Name "Cons") [x,y]) (PCon (mTT $1 $3) (Name "Nil") []) $2 }

LPat : Pat ":" LPat1 { PCon (mergeRange (infoP $1) (infoP $3)) (Name "Cons") [$1,$3] }

LPat1 : Pat ":" LPat1 { PCon (mergeRange (infoP $1) (infoP $3)) (Name "Cons") [$1,$3] }
      | Pat           { $1 } 

Pats : Pat Pats  { $1 : $2 }
     | Pat       { [$1]  }

ZPats : Pats { $1 }
      |      { [] }

CPats : Pat "," CPats { $1 : $3 }
      | Pat           { $1 : [] }
      |               { [] }

Exp : ident ZAtoms "$" Exp            { EVar (mTE $1 $4) (Name (str $1)) ($2++[$4]) }
    | "nest" Atom "$" Exp             { ENest (mTE $1 $4) $2 $4 } 
    | "text" "$"   Exp                { EText (mTE $1 $3) $3 }
    | "group" "$"  Exp                { EGroup (mTE $1 $3) $3 }
    | "reify" Atom "$" Exp            { EReify (mTE $1 $4) $2 $4 }
    | "not" "$" Exp                   { EPrim (mTE $1 $3) (Name "not") [$3] }
    | "if" Exp "then" Exp "else" Exp  { EIf (mTE $1 $6) $2 $4 $6 }
    | "bij" ident "$" Exp             { EBij (mTE $1 $4) (Name (str $2)) $4 }
    | Cond         { $1 }

 
Cond : App "==" App    { EPrim (mEE $1 $3) (Name "==") [$1,$3] }
     | App "<=" App    { EPrim (mEE $1 $3) (Name "<=") [$1,$3] }
     | App "/=" App    { EPrim (mEE $1 $3) (Name "/=") [$1,$3] }
     | App ">=" App    { EPrim (mEE $1 $3) (Name ">=") [$1,$3] }
     | App "<"  App    { EPrim (mEE $1 $3) (Name "<")  [$1,$3] }
     | App ">"  App    { EPrim (mEE $1 $3) (Name ">")  [$1,$3] }
     | ACond "||" Cond { EPrim (mEE $1 $3) (Name "||") [$1,$3] }
     | ACond           { $1 }

ACond : App "&&" ACond { EPrim (mEE $1 $3) (Name "&&") [$1,$3] }
      | Alt            { $1 }


Alt : Seq "<+" Alt { EAltL (mEE $1 $3) $1 $3 }
    | Seq          { $1 } 

Seq : App "<>" Seq  { ESeq (mEE $1 $3) $1 $3 }
    | App "<>*" Seq { let i = (mEE $1 $3) in ESeq i $1 (ESeq i (EVar i (Name "whites")  []) $3) }
    | App "<>+" Seq { let i = (mEE $1 $3) in ESeq i $1 (ESeq i (EVar i (Name "whites1") []) $3) }
    | App           { $1 } 

App : ident  Atoms       { EVar (mTE $1 (last $2)) (Name (str $1)) $2 } 
    | cident Atoms       { ECon (mTE $1 $ last $2) (Name (str $1)) $2 }
    | "nest" Atom Atom   { ENest (mTE $1 $3) $2 $3 }
    | "text" Atom        { EText (mTE $1 $2) $2 } 
    | "group" Atom       { EGroup (mTE $1 $2) $2 } 
    | "reify" Atom Atom  { EReify (mTE $1 $3) $2 $3 }
    | "not"   Atom       { EPrim (mTE $1 $2) (Name "not") [$2] }
    | "charOf" ident     { ECharOf (mTT $1 $2) (Name $ str $2) }
    | "bij" ident Atom   { EBij (mTE $1 $3) (Name (str $2)) $3 }
    | Atom               { $1 }

Atom : ident       { EVar (mTT $1 $1) (Name $ str $1) [] }
     | cident      { ECon (mTT $1 $1) (Name $ str $1) [] }
     |  "line"     { ELine (mTT $1 $1) }
     | "(" CExps ")" { case $2 of { [] -> ECon (mTT $1 $3) (Name "()") []
                                  ; [x] -> x
                                  ; xs -> ECon (mTT $1 $3) (Name $ replicate (length xs) ',') xs } }
     | number      { EInt (mTT $1 $1) (num $1) } 
     | string      { EString (mTT $1 $1) (str $1) }

Atoms : Atom Atoms { $1 : $2 }
      | Atom       { $1 : [] } 

ZAtoms : Atoms { $1 }
       |       { [] } 

CExps : Exp "," CExps { $1 : $3 }
      | Exp           { $1 : [] }


{
p :: Token a -> a 
p = infoOf 
num (Number _ n) = n 
str (String _ n) = n 
str (Ident _ n) = n 
str (CIdent _ n) = n 

mEE x y = mergeRange (info x) (info y)
mTE x y = mergeRange (p x) (info y)
mET x y = mergeRange (info x) (p y)
mTT x y = mergeRange (p x) (p y) 

parseError :: [Token SourceRange] -> a
parseError [] = error $ "Parse error at the end" 
parseError (tok@(t:_)) = error $ 
    let r = infoOf t 
    in "Parse Error at : " ++ show r ++ "\n" ++ 
       "            near tokens: " ++ show tok 

parseProg = pProg . alexScanTokens
parseExp  = pExp  . alexScanTokens
}
