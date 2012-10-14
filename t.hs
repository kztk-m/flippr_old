import Examples.Defs
import Control.Applicative
import Data.Dynamic
import Data.Maybe (fromJust)
import Data.Char

import WadlerPpr hiding (parens, brackets, nil)
import qualified WadlerPpr as W
import TDParser hiding (text, charOf, parsedString)
import qualified TDParser as T (text, charOf, parsedString)
import qualified CharSet as  CS (member, CharSet(..))
import RegularGrammar (re, intersect, union, (\\))

import Util (charOf, (@@), (<+), bij, andalso, orelse, butnot, is, anyChar, none)
import qualified Util as U


ppr x =
    pprRules x

pprRules [] =
    nil

pprRules (r:rs) =
    nil <> pRules r rs <> nil

pRules r' [] =
    pprRule r'

pRules r' (r:rs) =
    pprRule r'
    <> nil <> text ";" <> line' <> pRules r rs

pprRule (Rule f ps e) =
    group
    (var f
      <> space
         <> pprPats ps
            <> space' <> text "=" <> nest 4 (line' <> pprExp e))

pprPats [] =
    text ""

pprPats (p:ps) =
    pPats p ps

pPats p' [] =
    pprPat p'

pPats p' (p:ps) =
    pprPat p' <> space <> pPats p ps

pprPat p =
    manyParens (pprPat_ p)

pprPat_ (PVar x) =
    var x

pprPat_ (PCon c []) =
    con c

pprPat_ (PCon c (p:ps)) =
    parens (con c <> space <> pPats p ps)

pprExp e =
    go 4 e

go i e =
    manyParens (go_ i e)

go_ i (ECon c []) =
    con c

go_ i (ECon c (e:es)) =
    parensIf (i >= 9) (con c
    <> space <> pExps e es)

go_ i (EOp (OAlt ) e1 e2) =
    parensIf (i >= 5) (group
    (go 5 e1
      <> nest 2
         (line'
           <> text "<+" <> space' <> go 4 e2)))

go_ i (EOp (OCat ) e1 e2) =
    parensIf (i >= 6) (group
    (go 6 e1
      <> nest 2 (line' <> text "<>" <> space' <> go 5 e2)))

go_ i (EVar f []) =
    var f

go_ i (EVar f (e:es)) =
    parensIf (i >= 9) (var f <> space <> pExps e es)

pExps e' [] =
    go 9 e'

pExps e' (e:es) =
    go 9 e' <> space <> pExps e es

var f =
    f @@ (re "[a-z_][_a-zA-Z0-9]*'*#ab")

con c =
    c @@ (re "[A-Z][_a-zA-Z0-9]*'*")

parensIf b d =
    if b then parens d else d

manyParens d =
    d <+ parens (manyParens d)

parens d =
    text "(" <> nest 1 (nil <> d <> nil) <> text ")"

space  =
    (text " " <+ charOf (isSpace `butnot` is ' ')) <> nil

nil  =
    text "" <+ charOf isSpace <> nil

line'  =
    line <+ text ""

space'  =
    space <+ text ""

__line__  =
    charOf isSpace <> (text "" <+ __line__)

parse_ppr str =
    runParser p_ppr str

p_ppr
  = memoize 0 $
    (\x ->
        x) <$>
        (p_pprRules)

p___line__
  = memoize 1 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf isSpace) <*> ((U.ignoreU <$> T.text "")
            <|>
            (p___line__)))

p__go__C4
  = memoize 2 $
    (\_x24 ->
        _x24) <$>
        (p__manyParens__25)

p__go__C5
  = memoize 3 $
    (\_x44 ->
        _x44) <$>
        (p__manyParens__45)

p__go___C4
  = memoize 4 $
    (\_x26 ->
        (ECon _x26 [])) <$>
        (p____reg0)
    <|>
    (\(_x27,_x28,_x29) ->
        (ECon _x27 (_x28 : _x29))) <$>
        ((\_x27 (_x28,_x29) ->(_x27,_x28,_x29)) <$>
            (p____reg0) <*> ((\() (_x28,_x29) ->(_x28,_x29)) <$>
                (p_space) <*> (p_pExps)))
    <|>
    (\(_x90,_x91) ->
        (EOp OAlt _x90 _x91)) <$>
        ((\_x90 _x91 ->(_x90,_x91)) <$>
            (p__go__C5) <*> ((\() _x91 ->_x91) <$>
                (p_line') <*> ((\() _x91 ->_x91) <$>
                    (U.ignoreU <$> T.text "<+") <*> ((\() _x91 ->_x91) <$>
                        (p_space') <*> (p__go__C4)))))
    <|>
    (\(_x93,_x94) ->
        (EOp OCat _x93 _x94)) <$>
        (p__parensIf__54)
    <|>
    (\_x95 ->
        (EVar _x95 [])) <$>
        (p____reg104)
    <|>
    (\(_x96,_x97,_x98) ->
        (EVar _x96 (_x97 : _x98))) <$>
        ((\_x96 (_x97,_x98) ->(_x96,_x97,_x98)) <$>
            (p____reg104) <*> ((\() (_x97,_x98) ->(_x97,_x98)) <$>
                (p_space) <*> (p_pExps)))

p__go___C5
  = memoize 5 $
    (\_x46 ->
        (ECon _x46 [])) <$>
        (p____reg0)
    <|>
    (\(_x47,_x48,_x49) ->
        (ECon _x47 (_x48 : _x49))) <$>
        ((\_x47 (_x48,_x49) ->(_x47,_x48,_x49)) <$>
            (p____reg0) <*> ((\() (_x48,_x49) ->(_x48,_x49)) <$>
                (p_space) <*> (p_pExps)))
    <|>
    (\(_x50,_x51) ->
        (EOp OAlt _x50 _x51)) <$>
        (p__parensIf__42)
    <|>
    (\(_x52,_x53) ->
        (EOp OCat _x52 _x53)) <$>
        (p__parensIf__54)
    <|>
    (\_x73 ->
        (EVar _x73 [])) <$>
        (p____reg104)
    <|>
    (\(_x74,_x75,_x76) ->
        (EVar _x74 (_x75 : _x76))) <$>
        ((\_x74 (_x75,_x76) ->(_x74,_x75,_x76)) <$>
            (p____reg104) <*> ((\() (_x75,_x76) ->(_x75,_x76)) <$>
                (p_space) <*> (p_pExps)))

p__go___C6
  = memoize 6 $
    (\_x57 ->
        (ECon _x57 [])) <$>
        (p____reg0)
    <|>
    (\(_x58,_x59,_x60) ->
        (ECon _x58 (_x59 : _x60))) <$>
        ((\_x58 (_x59,_x60) ->(_x58,_x59,_x60)) <$>
            (p____reg0) <*> ((\() (_x59,_x60) ->(_x59,_x60)) <$>
                (p_space) <*> (p_pExps)))
    <|>
    (\(_x61,_x62) ->
        (EOp OAlt _x61 _x62)) <$>
        (p__parensIf__42)
    <|>
    (\(_x63,_x64) ->
        (EOp OCat _x63 _x64)) <$>
        ((\() (_x63,_x64) ->(_x63,_x64)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\(_x63,_x64) () ->(_x63,_x64)) <$>
                ((\() (_x63,_x64) ->(_x63,_x64)) <$>
                    (p_nil) <*> ((\(_x63,_x64) () ->(_x63,_x64)) <$>
                        ((\_x63 _x64 ->(_x63,_x64)) <$>
                            (p__manyParens__56) <*> ((\() _x64 ->_x64) <$>
                                (p_line') <*> ((\() _x64 ->_x64) <$>
                                    (U.ignoreU <$>
                                        T.text "<>") <*> ((\() _x64 ->_x64) <$>
                                        (p_space') <*> (p__go__C5))))) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))
    <|>
    (\_x67 ->
        (EVar _x67 [])) <$>
        (p____reg104)
    <|>
    (\(_x68,_x69,_x70) ->
        (EVar _x68 (_x69 : _x70))) <$>
        ((\_x68 (_x69,_x70) ->(_x68,_x69,_x70)) <$>
            (p____reg104) <*> ((\() (_x69,_x70) ->(_x69,_x70)) <$>
                (p_space) <*> (p_pExps)))

p__go___C9
  = memoize 7 $
    (\_x34 ->
        (ECon _x34 [])) <$>
        (p____reg0)
    <|>
    (\(_x35,_x36,_x37) ->
        (ECon _x35 (_x36 : _x37))) <$>
        ((\() (_x35,_x36,_x37) ->(_x35,_x36,_x37)) <$>
            (U.ignoreU <$>
                T.text "(") <*> ((\(_x35,_x36,_x37) () ->(_x35,_x36,_x37)) <$>
                ((\() (_x35,_x36,_x37) ->(_x35,_x36,_x37)) <$>
                    (p_nil) <*> ((\(_x35,_x36,_x37) () ->(_x35,_x36,_x37)) <$>
                        ((\_x35 (_x36,_x37) ->(_x35,_x36,_x37)) <$>
                            (p____reg0) <*> ((\() (_x36,_x37) ->(_x36,_x37)) <$>
                                (p_space) <*> (p_pExps))) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))
    <|>
    (\(_x40,_x41) ->
        (EOp OAlt _x40 _x41)) <$>
        (p__parensIf__42)
    <|>
    (\(_x78,_x79) ->
        (EOp OCat _x78 _x79)) <$>
        ((\() (_x78,_x79) ->(_x78,_x79)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\(_x78,_x79) () ->(_x78,_x79)) <$>
                ((\() (_x78,_x79) ->(_x78,_x79)) <$>
                    (p_nil) <*> ((\(_x78,_x79) () ->(_x78,_x79)) <$>
                        ((\_x78 _x79 ->(_x78,_x79)) <$>
                            (p__manyParens__56) <*> ((\() _x79 ->_x79) <$>
                                (p_line') <*> ((\() _x79 ->_x79) <$>
                                    (U.ignoreU <$>
                                        T.text "<>") <*> ((\() _x79 ->_x79) <$>
                                        (p_space') <*> (p__go__C5))))) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))
    <|>
    (\_x80 ->
        (EVar _x80 [])) <$>
        (p____reg104)
    <|>
    (\(_x81,_x82,_x83) ->
        (EVar _x81 (_x82 : _x83))) <$>
        ((\() (_x81,_x82,_x83) ->(_x81,_x82,_x83)) <$>
            (U.ignoreU <$>
                T.text "(") <*> ((\(_x81,_x82,_x83) () ->(_x81,_x82,_x83)) <$>
                ((\() (_x81,_x82,_x83) ->(_x81,_x82,_x83)) <$>
                    (p_nil) <*> ((\(_x81,_x82,_x83) () ->(_x81,_x82,_x83)) <$>
                        ((\_x81 (_x82,_x83) ->(_x81,_x82,_x83)) <$>
                            (p____reg104) <*> ((\() (_x82,_x83) ->(_x82,_x83)) <$>
                                (p_space) <*> (p_pExps))) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__manyParens__11
  = memoize 8 $
    (\_x10 ->
        _x10) <$>
        ((p_pprPat_) <|> (p__parens__19))

p__manyParens__25
  = memoize 9 $
    (\_x24 ->
        _x24) <$>
        ((p__go___C4) <|> (p__parens__99))

p__manyParens__33
  = memoize 10 $
    (\_x32 ->
        _x32) <$>
        ((p__go___C9) <|> (p__parens__86))

p__manyParens__45
  = memoize 11 $
    (\_x44 ->
        _x44) <$>
        ((p__go___C5) <|> (p__parens__77))

p__manyParens__56
  = memoize 12 $
    (\_x55 ->
        _x55) <$>
        ((p__go___C6) <|> (p__parens__72))

p__parensIf__42
  = memoize 13 $
    (\(_x40,_x41) ->
        (_x40,_x41)) <$>
        (p__parens__43)

p__parensIf__54
  = memoize 14 $
    (\(_x52,_x53) ->
        (_x52,_x53)) <$>
        ((\_x52 _x53 ->(_x52,_x53)) <$>
            (p__manyParens__56) <*> ((\() _x53 ->_x53) <$>
                (p_line') <*> ((\() _x53 ->_x53) <$>
                    (U.ignoreU <$> T.text "<>") <*> ((\() _x53 ->_x53) <$>
                        (p_space') <*> (p__go__C5)))))

p__parens__19
  = memoize 15 $
    (\_x10 ->
        _x10) <$>
        ((\() _x10 ->_x10) <$>
            (U.ignoreU <$> T.text "(") <*> ((\_x10 () ->_x10) <$>
                ((\() _x10 ->_x10) <$>
                    (p_nil) <*> ((\_x10 () ->_x10) <$>
                        (p__manyParens__11) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__parens__43
  = memoize 16 $
    (\(_x40,_x41) ->
        (_x40,_x41)) <$>
        ((\() (_x40,_x41) ->(_x40,_x41)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\(_x40,_x41) () ->(_x40,_x41)) <$>
                ((\() (_x40,_x41) ->(_x40,_x41)) <$>
                    (p_nil) <*> ((\(_x40,_x41) () ->(_x40,_x41)) <$>
                        ((\_x40 _x41 ->(_x40,_x41)) <$>
                            (p__go__C5) <*> ((\() _x41 ->_x41) <$>
                                (p_line') <*> ((\() _x41 ->_x41) <$>
                                    (U.ignoreU <$>
                                        T.text "<+") <*> ((\() _x41 ->_x41) <$>
                                        (p_space') <*> (p__go__C4))))) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__parens__72
  = memoize 17 $
    (\_x55 ->
        _x55) <$>
        ((\() _x55 ->_x55) <$>
            (U.ignoreU <$> T.text "(") <*> ((\_x55 () ->_x55) <$>
                ((\() _x55 ->_x55) <$>
                    (p_nil) <*> ((\_x55 () ->_x55) <$>
                        (p__manyParens__56) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__parens__77
  = memoize 18 $
    (\_x44 ->
        _x44) <$>
        ((\() _x44 ->_x44) <$>
            (U.ignoreU <$> T.text "(") <*> ((\_x44 () ->_x44) <$>
                ((\() _x44 ->_x44) <$>
                    (p_nil) <*> ((\_x44 () ->_x44) <$>
                        (p__manyParens__45) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__parens__86
  = memoize 19 $
    (\_x32 ->
        _x32) <$>
        ((\() _x32 ->_x32) <$>
            (U.ignoreU <$> T.text "(") <*> ((\_x32 () ->_x32) <$>
                ((\() _x32 ->_x32) <$>
                    (p_nil) <*> ((\_x32 () ->_x32) <$>
                        (p__manyParens__33) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__parens__99
  = memoize 20 $
    (\_x24 ->
        _x24) <$>
        ((\() _x24 ->_x24) <$>
            (U.ignoreU <$> T.text "(") <*> ((\_x24 () ->_x24) <$>
                ((\() _x24 ->_x24) <$>
                    (p_nil) <*> ((\_x24 () ->_x24) <$>
                        (p__manyParens__25) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p_line'
  = memoize 21 $
    (\() ->
        ()) <$>
        ((p___line__) <|> (U.ignoreU <$> T.text ""))

p_nil
  = memoize 22 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "")
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf isSpace) <*> (p_nil)))

p_pExps
  = memoize 23 $
    (\_x31 ->
        (_x31,[])) <$>
        (p__manyParens__33)
    <|>
    (\(_x87,_x88,_x89) ->
        (_x87,(_x88 : _x89))) <$>
        ((\_x87 (_x88,_x89) ->(_x87,_x88,_x89)) <$>
            (p__manyParens__33) <*> ((\() (_x88,_x89) ->(_x88,_x89)) <$>
                (p_space) <*> (p_pExps)))

p_pPats
  = memoize 24 $
    (\_x9 ->
        (_x9,[])) <$>
        (p__manyParens__11)
    <|>
    (\(_x20,_x21,_x22) ->
        (_x20,(_x21 : _x22))) <$>
        ((\_x20 (_x21,_x22) ->(_x20,_x21,_x22)) <$>
            (p__manyParens__11) <*> ((\() (_x21,_x22) ->(_x21,_x22)) <$>
                (p_space) <*> (p_pPats)))

p_pRules
  = memoize 25 $
    (\_x2 ->
        (_x2,[])) <$>
        (p_pprRule)
    <|>
    (\(_x100,_x101,_x102) ->
        (_x100,(_x101 : _x102))) <$>
        ((\_x100 (_x101,_x102) ->(_x100,_x101,_x102)) <$>
            (p_pprRule) <*> ((\() (_x101,_x102) ->(_x101,_x102)) <$>
                (p_nil) <*> ((\() (_x101,_x102) ->(_x101,_x102)) <$>
                    (U.ignoreU <$>
                        T.text ";") <*> ((\() (_x101,_x102) ->(_x101,_x102)) <$>
                        (p_line') <*> (p_pRules)))))

p_pprPat_
  = memoize 26 $
    (\_x12 ->
        (PVar _x12)) <$>
        (p____reg104)
    <|>
    (\_x13 ->
        (PCon _x13 [])) <$>
        (p____reg0)
    <|>
    (\(_x15,_x16,_x17) ->
        (PCon _x15 (_x16 : _x17))) <$>
        ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
            (U.ignoreU <$>
                T.text "(") <*> ((\(_x15,_x16,_x17) () ->(_x15,_x16,_x17)) <$>
                ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
                    (p_nil) <*> ((\(_x15,_x16,_x17) () ->(_x15,_x16,_x17)) <$>
                        ((\_x15 (_x16,_x17) ->(_x15,_x16,_x17)) <$>
                            (p____reg0) <*> ((\() (_x16,_x17) ->(_x16,_x17)) <$>
                                (p_space) <*> (p_pPats))) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p_pprPats
  = memoize 27 $
    (\() ->
        []) <$>
        (U.ignoreU <$> T.text "")
    <|>
    (\(_x7,_x8) ->
        (_x7 : _x8)) <$>
        (p_pPats)

p_pprRule
  = memoize 28 $
    (\(_x3,_x4,_x5) ->
        (Rule _x3 _x4 _x5)) <$>
        ((\_x3 (_x4,_x5) ->(_x3,_x4,_x5)) <$>
            (p____reg104) <*> ((\() (_x4,_x5) ->(_x4,_x5)) <$>
                (p_space) <*> ((\_x4 _x5 ->(_x4,_x5)) <$>
                    (p_pprPats) <*> ((\() _x5 ->_x5) <$>
                        (p_space') <*> ((\() _x5 ->_x5) <$>
                            (U.ignoreU <$> T.text "=") <*> ((\() _x5 ->_x5) <$>
                                (p_line') <*> (p__go__C4)))))))

p_pprRules
  = memoize 29 $
    (\() ->
        []) <$>
        (p_nil)
    <|>
    (\(_x0,_x1) ->
        (_x0 : _x1)) <$>
        ((\() (_x0,_x1) ->(_x0,_x1)) <$>
            (p_nil) <*> ((\(_x0,_x1) () ->(_x0,_x1)) <$>
                (p_pRules) <*> (p_nil)))

p_space
  = memoize 30 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            ((U.ignoreU <$> T.text " ")
            <|>
            (U.ignoreU <$>
                T.charOf (isSpace `butnot` is ' '))) <*> (p_nil))

p_space'
  = memoize 31 $
    (\() ->
        ()) <$>
        ((p_space) <|> (U.ignoreU <$> T.text ""))

p____reg104
  = memoize 32 $
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "ab" {- a -}))) <*> p____reg106)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "_`b{" {- _b-z -}))) <*> p____reg105)

p____reg105
  = memoize 33 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:A[_`a{" {- 0-9A-Z_a-z -}))) <*> p____reg107)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(" {- ' -}))) <*> p____reg109)

p____reg106
  = memoize 34 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "bc" {- b -}))) <*> p____reg108)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:A[_`abc{" {- 0-9A-Z_ac-z -}))) <*> p____reg107)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(" {- ' -}))) <*> p____reg109)

p____reg107
  = memoize 35 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:A[_`a{" {- 0-9A-Z_a-z -}))) <*> p____reg107)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(" {- ' -}))) <*> p____reg109)

p____reg108
  = memoize 36 $
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:A[_`a{" {- 0-9A-Z_a-z -}))) <*> p____reg107)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(" {- ' -}))) <*> p____reg109)

p____reg109
  = memoize 37 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(" {- ' -}))) <*> p____reg109)

p____reg0
  = memoize 38 $
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "A[" {- A-Z -}))) <*> p____reg1)

p____reg1
  = memoize 39 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:A[_`a{" {- 0-9A-Z_a-z -}))) <*> p____reg2)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(" {- ' -}))) <*> p____reg3)

p____reg2
  = memoize 40 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:A[_`a{" {- 0-9A-Z_a-z -}))) <*> p____reg2)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(" {- ' -}))) <*> p____reg3)

p____reg3
  = memoize 41 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(" {- ' -}))) <*> p____reg3)
