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


pprMain x =
    spaces <> ppr 0 R x <> spaces

ident  =
    re "[a-z][A-Za-z0-9']*#let#in"

number  =
    re "[0-9]+|0x[0-9a-fA-F]+"

ppr i d x =
    manyParens (ppr' i d x)

ppr' i d (ExVar _ x) =
    x @@ ident

ppr' i d (ExInt _ x) =
    bij i2a x @@ number

ppr' i d (ExLet _ x e1 e2) =
    parensIf (d == L) (group
    (text "let"
      <> spaces1
         <> (x @@ ident)
            <> spaces
               <> text "="
                  <> spaces1
                     <> ppr 0 R e1
                        <> line
                           <> text "in"
                              <> spaces1
                                 <> nest 3
                                    (ppr 0 R e2)))

ppr' i d (ExSub _ e1 e2) =
    parensIf (i >= 1) (group
    (ppr 0 L e1 <> line0 <> text "-" <> spaces1' <> ppr 1 R e2))

parensIf b d =
    if b then parens d else d

nil  =
    text ""

spaces  =
    nil <+ spaces1

spaces1  =
    space <> spaces

spaces1'  =
    spaces1 <+ nil

space  =
    charOf isSpace

line0  =
    line <+ nil

parens d =
    text "(" <> spaces <> d <> spaces <> text ")"

manyParens d =
    d <+ parens (manyParens d)

brackets d =
    text "[" <> spaces <> d <> spaces <> text "]"

braces d =
    text "{" <> spaces <> d <> spaces <> text "}"

angles d =
    text "<" <> spaces <> d <> spaces <> text ">"

numbers  =
    charOf isNumber <> (nil <+ numbers)

alphabets  =
    charOf isAlpha <> (nil <+ alphabets)

parse_pprMain str =
    runParser p_pprMain str

p_pprMain
  = memoize 0 $
    (\x ->
        x) <$>
        ((\() x ->x) <$>
            (p_spaces) <*> ((\x () ->x) <$>
                (p__manyParens__1) <*> (p_spaces)))

p__manyParens__1
  = memoize 1 $
    (\_x0 ->
        _x0) <$>
        ((p__ppr'__C0_CR) <|> (p__parens__35))

p__manyParens__12
  = memoize 2 $
    (\_x11 ->
        _x11) <$>
        ((p__ppr'__C0_CL) <|> (p__parens__22))

p__manyParens__24
  = memoize 3 $
    (\_x23 ->
        _x23) <$>
        ((p__ppr'__C1_CR) <|> (p__parens__34))

p__parens__22
  = memoize 4 $
    (\_x11 ->
        _x11) <$>
        ((\() _x11 ->_x11) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x11 ->_x11) <$>
                (p_spaces) <*> ((\_x11 () ->_x11) <$>
                    (p__manyParens__12) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$>
                            T.text ")")))))

p__parens__34
  = memoize 5 $
    (\_x23 ->
        _x23) <$>
        ((\() _x23 ->_x23) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x23 ->_x23) <$>
                (p_spaces) <*> ((\_x23 () ->_x23) <$>
                    (p__manyParens__24) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$>
                            T.text ")")))))

p__parens__35
  = memoize 6 $
    (\_x0 ->
        _x0) <$>
        ((\() _x0 ->_x0) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x0 ->_x0) <$>
                (p_spaces) <*> ((\_x0 () ->_x0) <$>
                    (p__manyParens__1) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$>
                            T.text ")")))))

p__ppr'__C0_CL
  = memoize 7 $
    (\__startPos _x13 __endPos ->
        (ExVar (__startPos,__endPos) _x13)) <$>
        currentPosition 
        <*> (p_ident) 
        <*> currentPosition
    <|>
    (\__startPos _x14 __endPos ->
        (ExInt (__startPos,__endPos) _x14)) <$>
        currentPosition 
        <*> (U.inv i2a <$> (p_number)) 
        <*> currentPosition
    <|>
    (\__startPos (_x15,_x16,_x17) __endPos ->
        (ExLet (__startPos,__endPos) _x15 _x16 _x17)) <$>
        currentPosition 
        <*> ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
            (U.ignoreU <$>
                T.text "(") <*> ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
                (p_spaces) <*> ((\(_x15,_x16,_x17) () ->(_x15,_x16,_x17)) <$>
                    ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
                        (U.ignoreU <$>
                            T.text "let") <*> ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
                            (p_spaces1) <*> ((\_x15 (_x16,_x17) ->(_x15,_x16,_x17)) <$>
                                (p_ident) <*> ((\() (_x16,_x17) ->(_x16,_x17)) <$>
                                    (p_spaces) <*> ((\() (_x16,_x17) ->(_x16,_x17)) <$>
                                        (U.ignoreU <$>
                                            T.text "=") <*> ((\() (_x16,_x17) ->(_x16,_x17)) <$>
                                            (p_spaces1) <*> ((\_x16 _x17 ->(_x16,_x17)) <$>
                                                (p__manyParens__1) <*> ((\() _x17 ->_x17) <$>
                                                    (p_spaces1) <*> ((\() _x17 ->_x17) <$>
                                                        (U.ignoreU <$>
                                                            T.text "in") <*> ((\() _x17 ->_x17) <$>
                                                            (p_spaces1) <*> (p__manyParens__1))))))))))) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$> T.text ")"))))) 
        <*> currentPosition
    <|>
    (\__startPos (_x20,_x21) __endPos ->
        (ExSub (__startPos,__endPos) _x20 _x21)) <$>
        currentPosition 
        <*> ((\_x20 _x21 ->(_x20,_x21)) <$>
            (p__manyParens__12) <*> ((\() _x21 ->_x21) <$>
                (p_line0) <*> ((\() _x21 ->_x21) <$>
                    (U.ignoreU <$> T.text "-") <*> ((\() _x21 ->_x21) <$>
                        (p_spaces1') <*> (p__manyParens__24))))) 
        <*> currentPosition

p__ppr'__C0_CR
  = memoize 8 $
    (\__startPos _x2 __endPos ->
        (ExVar (__startPos,__endPos) _x2)) <$>
        currentPosition 
        <*> (p_ident) 
        <*> currentPosition
    <|>
    (\__startPos _x3 __endPos ->
        (ExInt (__startPos,__endPos) _x3)) <$>
        currentPosition 
        <*> (U.inv i2a <$> (p_number)) 
        <*> currentPosition
    <|>
    (\__startPos (_x4,_x5,_x6) __endPos ->
        (ExLet (__startPos,__endPos) _x4 _x5 _x6)) <$>
        currentPosition 
        <*> ((\() (_x4,_x5,_x6) ->(_x4,_x5,_x6)) <$>
            (U.ignoreU <$>
                T.text "let") <*> ((\() (_x4,_x5,_x6) ->(_x4,_x5,_x6)) <$>
                (p_spaces1) <*> ((\_x4 (_x5,_x6) ->(_x4,_x5,_x6)) <$>
                    (p_ident) <*> ((\() (_x5,_x6) ->(_x5,_x6)) <$>
                        (p_spaces) <*> ((\() (_x5,_x6) ->(_x5,_x6)) <$>
                            (U.ignoreU <$>
                                T.text "=") <*> ((\() (_x5,_x6) ->(_x5,_x6)) <$>
                                (p_spaces1) <*> ((\_x5 _x6 ->(_x5,_x6)) <$>
                                    (p__manyParens__1) <*> ((\() _x6 ->_x6) <$>
                                        (p_spaces1) <*> ((\() _x6 ->_x6) <$>
                                            (U.ignoreU <$>
                                                T.text "in") <*> ((\() _x6 ->_x6) <$>
                                                (p_spaces1) <*> (p__manyParens__1))))))))))) 
        <*> currentPosition
    <|>
    (\__startPos (_x8,_x9) __endPos ->
        (ExSub (__startPos,__endPos) _x8 _x9)) <$>
        currentPosition 
        <*> ((\_x8 _x9 ->(_x8,_x9)) <$>
            (p__manyParens__12) <*> ((\() _x9 ->_x9) <$>
                (p_line0) <*> ((\() _x9 ->_x9) <$>
                    (U.ignoreU <$> T.text "-") <*> ((\() _x9 ->_x9) <$>
                        (p_spaces1') <*> (p__manyParens__24))))) 
        <*> currentPosition

p__ppr'__C1_CR
  = memoize 9 $
    (\__startPos _x25 __endPos ->
        (ExVar (__startPos,__endPos) _x25)) <$>
        currentPosition 
        <*> (p_ident) 
        <*> currentPosition
    <|>
    (\__startPos _x26 __endPos ->
        (ExInt (__startPos,__endPos) _x26)) <$>
        currentPosition 
        <*> (U.inv i2a <$> (p_number)) 
        <*> currentPosition
    <|>
    (\__startPos (_x27,_x28,_x29) __endPos ->
        (ExLet (__startPos,__endPos) _x27 _x28 _x29)) <$>
        currentPosition 
        <*> ((\() (_x27,_x28,_x29) ->(_x27,_x28,_x29)) <$>
            (U.ignoreU <$>
                T.text "let") <*> ((\() (_x27,_x28,_x29) ->(_x27,_x28,_x29)) <$>
                (p_spaces1) <*> ((\_x27 (_x28,_x29) ->(_x27,_x28,_x29)) <$>
                    (p_ident) <*> ((\() (_x28,_x29) ->(_x28,_x29)) <$>
                        (p_spaces) <*> ((\() (_x28,_x29) ->(_x28,_x29)) <$>
                            (U.ignoreU <$>
                                T.text "=") <*> ((\() (_x28,_x29) ->(_x28,_x29)) <$>
                                (p_spaces1) <*> ((\_x28 _x29 ->(_x28,_x29)) <$>
                                    (p__manyParens__1) <*> ((\() _x29 ->_x29) <$>
                                        (p_spaces1) <*> ((\() _x29 ->_x29) <$>
                                            (U.ignoreU <$>
                                                T.text "in") <*> ((\() _x29 ->_x29) <$>
                                                (p_spaces1) <*> (p__manyParens__1))))))))))) 
        <*> currentPosition
    <|>
    (\__startPos (_x30,_x31) __endPos ->
        (ExSub (__startPos,__endPos) _x30 _x31)) <$>
        currentPosition 
        <*> ((\() (_x30,_x31) ->(_x30,_x31)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() (_x30,_x31) ->(_x30,_x31)) <$>
                (p_spaces) <*> ((\(_x30,_x31) () ->(_x30,_x31)) <$>
                    ((\_x30 _x31 ->(_x30,_x31)) <$>
                        (p__manyParens__12) <*> ((\() _x31 ->_x31) <$>
                            (p_line0) <*> ((\() _x31 ->_x31) <$>
                                (U.ignoreU <$>
                                    T.text "-") <*> ((\() _x31 ->_x31) <$>
                                    (p_spaces1') <*> (p__manyParens__24))))) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$> T.text ")"))))) 
        <*> currentPosition

p_ident
  = memoize 10 $
    p____reg0

p_line0
  = memoize 11 $
    (\() ->
        ()) <$>
        ((p_spaces1) <|> (p_nil))

p_nil
  = memoize 12 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.text "")

p_number
  = memoize 13 $
    p____reg114

p_space
  = memoize 14 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.charOf isSpace)

p_spaces
  = memoize 15 $
    (\() ->
        ()) <$>
        ((p_nil) <|> (p_spaces1))

p_spaces1
  = memoize 16 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$> (p_space) <*> (p_spaces))

p_spaces1'
  = memoize 17 $
    (\() ->
        ()) <$>
        ((p_spaces1) <|> (p_nil))

p____reg108
  = memoize 18 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:" {- 0-9 -}))) <*> p____reg110)

p____reg109
  = memoize 19 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "xy" {- x -}))) <*> p____reg111)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:" {- 0-9 -}))) <*> p____reg110)

p____reg110
  = memoize 20 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:" {- 0-9 -}))) <*> p____reg110)

p____reg111
  = memoize 21 $
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:AGag" {- 0-9A-Fa-f -}))) <*> p____reg112)

p____reg112
  = memoize 22 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:AGag" {- 0-9A-Fa-f -}))) <*> p____reg113)

p____reg113
  = memoize 23 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "0:AGag" {- 0-9A-Fa-f -}))) <*> p____reg113)

p____reg114
  = memoize 24 $
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "1:" {- 1-9 -}))) <*> p____reg108)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "01" {- 0 -}))) <*> p____reg109)

p____reg0
  = memoize 25 $
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "lm" {- l -}))) <*> p____reg3)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "ij" {- i -}))) <*> p____reg2)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "aijlm{" {- a-hj-km-z -}))) <*> p____reg1)

p____reg1
  = memoize 26 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(0:A[a{" {- '0-9A-Za-z -}))) <*> p____reg4)

p____reg2
  = memoize 27 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "no" {- n -}))) <*> p____reg5)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(0:A[ano{" {- '0-9A-Za-mo-z -}))) <*> p____reg4)

p____reg3
  = memoize 28 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "ef" {- e -}))) <*> p____reg6)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(0:A[aef{" {- '0-9A-Za-df-z -}))) <*> p____reg4)

p____reg4
  = memoize 29 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(0:A[a{" {- '0-9A-Za-z -}))) <*> p____reg4)

p____reg5
  = memoize 30 $
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(0:A[a{" {- '0-9A-Za-z -}))) <*> p____reg4)

p____reg6
  = memoize 31 $
    ((\_ -> []) <$> T.text "")
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "tu" {- t -}))) <*> p____reg7)
    <|>
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(0:A[atu{" {- '0-9A-Za-su-z -}))) <*> p____reg4)

p____reg7
  = memoize 32 $
    ((++) <$>
        ((:[]) <$>
            T.charOf (flip CS.member (CS.CharSet "'(0:A[a{" {- '0-9A-Za-z -}))) <*> p____reg4)
