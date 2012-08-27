import Examples.Defs
import Control.Applicative
import Data.Dynamic
import Data.Maybe (fromJust)
import Data.Char

import WadlerPpr hiding (parens, brackets, nil)
import qualified WadlerPpr as W
import TDParser hiding (text, charOf, parsedString)
import qualified TDParser as T (text, charOf, parsedString)

import Util (charOf, reify, (<+),bij)
import qualified Util as U


pprMain x =
    whites <> ppr 0 R x <> whites

ppr i d x =
    manyParens (ppr' i d x)

ppr' i d (ExVar _ x) =
    reify alphabets x

ppr' i d (ExInt _ x) =
    reify numbers (bij a2i x)

ppr' i d (ExLet _ x e1 e2) =
    parensIf (d == L) (group
    (text "let"
      <> whites1
         <> (reify alphabets x)
            <> whites
               <> text "="
                  <> whites
                     <> ppr 0 R e1
                        <> line
                           <> text "in"
                              <> whites1
                                 <> nest 3
                                    (ppr 0 R e2)))

ppr' i d (ExSub _ e1 e2) =
    parensIf (i >= 1) (group
    (ppr 0 L e1 <> line0 <> text "-" <> whites1' <> ppr 1 R e2))

parensIf b d =
    if b then parens d else d

nil  =
    text ""

whites  =
    nil <+ whites1

whites1  =
    white <> whites

whites1'  =
    whites1 <+ nil

white  =
    charOf isSpace

line0  =
    line <+ nil

parens d =
    text "(" <> whites <> d <> whites <> text ")"

manyParens d =
    d <+ parens (manyParens d)

brackets d =
    text "[" <> whites <> d <> whites <> text "]"

braces d =
    text "{" <> whites <> d <> whites <> text "}"

angles d =
    text "<" <> whites <> d <> whites <> text ">"

numbers  =
    charOf isNumber <> (nil <+ numbers)

alphabets  =
    charOf isAlpha <> (nil <+ alphabets)

parse_pprMain str =
    runParser p_pprMain str

p__manyParens__1
  = memoize 0 $
    (\_x0 ->
        _x0) <$>
        ((p__ppr'__C0_CR) <|> (p__parens__35))

p__manyParens__12
  = memoize 1 $
    (\_x11 ->
        _x11) <$>
        ((p__ppr'__C0_CL) <|> (p__parens__22))

p__manyParens__24
  = memoize 2 $
    (\_x23 ->
        _x23) <$>
        ((p__ppr'__C1_CR) <|> (p__parens__34))

p__parens__22
  = memoize 3 $
    (\_x11 ->
        _x11) <$>
        ((\() _x11 ->_x11) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x11 ->_x11) <$>
                (p_whites) <*> ((\_x11 () ->_x11) <$>
                    (p__manyParens__12) <*> ((\() () ->()) <$>
                        (p_whites) <*> (U.ignoreU <$>
                            T.text ")")))))

p__parens__34
  = memoize 4 $
    (\_x23 ->
        _x23) <$>
        ((\() _x23 ->_x23) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x23 ->_x23) <$>
                (p_whites) <*> ((\_x23 () ->_x23) <$>
                    (p__manyParens__24) <*> ((\() () ->()) <$>
                        (p_whites) <*> (U.ignoreU <$>
                            T.text ")")))))

p__parens__35
  = memoize 5 $
    (\_x0 ->
        _x0) <$>
        ((\() _x0 ->_x0) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x0 ->_x0) <$>
                (p_whites) <*> ((\_x0 () ->_x0) <$>
                    (p__manyParens__1) <*> ((\() () ->()) <$>
                        (p_whites) <*> (U.ignoreU <$>
                            T.text ")")))))

p__ppr'__C0_CL
  = memoize 6 $
    (\__startPos _x13 __endPos ->
        (ExVar (__startPos,__endPos) _x13)) <$>
        currentPosition 
        <*> (T.parsedString (p_alphabets)) 
        <*> currentPosition
    <|>
    (\__startPos _x14 __endPos ->
        (ExInt (__startPos,__endPos) _x14)) <$>
        currentPosition 
        <*> (U.inv a2i <$> (T.parsedString (p_numbers))) 
        <*> currentPosition
    <|>
    (\__startPos (_x15,_x16,_x17) __endPos ->
        (ExLet (__startPos,__endPos) _x15 _x16 _x17)) <$>
        currentPosition 
        <*> ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
            (U.ignoreU <$>
                T.text "(") <*> ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
                (p_whites) <*> ((\(_x15,_x16,_x17) () ->(_x15,_x16,_x17)) <$>
                    ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
                        (U.ignoreU <$>
                            T.text "let") <*> ((\() (_x15,_x16,_x17) ->(_x15,_x16,_x17)) <$>
                            (p_whites1) <*> ((\_x15 (_x16,_x17) ->(_x15,_x16,_x17)) <$>
                                (T.parsedString (p_alphabets)) <*> ((\() (_x16,_x17) ->(_x16,_x17)) <$>
                                    (p_whites) <*> ((\() (_x16,_x17) ->(_x16,_x17)) <$>
                                        (U.ignoreU <$>
                                            T.text "=") <*> ((\() (_x16,_x17) ->(_x16,_x17)) <$>
                                            (p_whites) <*> ((\_x16 _x17 ->(_x16,_x17)) <$>
                                                (p__manyParens__1) <*> ((\() _x17 ->_x17) <$>
                                                    (p_whites1) <*> ((\() _x17 ->_x17) <$>
                                                        (U.ignoreU <$>
                                                            T.text "in") <*> ((\() _x17 ->_x17) <$>
                                                            (p_whites1) <*> (p__manyParens__1))))))))))) <*> ((\() () ->()) <$>
                        (p_whites) <*> (U.ignoreU <$> T.text ")"))))) 
        <*> currentPosition
    <|>
    (\__startPos (_x20,_x21) __endPos ->
        (ExSub (__startPos,__endPos) _x20 _x21)) <$>
        currentPosition 
        <*> ((\_x20 _x21 ->(_x20,_x21)) <$>
            (p__manyParens__12) <*> ((\() _x21 ->_x21) <$>
                (p_line0) <*> ((\() _x21 ->_x21) <$>
                    (U.ignoreU <$> T.text "-") <*> ((\() _x21 ->_x21) <$>
                        (p_whites1') <*> (p__manyParens__24))))) 
        <*> currentPosition

p__ppr'__C0_CR
  = memoize 7 $
    (\__startPos _x2 __endPos ->
        (ExVar (__startPos,__endPos) _x2)) <$>
        currentPosition 
        <*> (T.parsedString (p_alphabets)) 
        <*> currentPosition
    <|>
    (\__startPos _x3 __endPos ->
        (ExInt (__startPos,__endPos) _x3)) <$>
        currentPosition 
        <*> (U.inv a2i <$> (T.parsedString (p_numbers))) 
        <*> currentPosition
    <|>
    (\__startPos (_x4,_x5,_x6) __endPos ->
        (ExLet (__startPos,__endPos) _x4 _x5 _x6)) <$>
        currentPosition 
        <*> ((\() (_x4,_x5,_x6) ->(_x4,_x5,_x6)) <$>
            (U.ignoreU <$>
                T.text "let") <*> ((\() (_x4,_x5,_x6) ->(_x4,_x5,_x6)) <$>
                (p_whites1) <*> ((\_x4 (_x5,_x6) ->(_x4,_x5,_x6)) <$>
                    (T.parsedString (p_alphabets)) <*> ((\() (_x5,_x6) ->(_x5,_x6)) <$>
                        (p_whites) <*> ((\() (_x5,_x6) ->(_x5,_x6)) <$>
                            (U.ignoreU <$>
                                T.text "=") <*> ((\() (_x5,_x6) ->(_x5,_x6)) <$>
                                (p_whites) <*> ((\_x5 _x6 ->(_x5,_x6)) <$>
                                    (p__manyParens__1) <*> ((\() _x6 ->_x6) <$>
                                        (p_whites1) <*> ((\() _x6 ->_x6) <$>
                                            (U.ignoreU <$>
                                                T.text "in") <*> ((\() _x6 ->_x6) <$>
                                                (p_whites1) <*> (p__manyParens__1))))))))))) 
        <*> currentPosition
    <|>
    (\__startPos (_x8,_x9) __endPos ->
        (ExSub (__startPos,__endPos) _x8 _x9)) <$>
        currentPosition 
        <*> ((\_x8 _x9 ->(_x8,_x9)) <$>
            (p__manyParens__12) <*> ((\() _x9 ->_x9) <$>
                (p_line0) <*> ((\() _x9 ->_x9) <$>
                    (U.ignoreU <$> T.text "-") <*> ((\() _x9 ->_x9) <$>
                        (p_whites1') <*> (p__manyParens__24))))) 
        <*> currentPosition

p__ppr'__C1_CR
  = memoize 8 $
    (\__startPos _x25 __endPos ->
        (ExVar (__startPos,__endPos) _x25)) <$>
        currentPosition 
        <*> (T.parsedString (p_alphabets)) 
        <*> currentPosition
    <|>
    (\__startPos _x26 __endPos ->
        (ExInt (__startPos,__endPos) _x26)) <$>
        currentPosition 
        <*> (U.inv a2i <$> (T.parsedString (p_numbers))) 
        <*> currentPosition
    <|>
    (\__startPos (_x27,_x28,_x29) __endPos ->
        (ExLet (__startPos,__endPos) _x27 _x28 _x29)) <$>
        currentPosition 
        <*> ((\() (_x27,_x28,_x29) ->(_x27,_x28,_x29)) <$>
            (U.ignoreU <$>
                T.text "let") <*> ((\() (_x27,_x28,_x29) ->(_x27,_x28,_x29)) <$>
                (p_whites1) <*> ((\_x27 (_x28,_x29) ->(_x27,_x28,_x29)) <$>
                    (T.parsedString (p_alphabets)) <*> ((\() (_x28,_x29) ->(_x28,_x29)) <$>
                        (p_whites) <*> ((\() (_x28,_x29) ->(_x28,_x29)) <$>
                            (U.ignoreU <$>
                                T.text "=") <*> ((\() (_x28,_x29) ->(_x28,_x29)) <$>
                                (p_whites) <*> ((\_x28 _x29 ->(_x28,_x29)) <$>
                                    (p__manyParens__1) <*> ((\() _x29 ->_x29) <$>
                                        (p_whites1) <*> ((\() _x29 ->_x29) <$>
                                            (U.ignoreU <$>
                                                T.text "in") <*> ((\() _x29 ->_x29) <$>
                                                (p_whites1) <*> (p__manyParens__1))))))))))) 
        <*> currentPosition
    <|>
    (\__startPos (_x30,_x31) __endPos ->
        (ExSub (__startPos,__endPos) _x30 _x31)) <$>
        currentPosition 
        <*> ((\() (_x30,_x31) ->(_x30,_x31)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() (_x30,_x31) ->(_x30,_x31)) <$>
                (p_whites) <*> ((\(_x30,_x31) () ->(_x30,_x31)) <$>
                    ((\_x30 _x31 ->(_x30,_x31)) <$>
                        (p__manyParens__12) <*> ((\() _x31 ->_x31) <$>
                            (p_line0) <*> ((\() _x31 ->_x31) <$>
                                (U.ignoreU <$>
                                    T.text "-") <*> ((\() _x31 ->_x31) <$>
                                    (p_whites1') <*> (p__manyParens__24))))) <*> ((\() () ->()) <$>
                        (p_whites) <*> (U.ignoreU <$> T.text ")"))))) 
        <*> currentPosition

p_alphabets
  = memoize 9 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf isAlpha) <*> ((p_nil)
            <|>
            (p_alphabets)))

p_line0
  = memoize 10 $
    (\() ->
        ()) <$>
        ((p_whites1) <|> (p_nil))

p_nil
  = memoize 11 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.text "")

p_numbers
  = memoize 12 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf isNumber) <*> ((p_nil)
            <|>
            (p_numbers)))

p_pprMain
  = memoize 13 $
    (\x ->
        x) <$>
        ((\() x ->x) <$>
            (p_whites) <*> ((\x () ->x) <$>
                (p__manyParens__1) <*> (p_whites)))

p_white
  = memoize 14 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.charOf isSpace)

p_whites
  = memoize 15 $
    (\() ->
        ()) <$>
        ((p_nil) <|> (p_whites1))

p_whites1
  = memoize 16 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$> (p_white) <*> (p_whites))

p_whites1'
  = memoize 17 $
    (\() ->
        ()) <$>
        ((p_whites1) <|> (p_nil))
