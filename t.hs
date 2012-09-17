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
    spaces <> ppr 0 x <> spaces

ppr i x =
    manyParens (ppr' i x)

ppr' i (One ) =
    text "1"

ppr' i (Zero ) =
    text "0"

ppr' i (Minus x y) =
    parensIf (i >= 1) (group
    (ppr 0 x <> line0 <> text "-" <> line0 <> ppr 1 y))

ppr' i (Div x y) =
    parensIf (i >= 2) (group
    (ppr 1 x <> line0 <> text "/" <> line0 <> ppr 2 y))

parensIf b x =
    if b then parens x else x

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
        ((p__ppr'__C0) <|> (p__parens__26))

p__manyParens__15
  = memoize 2 $
    (\_x14 ->
        _x14) <$>
        ((p__ppr'__C2) <|> (p__parens__22))

p__manyParens__6
  = memoize 3 $
    (\_x5 ->
        _x5) <$>
        ((p__ppr'__C1) <|> (p__parens__23))

p__parens__22
  = memoize 4 $
    (\_x14 ->
        _x14) <$>
        ((\() _x14 ->_x14) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x14 ->_x14) <$>
                (p_spaces) <*> ((\_x14 () ->_x14) <$>
                    (p__manyParens__15) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$>
                            T.text ")")))))

p__parens__23
  = memoize 5 $
    (\_x5 ->
        _x5) <$>
        ((\() _x5 ->_x5) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x5 ->_x5) <$>
                (p_spaces) <*> ((\_x5 () ->_x5) <$>
                    (p__manyParens__6) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$>
                            T.text ")")))))

p__parens__26
  = memoize 6 $
    (\_x0 ->
        _x0) <$>
        ((\() _x0 ->_x0) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x0 ->_x0) <$>
                (p_spaces) <*> ((\_x0 () ->_x0) <$>
                    (p__manyParens__1) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$>
                            T.text ")")))))

p__ppr'__C0
  = memoize 7 $
    (\() ->
        One) <$>
        (U.ignoreU <$> T.text "1")
    <|>
    (\() ->
        Zero) <$>
        (U.ignoreU <$> T.text "0")
    <|>
    (\(_x2,_x3) ->
        (Minus _x2 _x3)) <$>
        ((\_x2 _x3 ->(_x2,_x3)) <$>
            (p__manyParens__1) <*> ((\() _x3 ->_x3) <$>
                (p_line0) <*> ((\() _x3 ->_x3) <$>
                    (U.ignoreU <$> T.text "-") <*> ((\() _x3 ->_x3) <$>
                        (p_line0) <*> (p__manyParens__6)))))
    <|>
    (\(_x24,_x25) ->
        (Div _x24 _x25)) <$>
        ((\_x24 _x25 ->(_x24,_x25)) <$>
            (p__manyParens__6) <*> ((\() _x25 ->_x25) <$>
                (p_line0) <*> ((\() _x25 ->_x25) <$>
                    (U.ignoreU <$> T.text "/") <*> ((\() _x25 ->_x25) <$>
                        (p_line0) <*> (p__manyParens__15)))))

p__ppr'__C1
  = memoize 8 $
    (\() ->
        One) <$>
        (U.ignoreU <$> T.text "1")
    <|>
    (\() ->
        Zero) <$>
        (U.ignoreU <$> T.text "0")
    <|>
    (\(_x7,_x8) ->
        (Minus _x7 _x8)) <$>
        ((\() (_x7,_x8) ->(_x7,_x8)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() (_x7,_x8) ->(_x7,_x8)) <$>
                (p_spaces) <*> ((\(_x7,_x8) () ->(_x7,_x8)) <$>
                    ((\_x7 _x8 ->(_x7,_x8)) <$>
                        (p__manyParens__1) <*> ((\() _x8 ->_x8) <$>
                            (p_line0) <*> ((\() _x8 ->_x8) <$>
                                (U.ignoreU <$>
                                    T.text "-") <*> ((\() _x8 ->_x8) <$>
                                    (p_line0) <*> (p__manyParens__6))))) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$> T.text ")")))))
    <|>
    (\(_x11,_x12) ->
        (Div _x11 _x12)) <$>
        ((\_x11 _x12 ->(_x11,_x12)) <$>
            (p__manyParens__6) <*> ((\() _x12 ->_x12) <$>
                (p_line0) <*> ((\() _x12 ->_x12) <$>
                    (U.ignoreU <$> T.text "/") <*> ((\() _x12 ->_x12) <$>
                        (p_line0) <*> (p__manyParens__15)))))

p__ppr'__C2
  = memoize 9 $
    (\() ->
        One) <$>
        (U.ignoreU <$> T.text "1")
    <|>
    (\() ->
        Zero) <$>
        (U.ignoreU <$> T.text "0")
    <|>
    (\(_x16,_x17) ->
        (Minus _x16 _x17)) <$>
        ((\() (_x16,_x17) ->(_x16,_x17)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() (_x16,_x17) ->(_x16,_x17)) <$>
                (p_spaces) <*> ((\(_x16,_x17) () ->(_x16,_x17)) <$>
                    ((\_x16 _x17 ->(_x16,_x17)) <$>
                        (p__manyParens__1) <*> ((\() _x17 ->_x17) <$>
                            (p_line0) <*> ((\() _x17 ->_x17) <$>
                                (U.ignoreU <$>
                                    T.text "-") <*> ((\() _x17 ->_x17) <$>
                                    (p_line0) <*> (p__manyParens__6))))) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$> T.text ")")))))
    <|>
    (\(_x18,_x19) ->
        (Div _x18 _x19)) <$>
        ((\() (_x18,_x19) ->(_x18,_x19)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() (_x18,_x19) ->(_x18,_x19)) <$>
                (p_spaces) <*> ((\(_x18,_x19) () ->(_x18,_x19)) <$>
                    ((\_x18 _x19 ->(_x18,_x19)) <$>
                        (p__manyParens__6) <*> ((\() _x19 ->_x19) <$>
                            (p_line0) <*> ((\() _x19 ->_x19) <$>
                                (U.ignoreU <$>
                                    T.text "/") <*> ((\() _x19 ->_x19) <$>
                                    (p_line0) <*> (p__manyParens__15))))) <*> ((\() () ->()) <$>
                        (p_spaces) <*> (U.ignoreU <$> T.text ")")))))

p_line0
  = memoize 10 $
    (\() ->
        ()) <$>
        ((p_spaces1) <|> (p_nil))

p_nil
  = memoize 11 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.text "")

p_space
  = memoize 12 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.charOf isSpace)

p_spaces
  = memoize 13 $
    (\() ->
        ()) <$>
        ((p_nil) <|> (p_spaces1))

p_spaces1
  = memoize 14 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$> (p_space) <*> (p_spaces))
