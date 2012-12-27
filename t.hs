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
    nil <> ppr 5 x <> nil

ppr i x =
    manyParens (ppr' i x)

ppr' i (One ) =
    text "1"

ppr' i (Minus x y) =
    parensIf (i >= 6) (group
    (ppr 5 x
      <> nest 2 (line' <> text "-" <> space' <> ppr 6 y)))

ppr' i (Div x y) =
    parensIf (i >= 7) (group
    (ppr 6 x
      <> nest 2 (line' <> text "/" <> space' <> ppr 7 y)))

parensIf b x =
    if b then parens x else x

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

parse_pprMain str =
    runParser p_pprMain str

p_pprMain
  = memoize 0 $
    (\x ->
        x) <$>
        ((\() x ->x) <$>
            (p_nil) <*> ((\x () ->x) <$> (p__ppr__C5) <*> (p_nil)))

p___line__
  = memoize 1 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf isSpace) <*> ((U.ignoreU <$> T.text "")
            <|>
            (p___line__)))

p__manyParens__1
  = memoize 2 $
    (\_x0 ->
        _x0) <$>
        ((p__ppr'__C5) <|> (p__parens__26))

p__manyParens__15
  = memoize 3 $
    (\_x14 ->
        _x14) <$>
        ((p__ppr'__C7) <|> (p__parens__22))

p__manyParens__6
  = memoize 4 $
    (\_x5 ->
        _x5) <$>
        ((p__ppr'__C6) <|> (p__parens__23))

p__parensIf__13
  = memoize 5 $
    (\(_x11,_x12) ->
        (_x11,_x12)) <$>
        ((\_x11 _x12 ->(_x11,_x12)) <$>
            (p__ppr__C6) <*> ((\() _x12 ->_x12) <$>
                (p_line') <*> ((\() _x12 ->_x12) <$>
                    (U.ignoreU <$> T.text "/") <*> ((\() _x12 ->_x12) <$>
                        (p_space') <*> (p__ppr__C7)))))

p__parensIf__4
  = memoize 6 $
    (\(_x2,_x3) ->
        (_x2,_x3)) <$>
        ((\_x2 _x3 ->(_x2,_x3)) <$>
            (p__ppr__C5) <*> ((\() _x3 ->_x3) <$>
                (p_line') <*> ((\() _x3 ->_x3) <$>
                    (U.ignoreU <$> T.text "-") <*> ((\() _x3 ->_x3) <$>
                        (p_space') <*> (p__ppr__C6)))))

p__parensIf__9
  = memoize 7 $
    (\(_x7,_x8) ->
        (_x7,_x8)) <$>
        (p__parens__10)

p__parens__10
  = memoize 8 $
    (\(_x7,_x8) ->
        (_x7,_x8)) <$>
        ((\() (_x7,_x8) ->(_x7,_x8)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\(_x7,_x8) () ->(_x7,_x8)) <$>
                ((\() (_x7,_x8) ->(_x7,_x8)) <$>
                    (p_nil) <*> ((\(_x7,_x8) () ->(_x7,_x8)) <$>
                        ((\_x7 _x8 ->(_x7,_x8)) <$>
                            (p__ppr__C5) <*> ((\() _x8 ->_x8) <$>
                                (p_line') <*> ((\() _x8 ->_x8) <$>
                                    (U.ignoreU <$>
                                        T.text "-") <*> ((\() _x8 ->_x8) <$>
                                        (p_space') <*> (p__ppr__C6))))) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__parens__22
  = memoize 9 $
    (\_x14 ->
        _x14) <$>
        ((\() _x14 ->_x14) <$>
            (U.ignoreU <$> T.text "(") <*> ((\_x14 () ->_x14) <$>
                ((\() _x14 ->_x14) <$>
                    (p_nil) <*> ((\_x14 () ->_x14) <$>
                        (p__manyParens__15) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__parens__23
  = memoize 10 $
    (\_x5 ->
        _x5) <$>
        ((\() _x5 ->_x5) <$>
            (U.ignoreU <$> T.text "(") <*> ((\_x5 () ->_x5) <$>
                ((\() _x5 ->_x5) <$>
                    (p_nil) <*> ((\_x5 () ->_x5) <$>
                        (p__manyParens__6) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__parens__26
  = memoize 11 $
    (\_x0 ->
        _x0) <$>
        ((\() _x0 ->_x0) <$>
            (U.ignoreU <$> T.text "(") <*> ((\_x0 () ->_x0) <$>
                ((\() _x0 ->_x0) <$>
                    (p_nil) <*> ((\_x0 () ->_x0) <$>
                        (p__manyParens__1) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__ppr'__C5
  = memoize 12 $
    (\() ->
        One) <$>
        (U.ignoreU <$> T.text "1")
    <|>
    (\(_x2,_x3) ->
        (Minus _x2 _x3)) <$>
        (p__parensIf__4)
    <|>
    (\(_x24,_x25) ->
        (Div _x24 _x25)) <$>
        (p__parensIf__13)

p__ppr'__C6
  = memoize 13 $
    (\() ->
        One) <$>
        (U.ignoreU <$> T.text "1")
    <|>
    (\(_x7,_x8) ->
        (Minus _x7 _x8)) <$>
        (p__parensIf__9)
    <|>
    (\(_x11,_x12) ->
        (Div _x11 _x12)) <$>
        (p__parensIf__13)

p__ppr'__C7
  = memoize 14 $
    (\() ->
        One) <$>
        (U.ignoreU <$> T.text "1")
    <|>
    (\(_x16,_x17) ->
        (Minus _x16 _x17)) <$>
        (p__parensIf__9)
    <|>
    (\(_x18,_x19) ->
        (Div _x18 _x19)) <$>
        ((\() (_x18,_x19) ->(_x18,_x19)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\(_x18,_x19) () ->(_x18,_x19)) <$>
                ((\() (_x18,_x19) ->(_x18,_x19)) <$>
                    (p_nil) <*> ((\(_x18,_x19) () ->(_x18,_x19)) <$>
                        ((\_x18 _x19 ->(_x18,_x19)) <$>
                            (p__ppr__C6) <*> ((\() _x19 ->_x19) <$>
                                (p_line') <*> ((\() _x19 ->_x19) <$>
                                    (U.ignoreU <$>
                                        T.text "/") <*> ((\() _x19 ->_x19) <$>
                                        (p_space') <*> (p__ppr__C7))))) <*> (p_nil))) <*> (U.ignoreU <$>
                    T.text ")")))

p__ppr__C5
  = memoize 15 $
    (\_x0 ->
        _x0) <$>
        (p__manyParens__1)

p__ppr__C6
  = memoize 16 $
    (\_x5 ->
        _x5) <$>
        (p__manyParens__6)

p__ppr__C7
  = memoize 17 $
    (\_x14 ->
        _x14) <$>
        (p__manyParens__15)

p_line'
  = memoize 18 $
    (\() ->
        ()) <$>
        ((p___line__) <|> (U.ignoreU <$> T.text ""))

p_nil
  = memoize 19 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "")
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf isSpace) <*> (p_nil)))

p_space
  = memoize 20 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            ((U.ignoreU <$> T.text " ")
            <|>
            (U.ignoreU <$>
                T.charOf (isSpace `butnot` is ' '))) <*> (p_nil))

p_space'
  = memoize 21 $
    (\() ->
        ()) <$>
        ((p_space) <|> (U.ignoreU <$> T.text ""))
