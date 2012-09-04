import Examples.Defs
import Control.Applicative
import Data.Dynamic
import Data.Maybe (fromJust)
import Data.Char

import WadlerPpr hiding (parens, brackets, nil)
import qualified WadlerPpr as W
import TDParser hiding (text, charOf, parsedString)
import qualified TDParser as T (text, charOf, parsedString)

import Util (charOf, (@@), (<+), bij, andalso, orelse, butnot, is, anyChar, none)
import qualified Util as U


pprMain [] =
    cspaces

pprMain (s:x) =
    cspaces <> p s x <> cspaces

p s [] =
    pprInt s

p s (a:x) =
    pprInt s <> cspaces <> p a x

pprInt s =
    bij a2i s @@ numbers

cspaces  =
    text "" <+ (comment <+ space) <> cspaces

comment  =
    lineComment <+ blockComment

lineComment  =
    text "--" <> nbstring

nbstring  =
    text "" <+ charOf (anyChar `butnot` is '\n') <> nbstring

blockComment  =
    text "{-" <> blockCommentP <> text "-}"

blockCommentP  =
    text ""
    <+
    charOf (anyChar `butnot` (is '{' `orelse` is '-')) <> blockCommentP
    <+
    charOf (is '{') <> charOf (anyChar `butnot` is '-') <> blockCommentP
    <+
    charOf (is '-') <> charOf (anyChar `butnot` is '}') <> blockCommentP
    <+
    text "{-" <> blockCommentP <> text "-}" <> blockCommentP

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

p_blockComment
  = memoize 0 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.text "{-") <*> ((\() () ->()) <$>
                (p_blockCommentP) <*> (U.ignoreU <$>
                    T.text "-}")))

p_blockCommentP
  = memoize 1 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "")
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$>
                T.charOf (anyChar `butnot` (is '{' `orelse` is '-'))) <*> (p_blockCommentP))
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf (is '{')) <*> ((\() () ->()) <$>
                (U.ignoreU <$>
                    T.charOf (anyChar `butnot` is '-')) <*> (p_blockCommentP)))
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf (is '-')) <*> ((\() () ->()) <$>
                (U.ignoreU <$>
                    T.charOf (anyChar `butnot` is '}')) <*> (p_blockCommentP)))
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.text "{-") <*> ((\() () ->()) <$>
                (p_blockCommentP) <*> ((\() () ->()) <$>
                    (U.ignoreU <$>
                        T.text "-}") <*> (p_blockCommentP)))))

p_comment
  = memoize 2 $
    (\() ->
        ()) <$>
        ((p_lineComment) <|> (p_blockComment))

p_cspaces
  = memoize 3 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "")
        <|>
        ((\() () ->()) <$>
            ((p_comment) <|> (p_space)) <*> (p_cspaces)))

p_lineComment
  = memoize 4 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.text "--") <*> (p_nbstring))

p_nbstring
  = memoize 5 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "")
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$>
                T.charOf (anyChar `butnot` is '\n')) <*> (p_nbstring)))

p_nil
  = memoize 6 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.text "")

p_numbers
  = memoize 7 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf isNumber) <*> ((p_nil)
            <|>
            (p_numbers)))

p_p
  = memoize 8 $
    (\_x0 ->
        (_x0,[])) <$>
        (U.inv a2i <$> (T.parsedString (p_numbers)))
    <|>
    (\(_x2,_x3,_x4) ->
        (_x2,(_x3 : _x4))) <$>
        ((\_x2 (_x3,_x4) ->(_x2,_x3,_x4)) <$>
            (U.inv a2i <$>
                (T.parsedString (p_numbers))) <*> ((\() (_x3,_x4) ->(_x3,_x4)) <$>
                (p_cspaces) <*> (p_p)))

p_pprMain
  = memoize 9 $
    (\() ->
        []) <$>
        (p_cspaces)
    <|>
    (\(s,x) ->
        (s : x)) <$>
        ((\() (s,x) ->(s,x)) <$>
            (p_cspaces) <*> ((\(s,x) () ->(s,x)) <$>
                (p_p) <*> (p_cspaces)))

p_space
  = memoize 10 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.charOf isSpace)
