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
    lineComment <+ blockCommentGen "{-" "-}"

lineComment  =
    text "--" <> nbstring

nbstring  =
    text ""
    <+
    charOf (anyChar `butnot` is '\n') <> nbstring

blockCommentGen open close =
    text open
    <> blockCommentIn open close <> text close

blockCommentIn open close =
    text ""
    <+
    safeChar open close <> blockCommentIn open close
    <+
    notStarting open <> blockCommentIn open close
    <+
    notStarting close <> blockCommentIn open close
    <+
    text open
    <> blockCommentIn open close
       <> text close <> blockCommentIn open close

safeChar (o:os) (c:cs) =
    charOf (anyChar `butnot` (is o `orelse` is c))

notStarting (c:[]) =
    charOf (anyChar `butnot` is c)

notStarting (c:(d:ds)) =
    charOf (is c) <> notStartingWork d ds

notStartingWork c [] =
    charOf (anyChar `butnot` is c)

notStartingWork c (d:ds) =
    charOf (anyChar `butnot` is c)
    <+
    charOf (is c) <> notStartingWork d ds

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
    (\() ->
        []) <$>
        (p_cspaces)
    <|>
    (\(s,x) ->
        (s : x)) <$>
        ((\() (s,x) ->(s,x)) <$>
            (p_cspaces) <*> ((\(s,x) () ->(s,x)) <$>
                (p_p) <*> (p_cspaces)))

p__blockCommentGen__0
  = memoize 1 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.text "{-") <*> ((\() () ->()) <$>
                (p__blockCommentIn__1) <*> (U.ignoreU <$>
                    T.text "-}")))

p__blockCommentIn__1
  = memoize 2 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "")
        <|>
        ((\() () ->()) <$> (p__safeChar__2) <*> (p__blockCommentIn__1))
        <|>
        ((\() () ->()) <$> (p__notStarting__3) <*> (p__blockCommentIn__1))
        <|>
        ((\() () ->()) <$> (p__notStarting__5) <*> (p__blockCommentIn__1))
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.text "{-") <*> ((\() () ->()) <$>
                (p__blockCommentIn__1) <*> ((\() () ->()) <$>
                    (U.ignoreU <$>
                        T.text "-}") <*> (p__blockCommentIn__1)))))

p__notStartingWork__4
  = memoize 3 $
    (\() ->
        ()) <$>
        (U.ignoreU <$>
            T.charOf (anyChar `butnot` is '-'))

p__notStartingWork__6
  = memoize 4 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.charOf (anyChar `butnot` is '}'))

p__notStarting__3
  = memoize 5 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$>
                T.charOf (is '{')) <*> (p__notStartingWork__4))

p__notStarting__5
  = memoize 6 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$>
                T.charOf (is '-')) <*> (p__notStartingWork__6))

p__safeChar__2
  = memoize 7 $
    (\() ->
        ()) <$>
        (U.ignoreU <$>
            T.charOf (anyChar `butnot` (is '{' `orelse` is '-')))

p_comment
  = memoize 8 $
    (\() ->
        ()) <$>
        ((p_lineComment) <|> (p__blockCommentGen__0))

p_cspaces
  = memoize 9 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "")
        <|>
        ((\() () ->()) <$>
            ((p_comment) <|> (p_space)) <*> (p_cspaces)))

p_lineComment
  = memoize 10 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.text "--") <*> (p_nbstring))

p_nbstring
  = memoize 11 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "")
        <|>
        ((\() () ->()) <$>
            (U.ignoreU <$>
                T.charOf (anyChar `butnot` is '\n')) <*> (p_nbstring)))

p_nil
  = memoize 12 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.text "")

p_numbers
  = memoize 13 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            (U.ignoreU <$> T.charOf isNumber) <*> ((p_nil)
            <|>
            (p_numbers)))

p_p
  = memoize 14 $
    (\_x7 ->
        (_x7,[])) <$>
        (U.inv a2i <$> (T.parsedString (p_numbers)))
    <|>
    (\(_x10,_x11,_x9) ->
        (_x9,(_x10 : _x11))) <$>
        ((\_x9 (_x10,_x11) ->(_x10,_x11,_x9)) <$>
            (U.inv a2i <$>
                (T.parsedString (p_numbers))) <*> ((\() (_x10,_x11) ->(_x10,_x11)) <$>
                (p_cspaces) <*> (p_p)))

p_space
  = memoize 15 $
    (\() ->
        ()) <$>
        (U.ignoreU <$> T.charOf isSpace)
