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
    ppr_ x <+ text "(" <> nil <> ppr x <> nil <> text ")"

ppr_ (One ) =
    text "1"

ppr_ (Sub e1 e2) =
    group (ppr e1 <> nest 2 (line' <> text "-" <> space' <> pprP e2))

pprP x =
    pprP_ x <+ text "(" <> nil <> pprP x <> nil <> text ")"

pprP_ (One ) =
    text "1"

pprP_ (Sub e1 e2) =
    text "("
    <> nil
       <> group (ppr e1 <> nest 2 (line' <> text "-" <> space' <> pprP e2))
          <> nil <> text ")"

nil  =
    text "" <+ space

space  =
    (text " " <+ text "\n" <+ text "\t" <+ text "\t") <> nil

space'  =
    space <+ text ""

line'  =
    line <+ nil

parens d =
    text "(" <> nil <> d <> nil <> text ")"

manyParens d =
    d <+ parens (manyParens d)

brackets d =
    text "[" <> nil <> d <> nil <> text "]"

braces d =
    text "{" <> nil <> d <> nil <> text "}"

angles d =
    text "<" <> nil <> d <> nil <> text ">"

parse_ppr str =
    runParser p_ppr str

p_ppr
  = memoize 0 $
    (\x ->
        x) <$>
        ((p_ppr_)
        <|>
        ((\() x ->x) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() x ->x) <$>
                (p_nil) <*> ((\x () ->x) <$>
                    (p_ppr) <*> ((\() () ->()) <$>
                        (p_nil) <*> (U.ignoreU <$> T.text ")"))))))

p_line'
  = memoize 1 $
    (\() ->
        ()) <$>
        ((p_space) <|> (p_nil))

p_nil
  = memoize 2 $
    (\() ->
        ()) <$>
        ((U.ignoreU <$> T.text "") <|> (p_space))

p_pprP
  = memoize 3 $
    (\_x2 ->
        _x2) <$>
        ((p_pprP_)
        <|>
        ((\() _x2 ->_x2) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() _x2 ->_x2) <$>
                (p_nil) <*> ((\_x2 () ->_x2) <$>
                    (p_pprP) <*> ((\() () ->()) <$>
                        (p_nil) <*> (U.ignoreU <$> T.text ")"))))))

p_pprP_
  = memoize 4 $
    (\() ->
        One) <$>
        (U.ignoreU <$> T.text "1")
    <|>
    (\(_x3,_x4) ->
        (Sub _x3 _x4)) <$>
        ((\() (_x3,_x4) ->(_x3,_x4)) <$>
            (U.ignoreU <$> T.text "(") <*> ((\() (_x3,_x4) ->(_x3,_x4)) <$>
                (p_nil) <*> ((\(_x3,_x4) () ->(_x3,_x4)) <$>
                    ((\_x3 _x4 ->(_x3,_x4)) <$>
                        (p_ppr) <*> ((\() _x4 ->_x4) <$>
                            (p_line') <*> ((\() _x4 ->_x4) <$>
                                (U.ignoreU <$>
                                    T.text "-") <*> ((\() _x4 ->_x4) <$>
                                    (p_space') <*> (p_pprP))))) <*> ((\() () ->()) <$>
                        (p_nil) <*> (U.ignoreU <$> T.text ")")))))

p_ppr_
  = memoize 5 $
    (\() ->
        One) <$>
        (U.ignoreU <$> T.text "1")
    <|>
    (\(_x0,_x1) ->
        (Sub _x0 _x1)) <$>
        ((\_x0 _x1 ->(_x0,_x1)) <$>
            (p_ppr) <*> ((\() _x1 ->_x1) <$>
                (p_line') <*> ((\() _x1 ->_x1) <$>
                    (U.ignoreU <$> T.text "-") <*> ((\() _x1 ->_x1) <$>
                        (p_space') <*> (p_pprP)))))

p_space
  = memoize 6 $
    (\() ->
        ()) <$>
        ((\() () ->()) <$>
            ((U.ignoreU <$> T.text " ")
            <|>
            (U.ignoreU <$> T.text "\n")
            <|>
            (U.ignoreU <$> T.text "\t")
            <|>
            (U.ignoreU <$> T.text "\t")) <*> (p_nil))

p_space'
  = memoize 7 $
    (\() ->
        ()) <$>
        ((p_space) <|> (U.ignoreU <$> T.text ""))
