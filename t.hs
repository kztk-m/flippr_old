import Examples.Defs
import Control.Applicative
import Data.Dynamic
import Data.Maybe (fromJust)
import Data.Char

import WadlerPpr hiding (parens, brackets)
import qualified WadlerPpr as W
import TDParser hiding (text, charOf, parsedString)
import qualified TDParser as T (text, charOf, parsedString)


assign :: Typeable a => String -> a -> [(String,Dynamic)]
assign  x  s  = [(x,toDyn s)]

assignS :: [String] -> [Dynamic] -> [(String,Dynamic)]
assignS xs ts = zip xs ts

ignore _ = []

resolve env x = fromJust $ fromDynamic $ fromJust $ lookup x env

charOf f = text $ (:[]) $ head $ filter f [ minBound :: Char .. minBound :: Char ]

reify _ x = text x

infixr 5 <+
x <+ y = x


pprMain x =
    ppr 0 x

ppr i x =
    parenses (ppr' i x)

ppr' i (One ) =
    text "1"

ppr' i (Zero ) =
    text "0"

ppr' i (Var x) =
    reify ident x

ppr' i (Minus x y) =
    ifParens (i >= 1) (group
    (ppr 0 x <> line0 <> text "-" <> line0 <> ppr 1 y))

ppr' i (Div x y) =
    ifParens (i >= 2) (group
    (ppr 1 x <> line0 <> text "/" <> line0 <> ppr 2 y))

ident  =
    charOf isAlpha <> alphaNums

alphaNums  =
    text "" <+ charOf isAlphaNum <> alphaNums

parens d =
    text "(" <> whites <> d <> whites <> text ")"

parenses d =
    d <+ parens (parenses d)

ifParens b x =
    if b then parens x else x

whites  =
    text "" <+ whites1

whites1  =
    white <> whites

white  =
    text " " <+ text "\n" <+ text "\r" <+ text "\t"

line0  =
    line <+ text ""

parse_pprMain str =
    let x = (\_ -> undefined) (pprMain x)
    in fmap (map (flip fromDyn x)) (runParser p_pprMain str)

p__parens__25 :: Parser m Int [Dynamic]
p__parens__25
  = memoize 0 $
    ((\env -> [(fromJust $ lookup "_x16"env)]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x16"] <$> p__parenses__17)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__parens__26 :: Parser m Int [Dynamic]
p__parens__26
  = memoize 1 $
    ((\env -> [(fromJust $ lookup "_x6"env)]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x6"] <$> p__parenses__7)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__parens__29 :: Parser m Int [Dynamic]
p__parens__29
  = memoize 2 $
    ((\env -> [(fromJust $ lookup "_x0"env)]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x0"] <$> p__parenses__1)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__parenses__1 :: Parser m Int [Dynamic]
p__parenses__1
  = memoize 3 $
    ((\env -> [(fromJust $ lookup "_x0"env)]) <$>
        ((assignS ["_x0"] <$> p__ppr'__C0)
        <|>
        (assignS ["_x0"] <$>
            p__parens__29)))

p__parenses__17 :: Parser m Int [Dynamic]
p__parenses__17
  = memoize 4 $
    ((\env -> [(fromJust $ lookup "_x16"env)]) <$>
        ((assignS ["_x16"] <$> p__ppr'__C2)
        <|>
        (assignS ["_x16"] <$>
            p__parens__25)))

p__parenses__7 :: Parser m Int [Dynamic]
p__parenses__7
  = memoize 5 $
    ((\env -> [(fromJust $ lookup "_x6"env)]) <$>
        ((assignS ["_x6"] <$> p__ppr'__C1)
        <|>
        (assignS ["_x6"] <$>
            p__parens__26)))

p__ppr'__C0 :: Parser m Int [Dynamic]
p__ppr'__C0
  = memoize 6 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Var (resolve env "_x2"))]) <$>
        (assign "_x2" <$> T.parsedString (assignS [] <$> p_ident)))
    <|>
    ((\env -> [toDyn (Minus (resolve env "_x3") (resolve env "_x4"))]) <$>
        ((++) <$>
            (assignS ["_x3"] <$> p__parenses__1)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "-")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x4"] <$>
                                            p__parenses__7))))))
    <|>
    ((\env -> [toDyn (Div (resolve env "_x27") (resolve env "_x28"))]) <$>
        ((++) <$>
            (assignS ["_x27"] <$> p__parenses__7)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "/")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x28"] <$>
                                            p__parenses__17))))))

p__ppr'__C1 :: Parser m Int [Dynamic]
p__ppr'__C1
  = memoize 7 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Var (resolve env "_x8"))]) <$>
        (assign "_x8" <$> T.parsedString (assignS [] <$> p_ident)))
    <|>
    ((\env -> [toDyn (Minus (resolve env "_x9") (resolve env "_x10"))]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            ((++) <$>
                                (assignS ["_x9"] <$> p__parenses__1)
                                <*> ((++) <$>
                                        (assignS [] <$> p_line0)
                                        <*> ((++) <$>
                                                (ignore <$> T.text "-")
                                                <*> ((++) <$>
                                                        (assignS [] <$> p_line0)
                                                        <*> (assignS ["_x10"] <$>
                                                                p__parenses__7)))))
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$> T.text ")"))))))
    <|>
    ((\env -> [toDyn (Div (resolve env "_x13") (resolve env "_x14"))]) <$>
        ((++) <$>
            (assignS ["_x13"] <$> p__parenses__7)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "/")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x14"] <$>
                                            p__parenses__17))))))

p__ppr'__C2 :: Parser m Int [Dynamic]
p__ppr'__C2
  = memoize 8 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Var (resolve env "_x18"))]) <$>
        (assign "_x18" <$> T.parsedString (assignS [] <$> p_ident)))
    <|>
    ((\env -> [toDyn (Minus (resolve env "_x19") (resolve env "_x20"))]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            ((++) <$>
                                (assignS ["_x19"] <$> p__parenses__1)
                                <*> ((++) <$>
                                        (assignS [] <$> p_line0)
                                        <*> ((++) <$>
                                                (ignore <$> T.text "-")
                                                <*> ((++) <$>
                                                        (assignS [] <$> p_line0)
                                                        <*> (assignS ["_x20"] <$>
                                                                p__parenses__7)))))
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$> T.text ")"))))))
    <|>
    ((\env -> [toDyn (Div (resolve env "_x21") (resolve env "_x22"))]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            ((++) <$>
                                (assignS ["_x21"] <$> p__parenses__7)
                                <*> ((++) <$>
                                        (assignS [] <$> p_line0)
                                        <*> ((++) <$>
                                                (ignore <$> T.text "/")
                                                <*> ((++) <$>
                                                        (assignS [] <$> p_line0)
                                                        <*> (assignS ["_x22"] <$>
                                                                p__parenses__17)))))
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p_alphaNums :: Parser m Int [Dynamic]
p_alphaNums
  = memoize 9 $
    ((\env -> []) <$>
        ((ignore <$> T.text "")
        <|>
        ((++) <$>
            (ignore <$> T.charOf isAlphaNum)
            <*> (assignS [] <$>
                    p_alphaNums))))

p_ident :: Parser m Int [Dynamic]
p_ident
  = memoize 10 $
    ((\env -> []) <$>
        ((++) <$>
            (ignore <$> T.charOf isAlpha)
            <*> (assignS [] <$>
                    p_alphaNums)))

p_line0 :: Parser m Int [Dynamic]
p_line0
  = memoize 11 $
    ((\env -> []) <$>
        ((assignS [] <$> p_whites1)
        <|>
        (ignore <$> T.text "")))

p_pprMain :: Parser m Int [Dynamic]
p_pprMain
  = memoize 12 $
    ((\env -> [(fromJust $ lookup "x"env)]) <$>
        (assignS ["x"] <$> p__parenses__1))

p_white :: Parser m Int [Dynamic]
p_white
  = memoize 13 $
    ((\env -> []) <$>
        ((ignore <$> T.text " ")
        <|>
        (ignore <$> T.text "\n")
        <|>
        (ignore <$> T.text "\r")
        <|>
        (ignore <$> T.text "\t")))

p_whites :: Parser m Int [Dynamic]
p_whites
  = memoize 14 $
    ((\env -> []) <$>
        ((ignore <$> T.text "")
        <|>
        (assignS [] <$> p_whites1)))

p_whites1 :: Parser m Int [Dynamic]
p_whites1
  = memoize 15 $
    ((\env -> []) <$>
        ((++) <$> (assignS [] <$> p_white) <*> (assignS [] <$> p_whites)))
