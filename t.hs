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


ppr x =
    ppr' x <+ text "(" <> whites <> ppr x <> whites <> text ")"

ppr' (Lf ) =
    text "Leaf"

ppr' (Nd x y) =
    group (text "(" <> whites <> ppr x <> line <> ppr y <> text ")")

whites  =
    text "" <+ whites1

whites1  =
    white <> whites

white  =
    text " " <+ text "\n" <+ text "\r" <+ text "\t"

line0  =
    line <+ text ""

parse_ppr str =
    let x = (\_ -> undefined) (ppr x)
    in fmap (map (flip fromDyn x)) (runParser p_ppr str)

p_ppr :: Parser m Int [Dynamic]
p_ppr
  = memoize 0 $
    ((\env -> [(fromJust $ lookup "x"env)]) <$>
        ((assignS ["x"] <$> p_ppr')
        <|>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["x"] <$> p_ppr)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")")))))))

p_ppr' :: Parser m Int [Dynamic]
p_ppr'
  = memoize 1 $
    ((\env -> [toDyn Lf]) <$> (ignore <$> T.text "Leaf"))
    <|>
    ((\env -> [toDyn (Nd (resolve env "_x0") (resolve env "_x1"))]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x0"] <$> p_ppr)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites1)
                                    <*> ((++) <$>
                                            (assignS ["_x1"] <$> p_ppr)
                                            <*> (ignore <$>
                                                    T.text ")")))))))

p_white :: Parser m Int [Dynamic]
p_white
  = memoize 2 $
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
  = memoize 3 $
    ((\env -> []) <$>
        ((ignore <$> T.text "")
        <|>
        (assignS [] <$> p_whites1)))

p_whites1 :: Parser m Int [Dynamic]
p_whites1
  = memoize 4 $
    ((\env -> []) <$>
        ((++) <$> (assignS [] <$> p_white) <*> (assignS [] <$> p_whites)))
