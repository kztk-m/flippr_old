import Examples.Defs
import Control.Applicative
import Data.Dynamic
import Data.Maybe (fromJust)

import WadlerPpr
import TDParser hiding (text)
import qualified TDParser as T (text)


assign :: Typeable a => String -> a -> [(String,Dynamic)]
assign  x  s  = [(x,toDyn s)]

assignS :: [String] -> [Dynamic] -> [(String,Dynamic)]
assignS xs ts = zip xs ts

ignore _ = []

resolve env x = fromJust $ fromDynamic $ fromJust $ lookup x env

infixr 5 //
x // y = x


parse_ppr str =
    let x = (\_ -> undefined) (ppr x)
    in fmap (map (flip fromDyn x)) (runParser p_ppr str)

p_line0 :: Parser m Int [Dynamic]
p_line0
  = memoize 0 $
    ((\env -> []) <$> ((assignS [] <$> p_whites1) <|> (ignore <$> T.text "")))
    <|>
    empty

p_ppr :: Parser m Int [Dynamic]
p_ppr
  = memoize 1 $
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
                                    <*> (ignore <$> T.text ")")))))))
    <|>
    empty

p_ppr' :: Parser m Int [Dynamic]
p_ppr'
  = memoize 2 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Add (resolve env "x") (resolve env "y"))]) <$>
        ((++) <$>
            (assignS ["x"] <$> p_ppr)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "+")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["y"] <$> p_ppr))))))
    <|>
    empty

p_white :: Parser m Int [Dynamic]
p_white
  = memoize 3 $
    ((\env -> []) <$>
        ((ignore <$> T.text " ")
        <|>
        (ignore <$> T.text "\n")
        <|>
        (ignore <$> T.text "\r") <|> (ignore <$> T.text "\t")))
    <|>
    empty

p_whites :: Parser m Int [Dynamic]
p_whites
  = memoize 4 $
    ((\env -> []) <$> ((ignore <$> T.text "") <|> (assignS [] <$> p_whites1)))
    <|>
    empty

p_whites1 :: Parser m Int [Dynamic]
p_whites1
  = memoize 5 $
    ((\env -> []) <$>
        ((++) <$> (assignS [] <$> p_white) <*> (assignS [] <$> p_whites)))
    <|>
    empty

ppr x = ppr' x // text "(" <> whites <> ppr x <> whites <> text ")";
ppr' One  = text "1" ;
ppr' Zero = text "0" ;
ppr' (Add   x y) = group ( ppr x <> line0 <> text "+" <> line0 <> ppr y);

line0 = line // text "" ; 
;
whites  = text "" // whites1;
whites1 = white <> whites;
white = text " " // text "\n" // text "\r" // text "\t";

