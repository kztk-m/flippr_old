import Examples.Defs
import Control.Applicative
import Data.Dynamic
import Data.Maybe (fromJust)

import WadlerPpr hiding (parens, brackets)
import TDParser hiding (text)
import qualified TDParser as T (text)


assign :: Typeable a => String -> a -> [(String,Dynamic)]
assign  x  s  = [(x,toDyn s)]

assignS :: [String] -> [Dynamic] -> [(String,Dynamic)]
assignS xs ts = zip xs ts

ignore _ = []

resolve env x = fromJust $ fromDynamic $ fromJust $ lookup x env

infixr 5 <+
x <+ y = x


pprMain x =
    ppr 0 R x

parens d =
    text "(" <> whites <> d <> whites <> text ")"

parenses d =
    d <+ parens (parenses d)

ifParens b x =
    if b then parens x else x

ppr i d x =
    parenses (ppr' i d x)

ppr' i d (One ) =
    text "1"

ppr' i d (Zero ) =
    text "0"

ppr' i d (Minus x y) =
    ifParens (i >= 1) (group
    (ppr 0 L x <> line0 <> text "-" <> line0 <> ppr 1 R y))

ppr'
    i
    d
    (Div x y) =
    ifParens (i >= 2) (group
    (ppr 1 L x <> line0 <> text "/" <> line0 <> ppr 2 R y))

ppr'
    i
    d
    (IfZ x y z) =
    ifParens (d == L) (group
    (text "if"
      <> whites
         <> ppr 0 R x
            <> whites
               <> text "then"
                  <> nest 4 (line <> ppr 0 R y)
                     <> line
                        <> text "nest" <> nest 4 (line <> ppr 0 R z)))

whites
     =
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

p__ifParens__16 :: Parser m Int [Dynamic]
p__ifParens__16
  = memoize 0 $
    ((\env -> [(fromJust $ lookup "_x14"env),(fromJust $ lookup "_x15"env)]) <$>
        (assignS ["_x14","_x15"] <$>
            p__parens__17))

p__parens__17 :: Parser m Int [Dynamic]
p__parens__17
  = memoize 1 $
    ((\env -> [(fromJust $ lookup "_x14"env),(fromJust $ lookup "_x15"env)]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            ((++) <$>
                                (assignS ["_x14"] <$> p__parenses__6)
                                <*> ((++) <$>
                                        (assignS [] <$> p_line0)
                                        <*> ((++) <$>
                                                (ignore <$> T.text "-")
                                                <*> ((++) <$>
                                                        (assignS [] <$> p_line0)
                                                        <*> (assignS ["_x15"] <$>
                                                                p__ppr__C1_CR)))))
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__parens__28 :: Parser m Int [Dynamic]
p__parens__28
  = memoize 2 $
    ((\env -> [(fromJust $ lookup "_x18"env)]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x18"] <$> p__parenses__19)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__parens__36 :: Parser m Int [Dynamic]
p__parens__36
  = memoize 3 $
    ((\env -> [(fromJust $ lookup "_x12"env)]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x12"] <$> p__parenses__13)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__parens__48 :: Parser m Int [Dynamic]
p__parens__48
  = memoize 4 $
    ((\env -> [(fromJust $ lookup "_x37"env)]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x37"] <$> p__parenses__38)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__parens__52 :: Parser m Int [Dynamic]
p__parens__52
  = memoize 5 $
    ((\env -> [(fromJust $ lookup "_x5"env)]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x5"] <$> p__parenses__6)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__parens__58 :: Parser m Int [Dynamic]
p__parens__58
  = memoize 6 $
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
  = memoize 7 $
    ((\env -> [(fromJust $ lookup "_x0"env)]) <$>
        ((assignS ["_x0"] <$> p__ppr'__C0_CR)
        <|>
        (assignS ["_x0"] <$>
            p__parens__58)))

p__parenses__13 :: Parser m Int [Dynamic]
p__parenses__13
  = memoize 8 $
    ((\env -> [(fromJust $ lookup "_x12"env)]) <$>
        ((assignS ["_x12"] <$> p__ppr'__C1_CL)
        <|>
        (assignS ["_x12"] <$>
            p__parens__36)))

p__parenses__19 :: Parser m Int [Dynamic]
p__parenses__19
  = memoize 9 $
    ((\env -> [(fromJust $ lookup "_x18"env)]) <$>
        ((assignS ["_x18"] <$> p__ppr'__C1_CR)
        <|>
        (assignS ["_x18"] <$>
            p__parens__28)))

p__parenses__38 :: Parser m Int [Dynamic]
p__parenses__38
  = memoize 10 $
    ((\env -> [(fromJust $ lookup "_x37"env)]) <$>
        ((assignS ["_x37"] <$> p__ppr'__C2_CR)
        <|>
        (assignS ["_x37"] <$>
            p__parens__48)))

p__parenses__6 :: Parser m Int [Dynamic]
p__parenses__6
  = memoize 11 $
    ((\env -> [(fromJust $ lookup "_x5"env)]) <$>
        ((assignS ["_x5"] <$> p__ppr'__C0_CL)
        <|>
        (assignS ["_x5"] <$>
            p__parens__52)))

p__ppr'__C0_CL :: Parser m Int [Dynamic]
p__ppr'__C0_CL
  = memoize 12 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Minus (resolve env "_x7") (resolve env "_x8"))]) <$>
        ((++) <$>
            (assignS ["_x7"] <$> p__parenses__6)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "-")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x8"] <$> p__ppr__C1_CR))))))
    <|>
    ((\env -> [toDyn (Div (resolve env "_x9") (resolve env "_x10"))]) <$>
        ((++) <$>
            (assignS ["_x9"] <$> p__parenses__13)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "/")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x10"] <$>
                                            p__parenses__38))))))
    <|>
    ((\env ->
        [toDyn (IfZ (resolve env "_x49") (resolve env "_x50") (resolve env "_x51"))]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            ((++) <$>
                                (ignore <$> T.text "if")
                                <*> ((++) <$>
                                        (assignS [] <$> p_whites)
                                        <*> ((++) <$>
                                                (assignS ["_x49"] <$>
                                                    p__parenses__1)
                                                <*> ((++) <$>
                                                        (assignS [] <$>
                                                            p_whites)
                                                        <*> ((++) <$>
                                                                (ignore <$>
                                                                    T.text "then")
                                                                <*> ((++) <$>
                                                                        ((++) <$>
                                                                            (assignS [] <$>
                                                                                p_whites1)
                                                                            <*> (assignS ["_x50"] <$>
                                                                                    p__parenses__1))
                                                                        <*> ((++) <$>
                                                                                (assignS [] <$>
                                                                                    p_whites1)
                                                                                <*> ((++) <$>
                                                                                        (ignore <$>
                                                                                            T.text "nest")
                                                                                        <*> ((++) <$>
                                                                                                (assignS [] <$>
                                                                                                    p_whites1)
                                                                                                <*> (assignS ["_x51"] <$>
                                                                                                        p__parenses__1))))))))))
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__ppr'__C0_CR :: Parser m Int [Dynamic]
p__ppr'__C0_CR
  = memoize 13 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Minus (resolve env "_x2") (resolve env "_x3"))]) <$>
        ((++) <$>
            (assignS ["_x2"] <$> p__parenses__6)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "-")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x3"] <$> p__ppr__C1_CR))))))
    <|>
    ((\env -> [toDyn (Div (resolve env "_x53") (resolve env "_x54"))]) <$>
        ((++) <$>
            (assignS ["_x53"] <$> p__parenses__13)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "/")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x54"] <$>
                                            p__parenses__38))))))
    <|>
    ((\env ->
        [toDyn (IfZ (resolve env "_x55") (resolve env "_x56") (resolve env "_x57"))]) <$>
        ((++) <$>
            (ignore <$> T.text "if")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x55"] <$> p__parenses__1)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> ((++) <$>
                                            (ignore <$> T.text "then")
                                            <*> ((++) <$>
                                                    ((++) <$>
                                                        (assignS [] <$>
                                                            p_whites1)
                                                        <*> (assignS ["_x56"] <$>
                                                                p__parenses__1))
                                                    <*> ((++) <$>
                                                            (assignS [] <$>
                                                                p_whites1)
                                                            <*> ((++) <$>
                                                                    (ignore <$>
                                                                        T.text "nest")
                                                                    <*> ((++) <$>
                                                                            (assignS [] <$>
                                                                                p_whites1)
                                                                            <*> (assignS ["_x57"] <$>
                                                                                    p__parenses__1)))))))))))

p__ppr'__C1_CL :: Parser m Int [Dynamic]
p__ppr'__C1_CL
  = memoize 14 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Minus (resolve env "_x14") (resolve env "_x15"))]) <$>
        (assignS ["_x14","_x15"] <$> p__ifParens__16))
    <|>
    ((\env -> [toDyn (Div (resolve env "_x29") (resolve env "_x30"))]) <$>
        ((++) <$>
            (assignS ["_x29"] <$> p__parenses__13)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "/")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x30"] <$>
                                            p__parenses__38))))))
    <|>
    ((\env ->
        [toDyn (IfZ (resolve env "_x31") (resolve env "_x32") (resolve env "_x33"))]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            ((++) <$>
                                (ignore <$> T.text "if")
                                <*> ((++) <$>
                                        (assignS [] <$> p_whites)
                                        <*> ((++) <$>
                                                (assignS ["_x31"] <$>
                                                    p__parenses__1)
                                                <*> ((++) <$>
                                                        (assignS [] <$>
                                                            p_whites)
                                                        <*> ((++) <$>
                                                                (ignore <$>
                                                                    T.text "then")
                                                                <*> ((++) <$>
                                                                        ((++) <$>
                                                                            (assignS [] <$>
                                                                                p_whites1)
                                                                            <*> (assignS ["_x32"] <$>
                                                                                    p__parenses__1))
                                                                        <*> ((++) <$>
                                                                                (assignS [] <$>
                                                                                    p_whites1)
                                                                                <*> ((++) <$>
                                                                                        (ignore <$>
                                                                                            T.text "nest")
                                                                                        <*> ((++) <$>
                                                                                                (assignS [] <$>
                                                                                                    p_whites1)
                                                                                                <*> (assignS ["_x33"] <$>
                                                                                                        p__parenses__1))))))))))
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$>
                                            T.text ")"))))))

p__ppr'__C1_CR :: Parser m Int [Dynamic]
p__ppr'__C1_CR
  = memoize 15 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Minus (resolve env "_x20") (resolve env "_x21"))]) <$>
        (assignS ["_x20","_x21"] <$> p__ifParens__16))
    <|>
    ((\env -> [toDyn (Div (resolve env "_x22") (resolve env "_x23"))]) <$>
        ((++) <$>
            (assignS ["_x22"] <$> p__parenses__13)
            <*> ((++) <$>
                    (assignS [] <$> p_line0)
                    <*> ((++) <$>
                            (ignore <$> T.text "/")
                            <*> ((++) <$>
                                    (assignS [] <$> p_line0)
                                    <*> (assignS ["_x23"] <$>
                                            p__parenses__38))))))
    <|>
    ((\env ->
        [toDyn (IfZ (resolve env "_x24") (resolve env "_x25") (resolve env "_x26"))]) <$>
        ((++) <$>
            (ignore <$> T.text "if")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x24"] <$> p__parenses__1)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> ((++) <$>
                                            (ignore <$> T.text "then")
                                            <*> ((++) <$>
                                                    ((++) <$>
                                                        (assignS [] <$>
                                                            p_whites1)
                                                        <*> (assignS ["_x25"] <$>
                                                                p__parenses__1))
                                                    <*> ((++) <$>
                                                            (assignS [] <$>
                                                                p_whites1)
                                                            <*> ((++) <$>
                                                                    (ignore <$>
                                                                        T.text "nest")
                                                                    <*> ((++) <$>
                                                                            (assignS [] <$>
                                                                                p_whites1)
                                                                            <*> (assignS ["_x26"] <$>
                                                                                    p__parenses__1)))))))))))

p__ppr'__C2_CR :: Parser m Int [Dynamic]
p__ppr'__C2_CR
  = memoize 16 $
    ((\env -> [toDyn One]) <$> (ignore <$> T.text "1"))
    <|>
    ((\env -> [toDyn Zero]) <$> (ignore <$> T.text "0"))
    <|>
    ((\env -> [toDyn (Minus (resolve env "_x39") (resolve env "_x40"))]) <$>
        (assignS ["_x39","_x40"] <$> p__ifParens__16))
    <|>
    ((\env -> [toDyn (Div (resolve env "_x41") (resolve env "_x42"))]) <$>
        ((++) <$>
            (ignore <$> T.text "(")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            ((++) <$>
                                (assignS ["_x41"] <$> p__parenses__13)
                                <*> ((++) <$>
                                        (assignS [] <$> p_line0)
                                        <*> ((++) <$>
                                                (ignore <$> T.text "/")
                                                <*> ((++) <$>
                                                        (assignS [] <$> p_line0)
                                                        <*> (assignS ["_x42"] <$>
                                                                p__parenses__38)))))
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> (ignore <$> T.text ")"))))))
    <|>
    ((\env ->
        [toDyn (IfZ (resolve env "_x45") (resolve env "_x46") (resolve env "_x47"))]) <$>
        ((++) <$>
            (ignore <$> T.text "if")
            <*> ((++) <$>
                    (assignS [] <$> p_whites)
                    <*> ((++) <$>
                            (assignS ["_x45"] <$> p__parenses__1)
                            <*> ((++) <$>
                                    (assignS [] <$> p_whites)
                                    <*> ((++) <$>
                                            (ignore <$> T.text "then")
                                            <*> ((++) <$>
                                                    ((++) <$>
                                                        (assignS [] <$>
                                                            p_whites1)
                                                        <*> (assignS ["_x46"] <$>
                                                                p__parenses__1))
                                                    <*> ((++) <$>
                                                            (assignS [] <$>
                                                                p_whites1)
                                                            <*> ((++) <$>
                                                                    (ignore <$>
                                                                        T.text "nest")
                                                                    <*> ((++) <$>
                                                                            (assignS [] <$>
                                                                                p_whites1)
                                                                            <*> (assignS ["_x47"] <$>
                                                                                    p__parenses__1)))))))))))

p__ppr__C1_CR :: Parser m Int [Dynamic]
p__ppr__C1_CR
  = memoize 17 $
    ((\env -> [(fromJust $ lookup "_x18"env)]) <$>
        (assignS ["_x18"] <$>
            p__parenses__19))

p_line0 :: Parser m Int [Dynamic]
p_line0
  = memoize 18 $
    ((\env -> []) <$>
        ((assignS [] <$> p_whites1)
        <|>
        (ignore <$> T.text "")))

p_pprMain :: Parser m Int [Dynamic]
p_pprMain
  = memoize 19 $
    ((\env -> [(fromJust $ lookup "x"env)]) <$>
        (assignS ["x"] <$> p__parenses__1))

p_white :: Parser m Int [Dynamic]
p_white
  = memoize 20 $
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
  = memoize 21 $
    ((\env -> []) <$>
        ((ignore <$> T.text "")
        <|>
        (assignS [] <$> p_whites1)))

p_whites1 :: Parser m Int [Dynamic]
p_whites1
  = memoize 22 $
    ((\env -> []) <$>
        ((++) <$> (assignS [] <$> p_white) <*> (assignS [] <$> p_whites)))
