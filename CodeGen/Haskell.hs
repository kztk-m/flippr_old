module CodeGen.Haskell where 

-- Code Generator for Haskell 
import Syntax

import WadlerPpr 

import Data.List  (elemIndex)
import Data.Maybe 

import Inverter 


codeGen :: Prog a -> (Name,ParseProg) -> String 
codeGen ppr parser = 
    stubCode ++ "\n\n" ++ codeGenPpr ppr ++ "\n\n" ++ codeGenParse parser
    where
      stubCode = 
          unlines ["import Control.Applicative",
                   "import Data.Dynamic",
                   "import Data.Maybe (fromJust)", 
                   "import Data.Char",
                   "",
                   "import WadlerPpr hiding (parens, brackets)", 
                   "import qualified WadlerPpr as W",
                   "import TDParser hiding (text, charOf, parsedString)", 
                   "import qualified TDParser as T (text, charOf, parsedString)", 
                   "",
                   "",
                   "assign :: Typeable a => String -> a -> [(String,Dynamic)]",
                   "assign  x  s  = [(x,toDyn s)]",
                   "",
                   "assignS :: [String] -> [Dynamic] -> [(String,Dynamic)]",
                   "assignS xs ts = zip xs ts",
                   "",
                   "ignore _ = []",
                   "",
                   "resolve env x = fromJust $ fromDynamic $ fromJust $ lookup x env",
                   "", 
                   "charOf f = text $ (:[]) $ head $ filter f [ minBound :: Char .. minBound :: Char ]",
                   "",
                   "reify _ x = text x",
                   "",
                   "infixr 5 <+",
                   "x <+ y = x"]

    

codeGenPpr :: Prog a -> String 
codeGenPpr prog = 
    pretty 80 $ ppr prog 
    where
      ppr ds = foldDoc (\x y -> x <> text "\n\n" <> y) (map pprD ds) 
      pprD (Decl _ f ps e) = 
          group (text (show f) <> nest 4 (line <> foldDoc (</>) (map pprPat ps) <+> text "=")) <>
            nest 4 (line <> pprExp 0 e)

      precAlt = 5
      precSeq = 6 
      precApp = 9      

      pprPat (PVar _ x) = text (show x)
      pprPat (PCon _ (Name "Cons") [x,y]) = parens (pprPat x <> text ":" <> pprPat y)
      pprPat (PCon _ (Name "Nil")  [])    = text "[]"
      pprPat (PCon _ c ps)         = parens (text (show c) <+> 
                                                foldDoc (<+>) (map pprPat ps))

      parensWhen b d = if b then parens d else d 

      asBin op [x1,x2] = 
          parens $ pprExp precApp x1 <+> text op <+> pprExp precApp x2 

      pprExp i (EVar _ f [])   = text (show f) 
      pprExp i (EVar _ f xs)   = group $ parensWhen (i >= precApp) $ text (show f) <+> foldDoc (<+>) (map (pprExp precApp) xs)
      pprExp i (ECon _ c [])   = text (show c) 
      pprExp i (ECon _ c xs)   = group $ parensWhen (i >= precApp) $ text (show c) <+> foldDoc (<+>) (map (pprExp precApp) xs)
      pprExp i (EIf _ e1 e2 e3)= group $ text "if" <+> pprExp 0 e1 <+> text "then" 
                                        <> nest 4 (line <> pprExp 1 e2)
                                        <> line <> text "else" 
                                        <> nest 4 (line <> pprExp 0 e3)
      pprExp i (EPrim _ f [])   = text (show f) 
      pprExp i (EPrim _ (Name f) xs)   = 
          case f of 
            "==" -> asBin "==" xs 
            "/=" -> asBin "==" xs 
            "<=" -> asBin "<=" xs 
            ">=" -> asBin ">=" xs
            "<"  -> asBin "<" xs 
            ">"  -> asBin ">" xs 
            _ ->
                group $ parensWhen (i >= precApp) $ text f <+> foldDoc (<+>) (map (pprExp precApp) xs)
      pprExp i (ESeq _ e1 e2)  = group $ parensWhen (i >= precSeq) $ 
                                  pprExp (precSeq-1) e1 </> text "<>" <+> nest 3 (pprExp (precSeq-1) e2)
      pprExp i (ELine _)       = text "line"
      pprExp i (EGroup _ e)    = parensWhen (i >= precApp) $ group $ 
                                text "group" </> nest 2 (pprExp precApp e)
      pprExp i (ENest _ e1 e2) = parensWhen (i >= precApp) $ 
                                 group (text "nest" <+> pprExp precApp e1 </> nest 2 (pprExp precApp e2))

      pprExp i (EText _ e)     = parensWhen (i >= precApp) $ 
                                 text "text" <+> pprExp precApp e
      pprExp i (EAltL _ e1 e2) = parensWhen (i >= precAlt) $ group $ 
                                 pprExp (precAlt-1) e1 </> text "<+" </> pprExp (precAlt-1) e2 
                                        
      pprExp i (EReify _ e1 e2) = parensWhen (i >= precAlt) $ group $ 
                                 text "reify" <+> pprExp precApp e1 </> nest 2 (pprExp precApp e2)

      pprExp i (ECharOf _ n)    = parensWhen (i >= precApp) $ 
                                    text "charOf" <+> text (show n) 

      pprExp i (EInt _ j)       = text (show j)
      pprExp i (EString _ s)    = text (show s)

      

codeGenParse :: (Name, ParseProg) -> String 
codeGenParse (mainFunc,prog) = 
    pretty 80 mainCode ++ "\n\n"++ (pretty 80 $ ppr prog)
    where
      functions = [ f | ParseDecl f _ <- prog ]
      n2i f = fromJust $ elemIndex f functions 

      mainCode = 
          text ("parse_"++show mainFunc) <+> text "str" <+> text "=" <> nest 4 (line <> 
              text ("let x = (\\_ -> undefined) ("++show mainFunc++" x)") 
               </> text "in fmap (map (flip fromDyn x)) "
               <> text "(runParser " <> encName mainFunc <> text " str)")

      encName f = text ("p_" ++ show f)

      ppr ds = foldDoc (\x y -> x <> text "\n\n" <> y) (map pprD ds)
      pprD (ParseDecl f p) = 
          encName f <+> text "::" <+> text "Parser m Int [Dynamic]" </>
          encName f <> nest 2 (line <> text "=" <+> text "memoize" <+> text (show $ n2i f) <+> text "$") <>
              nest 4 (line <> pprP p)
                   
      pprP (ParseEmpty)     = text "empty"
      pprP (ParseText s)    = text $ "T.text " ++ (show s) 
      pprP (ParseNTerm f)   = encName f 

      pprP (ParseAlt p1 p2) = group (pprP p1 </> text "<|>" </> pprP p2)
      pprP (ParseFmap f p ) =
          parens $ group (pprF f <+> text "<$>" <> nest 4 (line <> pprSeq p))
      pprP (ParseCharOf n) =
          text "T.charOf" <+> text (show n) 
      pprP (ParsedString p) =
          text "T.parsedString" <+> pprP p


      pprP1 p@(ParseAlt p1 p2) = parens $ pprP p 
      pprP1 p                  = pprP p 

      pprSeq [x]   = pprP1 x 
      pprSeq (x:y) = group $ pprP1 x </> text "<*>" <+> nest 4 (pprSeq y)

      pprF (FAppend)     = text "(++)"
      pprF (FAssignS x)  = text "assign"  <+> quotes (text (show x))
      pprF (FAssignF xs) = text "assignS" <+> brackets (foldDoc withComma $ map (quotes . text . show) xs)

      pprF (FIgnore)     = text "ignore" 

      pprF (FReconst ps) = parens $ group $ text "\\env ->" <> nest 4 (line <> brackets (foldDoc withComma $ map conv ps))
          where
            conv (PPVar x) = parens $ text "fromJust $ lookup " <> quotes (text (show x)) <> text "env"
            conv p = text "toDyn" <+> go p
            go (PPVar x)    = parens $ text "resolve env" <+> (quotes (text (show x)))
            go (PPCon c []) = text (show c) 
            go (PPCon c ps) = parens $ text (show c) <+> (foldDoc (<+>) $ map go ps)
                           

      quotes x = text "\"" <> x <> text "\""

      withComma x y = x <> text "," <> y 




            

      


