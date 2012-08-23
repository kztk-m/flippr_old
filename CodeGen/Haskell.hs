module CodeGen.Haskell where 

-- Code Generator for Haskell 
import Syntax

import WadlerPpr 

import Data.List  (elemIndex)
import Data.Maybe 

import Inverter 


codeGen :: Prog -> (Name,ParseProg) -> String 
codeGen ppr parser = 
    stubCode ++ "\n\n" ++ codeGenPpr ppr ++ "\n\n" ++ codeGenParse parser
    where
      stubCode = 
          unlines ["import Control.Applicative",
                   "import Data.Dynamic",
                   "import Data.Maybe (fromJust)", 
                   "",
                   "import WadlerPpr", 
                   "import TDParser hiding (text)", 
                   "import qualified TDParser as T (text)", 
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
                   "infixr 5 <+",
                   "x <+ y = x"]

    

codeGenPpr :: Prog -> String 
codeGenPpr prog = 
    pretty 80 $ ppr prog 
    where
      ppr ds = foldDoc (\x y -> x <> text "\n\n" <> y) (map pprD ds) 
      pprD (Decl f ps e) = 
          group (text (show f) <+> foldDoc (</>) (map pprPat ps) <+> text "=") <>
            nest 4 (line <> pprExp 0 e)

      precAlt = 5
      precSeq = 6 
      precApp = 9      

      pprPat (PVar x) = text (show x)
      pprPat (PCon (Name "Cons") [x,y]) = parens (pprPat x <> text ":" <> pprPat y)
      pprPat (PCon (Name "Nil")  [])    = text "[]"
      pprPat (PCon c ps)         = parens (text (show c) <+> 
                                                foldDoc (<+>) (map pprPat ps))

      parensWhen b d = if b then parens d else d 

      pprExp i (EVar f [])   = text (show f) 
      pprExp i (EVar f xs)   = group $ text (show f) <+> foldDoc (<+>) (map (pprExp precApp) xs)
      pprExp i (ESeq e1 e2)  = group $ parensWhen (i >= precSeq) $ 
                                  pprExp (precSeq-1) e1 </> text "<>" <+> nest 3 (pprExp (precSeq-1) e2)
      pprExp i (ELine)       = text "line"
      pprExp i (EGroup e)    = parensWhen (i >= precApp) $ group $ 
                                text "group" </> nest 2 (pprExp precApp e)
      pprExp i (ENest e1 e2) = parensWhen (i >= precApp) $ 
                                 group (text "nest" <+> pprExp precApp e1 </> nest 2 (pprExp precApp e2))

      pprExp i (EText e)     = parensWhen (i >= precApp) $ 
                                 text "text" <+> pprExp precApp e
      pprExp i (EAltL e1 e2) = parensWhen (i >= precAlt) $ group $ 
                                 pprExp (precAlt-1) e1 </> text "<+" </> pprExp (precAlt-1) e2 
                                        
      pprExp i (EReify e1 e2) = parensWhen (i >= precAlt) $ group $ 
                                 text "reify" <+> pprExp precApp e1 </> nest 2 (pprExp precApp e2)

      pprExp i (EInt j)       = text (show j)
      pprExp i (EString s)    = text (show s)

      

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
            conv (PVar x) = parens $ text "fromJust $ lookup " <> quotes (text (show x)) <> text "env"
            conv p = text "toDyn" <+> go p
            go (PVar x)    = parens $ text "resolve env" <+> (quotes (text (show x)))
            go (PCon c []) = text (show c) 
            go (PCon c ps) = parens $ text (show c) <+> (foldDoc (<+>) $ map go ps)
                           

      quotes x = text "\"" <> x <> text "\""

      withComma x y = x <> text "," <> y 




            

      


