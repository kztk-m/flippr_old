module CodeGen where 

import Syntax

import WadlerPpr 

import Data.List  (elemIndex)
import Data.Maybe 

type ParseProg = [ ParseDecl ]
data ParseDecl = ParseDecl Name Int ParseExp -- Int is Unique ID

-- "Applicative" parse combinator 
data ParseExp = ParseFmap   FExp     ParseExp 
              | ParseSeq    ParseExp ParseExp 
              | ParseAlt    ParseExp ParseExp
              | ParseText   String 
              | ParseEmpty 
              | ParseNTerm  Name 

data FExp = FIgnore         -- \_ -> []
          | FAppend         -- (++)
          | FAssignS Name   -- FAssignS x  = \s  -> [(x,s)]
          | FAssignF [Name] -- FAssignF ns = \vs -> zip ns vs
          | FReconst [Pat]  -- \env -> ps [ env ] 

invert :: Prog -> (Name, ParseProg)
invert prog = (main, map inv functions)
    where 
      main = head [ f | Decl f _ _ <- prog ]
      functions = funcs prog 
      n2i x = fromJust $ elemIndex x functions 
      inv f = 
          ParseDecl f (n2i f) $ 
            foldr (ParseAlt) ParseEmpty $ 
              [ ParseFmap (FReconst ps) (invE e)
                    | Decl g ps e <- prog, f == g ] 
      invE (EVar f arg) = 
          let ns = [ n | EVar n [] <- arg ] 
          in ParseFmap (FAssignF ns) (ParseNTerm f)
      invE (ESeq e1 e2) = 
          ParseFmap FAppend (ParseSeq (invE e1) (invE e2))
      invE (ELine)      =
          invE (EVar (Name "whites1") [])
      invE (EGroup e)   = invE e  
      invE (ENest _ e)  = invE e 
      invE (EText (EString s)) = ParseFmap FIgnore (ParseText s)
      invE (EAltL e1 e2) = ParseAlt (invE e1) (invE e2)

      
codeGen :: (Name, ParseProg) -> String 
codeGen (mainFunc,prog) = 
    stubCode ++ "\n\n" ++ pretty 80 mainCode ++ "\n\n"++ (pretty 80 $ ppr prog)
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
                   "infixr 5 //",
                   "x // y = x"]

      mainCode = 
          text ("parse_"++show mainFunc) <+> text "str" <+> text "=" <> nest 4 (line <> 
              text ("let x = (\\_ -> undefined) ("++show mainFunc++" x)") 
               </> text "in fmap (map (flip fromDyn x)) "
               <> text "(runParser " <> encName mainFunc <> text " str)")

      encName f = text ("p_" ++ show f)

      ppr ds = foldDoc (\x y -> x <> text "\n\n" <> y) (map pprD ds)
      pprD (ParseDecl f i p) = 
          encName f <+> text "::" <+> text "Parser m Int [Dynamic]" </>
          encName f <> nest 2 (line <> text "=" <+> text "memoize" <+> text (show i) <+> text "$") <>
              nest 4 (line <> pprP p)

      pprP (ParseEmpty)     = text "empty"
      pprP (ParseText s)    = text $ "T.text " ++ (show s) 
      pprP (ParseSeq p1 p2) = group $ pprP1 p1 </> text "<*>" <+> nest 4 (pprP1 p2)
      pprP (ParseNTerm f)   = encName f 

      pprP (ParseAlt p1 p2) = group (pprP p1 </> text "<|>" </> pprP p2)
      pprP (ParseFmap f p ) =
          parens $ group (pprF f <+> text "<$>" <> nest 4 (line <> pprP1 p))

      pprP1 p@(ParseAlt p1 p2) = parens $ pprP p 
      pprP1 p                  = pprP p 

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




            

      


