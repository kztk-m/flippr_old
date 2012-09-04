module Main where 

import Syntax 
import WadlerPpr 

import System.Environment 
import System.Exit

import Control.Monad 

import Debug.Trace 

import Parser
import CodeGen.Haskell
import Inverter
import Typing 
import Desugar 

import qualified TDParser as P 

predefinedFunctions = 
    unlines ["nil = text \"\";"
            ,"spaces  = nil <+ spaces1;" 
            ,"spaces1 = space <> spaces;"
            ,"spaces1' = spaces1 <+ nil;"
            ,"space = charOf isSpace;" 
            ,"line0 = line <+ nil;" 
            ,"parens d = text \"(\" <> spaces <> d <> spaces <> text \")\";"
            ,"manyParens d = d <+ parens (manyParens d);"
            ,"brackets d = text \"[\" <> spaces <> d <> spaces <> text \"]\";"
            ,"braces d = text \"{\" <> spaces <> d <> spaces <> text \"}\";"
            ,"angles d = text \"<\" <> spaces <> d <> spaces <> text \">\";"
            ,"numbers   = charOf isNumber <> (nil <+ numbers);"
            ,"alphabets = charOf isAlpha <> (nil <+ alphabets);"]


showType (n,ts,t) =
    show n ++ " :: " ++ foldr (\x y -> showT x ++ " -> " ++ y) (showT t) ts 
        where
          showT (TyInput)    = "AST"
          showT (TyDocument) = "Doc"
          showT (TyContext)  = "Cond"
          showT (TyCharSet)  = "CharSet" 

usage = 
    do progName <- getProgName 
       putStrLn "Usage: " 
       putStrLn $ "    " ++ progName ++ " FILENAME" 

main = do { args <- getArgs
          ; when (length args < 1) $ do { usage ; exitSuccess }
          ; let filename = head args 
          ; code <- readFile filename 
          ; let origProgram = parseProg code 
          ; let program = origProgram ++ parseProg predefinedFunctions 
          ; let tys  = typing program
          ; let coreProgram = fst $ desugar (forgetLayout program, tys)
          ; let isOriginal (f,_,_) = f `elem` [ f | Decl _ f _ _ <- origProgram ]
          ; trace (pretty 80 $ 
                foldDoc (</>) $ map (text . showType) $ filter isOriginal tys) (return ())
          ; trace ("=== Desugared Result ===\n" ++ codeGenPpr (coreProgram)) (return ())
          ; putStrLn $ "import Examples.Defs\n"
                        ++ (codeGen program (invert coreProgram))
          }