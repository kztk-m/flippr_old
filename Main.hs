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
            ,"whites  = nil <+ whites1;" 
            ,"whites1 = white <> whites;"
            ,"whites1' = whites1 <+ nil;"
            ,"white = charOf isSpace;" 
            ,"line0 = line <+ nil;" 
            ,"parens d = text \"(\" <> whites <> d <> whites <> text \")\";"
            ,"manyParens d = d <+ parens (manyParens d);"
            ,"brackets d = text \"[\" <> whites <> d <> whites <> text \"]\";"
            ,"braces d = text \"{\" <> whites <> d <> whites <> text \"}\";"
            ,"angles d = text \"<\" <> whites <> d <> whites <> text \">\";"
            ,"numbers   = charOf isNumber <> (nil <+ numbers);"
            ,"alphabets = charOf isAlpha <> (nil <+ alphabets);"]


showType (n,ts,t) =
    show n ++ " :: " ++ foldr (\x y -> showT x ++ " -> " ++ y) (showT t) ts 
        where
          showT (TyInput) = "Input"
          showT (TyDocument) = "Doc"
          showT (TyContext)  = "Ctxt"

usage = 
    do progName <- getProgName 
       putStrLn "Usage: " 
       putStrLn $ "    " ++ progName ++ " FILENAME" 

main = do { args <- getArgs
          ; when (length args < 1) $ do { usage ; exitSuccess }
          ; let filename = head args 
          ; r <- readFile filename 
          ; let code = r ++ ";\n" ++ predefinedFunctions 
          ; let program = parseProg code
          ; let tys  = typing program
          ; let coreProgram = fst $ desugar (forgetLayout program, tys)
          ; trace (pretty 80 $ 
                foldDoc (</>) $ map (text . showType) tys) (return ())
          -- ; trace (codeGenPpr $ coreProgram ) (return ())
          ; putStrLn $ "import Examples.Defs\n"
                        ++ (codeGen program (invert coreProgram))
          }