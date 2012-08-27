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
    unlines ["whites  = text \"\" <+ whites1;" 
            ,"whites1 = white <> whites;"
            ,"white = text \" \" <+ text \"\\n\" <+ text \"\\r\" <+ text \"\\t\";" 
            ,"line0 = line <+ text \"\";" 
            ,"parens d = text \"(\" <> whites <> d <> whites <> text \")\";"
            ,"manyParens d = d <+ parens (manyParens d);"
            ,"brackets d = text \"[\" <> whites <> d <> whites <> text \"]\";"
            ,"braces d = text \"{\" <> whites <> d <> whites <> text \"}\";"
            ,"angles d = text \"<\" <> whites <> d <> whites <> text \">\";"]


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
                foldDoc (</>) $ map (text . show) tys) (return ())
          -- ; trace (codeGenPpr $ coreProgram ) (return ())
          ; putStrLn $ "import Examples.Defs\n"
                        ++ (codeGen program (invert coreProgram))
          }