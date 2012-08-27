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
    "whites  = text \"\" <+ whites1;\n" ++
    "whites1 = white <> whites;\n"++
    "white = text \" \" <+ text \"\\n\" <+ text \"\\r\" <+ text \"\\t\";\n"  ++
    "line0 = line <+ text \"\";\n" 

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
          -- ; putStrLn $ 
          --       codeGenPpr $ fst $ desugar (forgetLayout program,tys)
          ; putStrLn $ "import Examples.Defs\n"
                        ++ (codeGen program (invert coreProgram))
          }