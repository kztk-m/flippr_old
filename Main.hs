module Main where 

import Syntax 
import WadlerPpr 

import System.Environment 
import System.Exit

import Control.Monad 

import Parser
import CodeGen 

predefinedFunctions = 
    "whites  = text \"\" // whites1;\n" ++
    "whites1 = white <> whites;\n"++
    "white = text \" \" // text \"\\n\" // text \"\\r\" // text \"\\t\";\n" 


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
          ; putStrLn $ "import Examples.Defs\n"
                       ++ (codeGen $ invert program) ++ "\n\n"
                       ++ code
          }