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

-- FIXME: "spaces" operators should not be defined in the file.
predefinedFunctions = 
    "__line__ = charOf isSpace <> (text \"\" <+ __line__); "
    -- unlines [
    --          "nil = text \"\" <+ space;"
    --         ,"space  = (text \" \" <+ text \"\\n\" <+ text \"\\t\" <+ text \"\\t\") <> nil;" 
    --         ,"space' = space <+ text \"\";"
    --         ,"line' = line <+ nil;" 
    --         ,"parens d = text \"(\" <> nil <> d <> nil <> text \")\";"
    --         ,"manyParens d = d <+ parens (manyParens d);"
    --         ,"brackets d = text \"[\" <> nil <> d <> nil <> text \"]\";"
    --         ,"braces d = text \"{\" <> nil <> d <> nil <> text \"}\";"
    --         ,"angles d = text \"<\" <> nil <> d <> nil <> text \">\";"]


showType (n,ts,t) =
    show n ++ " :: " ++ foldr (\x y -> showT x ++ " -> " ++ y) (showT t) ts 
        where
          showT (TyInput)    = "AST"
          showT (TyDocument) = "Doc"
          showT (TyContext)  = "Cond"
          showT (TyCharSet)  = "CharSet" 
          showT (TyReg)      = "StringSet"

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
          ; let (coreProgram, coreTys) = desugar (forgetLayout program, tys)
          ; let isOriginal (f,_,_) = f `elem` [ f | Decl _ f _ _ <- origProgram ]
          ; trace (pretty 80 $ 
                foldDoc (</>) $ map (text . showType) $ filter isOriginal tys) (return ())
          ; trace ("=== Desugared Result ===\n" ++ codeGenPpr (coreProgram)) (return ())
          ; putStrLn $ "import Examples.Defs\n"
                        ++ (codeGen program (invert coreProgram coreTys))
          }