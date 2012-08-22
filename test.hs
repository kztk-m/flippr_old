module Main where 

import Control.Applicative 
import Control.Monad 

import Parser 
import TDParser 

import Util 
import Syntax
import CodeGen 

parenLang :: (Functor m, MonadPlus m) => Parser m Int Integer 
parenLang = s
    where
      s = memoize 0 $ 
            ((\_ a _ b -> a + b + 1) <$> 
                  text "(" <*> s <*> text ")" <*> s)
            <|>
            ((\a -> 0) <$> text "s")

testData n = p n 
    where
      p 0 = "s"
      p n = "(" ++ p (n-1) ++ ")" ++ p (n-1) 
          

testProg =
  predefinedFunctions ++
  (parseProg $
   "sp0 = text \"\" // (text \" \" <> sp0);\n"++
   "ppr L       = text \"Leaf\";\n"++
   "ppr (N x y) = group (text \"(\" <> ppr x <> line <> ppr y <>  text \")\");")
--  "ppr Z     = text \"Z\";\n" ++
--  "ppr (S x) = text \"S\" <> sp0 <> ppr x;\n" 
  

testInv = codeGen $ invert testProg 

main = print $ ( runParser parenLang (testData 18) :: [ Integer ] ) 