module Util where 

import Data.Typeable 
import Data.Dynamic 

import Data.Maybe 

import WadlerPpr 

type CodeSpan = ( (Int,Int,Int), -- Starting position, line number, and column number
                  (Int,Int,Int)  -- Ending   position, line number, and column number 
                ) 

assign :: Typeable a => String -> a -> [(String,Dynamic)]
assign  x  s  = [(x,toDyn s)]
                
assignS :: [String] -> [Dynamic] -> [(String,Dynamic)]
assignS xs ts = zip xs ts
                
ignore _ = []
ignoreU _ = () 
           
resolve env x = fromJust $ fromDynamic $ fromJust $ lookup x env

charOf f = text $ (:[]) $ head $ filter f [ minBound :: Char .. minBound :: Char ]
           
infixr 5 <+
x <+ y = x
reify _ x = text x

data Bij a b = Bij { bij :: a -> b, inv :: b -> a }

invMap n l = [ (x, (toDyn . inv n . fromJust . fromDynamic) y ) | (x,y) <- l ]