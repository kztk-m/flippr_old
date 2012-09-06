{-# LANGUAGE DeriveDataTypeable #-}

module CharSet where

import Data.Typeable

newtype CharSet = CharSet [Char] -- sorted chars, e.g., [A-Z] is represented by ['A',succ 'Z']
    deriving (Eq,Ord,Typeable)

{-# INLINE convertToSet #-}
convertToSet f = 
    CharSet $ go [minBound :: Char .. maxBound :: Char ] False
    where
      go [] True  = []
      go [] False = []
      go (x:xs) b =
          if f x /= b then 
              x:go xs (f x)
          else
              go xs (f x)

charSetRange s e =
    if e == maxBound then 
        CharSet [s]
    else
        CharSet [s,succ e]

instance Show CharSet where 
    show (CharSet b) = showCharSet b

showCharSet []                  = "empty"
showCharSet [x] | x == minBound = "*all*"
                | otherwise     = [x]++"-"
showCharSet xs = go xs Nothing
    where
      go [] (Just x)  = [x]++"-" 
      go [] Nothing   = ""
      go (x:xs) (Just y) | succ y == x = [y]++go xs Nothing 
                         | otherwise   = [y]++"-"++[pred x] ++ go xs Nothing 
      go (x:xs) Nothing = go xs (Just x)


intersectSet (CharSet bs1) (CharSet bs2) = CharSet $ merge bs1 bs2 False False
    where
      merge [] bs2 f1 f2 = if f1 then bs2 else []
      merge bs1 [] f1 f2 = if f2 then bs1 else []
      merge (b1:bs1) (b2:bs2) f1 f2
          | b1 < b2 =
              if (f1 && f2) /= (not f1 && f2) then 
                  b1:merge bs1 (b2:bs2) (not f1) f2
              else
                  merge bs1 (b2:bs2) (not f1) f2
          | b1 > b2 =
              if (f1 && f2) /= (f1 && not f2) then 
                  b2:merge (b1:bs1) bs2 f1 (not f2)
              else
                  merge (b1:bs1) bs2 f1 (not f2)
          | otherwise = 
              if (f1 && f2) /= (not f1 && not f2) then 
                  b1:merge bs1 bs2 (not f1) (not f2)
              else
                  merge bs1 bs2 (not f1) (not f2)

unionSet (CharSet bs1) (CharSet bs2) = CharSet $ merge bs1 bs2 False False
    where
      merge [] bs2 f1 f2 = if f1 then [] else bs2 -- right?
      merge bs1 [] f1 f2 = if f2 then [] else bs1 -- right?
      merge (b1:bs1) (b2:bs2) f1 f2
          | b1 < b2 =
              if (f1 || f2) /= (not f1 || f2) then 
                  b1:merge bs1 (b2:bs2) (not f1) f2
              else
                  merge bs1 (b2:bs2) (not f1) f2
          | b1 > b2 =
              if (f1 || f2) /= (f1 || not f2) then 
                  b2:merge (b1:bs1) bs2 f1 (not f2)
              else
                  merge (b1:bs1) bs2 f1 (not f2)
          | otherwise = 
              if (f1 || f2) /= (not f1 || not f2) then 
                  b1:merge bs1 bs2 (not f1) (not f2)
              else
                  merge bs1 bs2 (not f1) (not f2)

negSet (CharSet [])  = universalSet
negSet (CharSet [s]) = 
    if s == minBound then 
        CharSet []
    else 
        CharSet [minBound,s]
negSet (CharSet (s:ss)) = 
    let e = last ss 
        m = init ss 
        former = if s == minBound  then 
                     []
                 else
                     minBound : [s]
        latter = if s == maxBound then 
                     m
                 else
                     ss ++ [maxBound]
    in CharSet $ former ++ latter 

isEmptySet (CharSet []) = True
isEmptySet _  = False
    
singletonSet s = CharSet [s,succ s]
emptySet       = CharSet []
universalSet   = CharSet [ minBound :: Char ]


member c (CharSet xs) =
    go xs 
    where
      go []  = False
      go [x] = c >= x
      go (s:e:xs) 
          | c < s           = False 
          | c >= s && c < e = True 
          | c >= e          = go xs

