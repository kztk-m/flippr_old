module Desugar where 

import Typing 
import Syntax 

import Data.Graph 
import Data.Unique 

import Control.Monad.State 
import Data.Maybe (fromJust) 

import qualified Data.Traversable as T
import Prelude 

desugar = inline 

data IDed a = IDed Int (Maybe a)

assignUnique :: Prog a -> Prog (IDed a) 
assignUnique prog = flip evalState 0 $ mapM goD prog 
    where
      newID = do { i <- get ; put (i+1) ; return i }
      goD = T.mapM (\a -> do { i <- newID; return $ IDed i (Just a) } )  
      

inline :: (Prog a, [(Name,[Type],Type)]) -> (Prog a, [(Name,[Type],Type)])
inline (prog, sign) = 
    ( inlinedProg 
      ++ unprocedProg 
    , sign )
    where
      inlinedProg = [ inlineD d | 
                      d@(Decl _ f _ _) <- prog, 
                      isPpr f || isRecursive f || not (takeDocuments f) ]

      unprocedProg =
          [ d | d@(Decl _ f _ _) <- prog, not (elem f lhs), elem f rhs ]
          where
            lhs = [ f | Decl _ f _ _ <- inlinedProg ]
            rhs = concat [ freeVarsRHS d | d <- inlinedProg ] 

      sccCallGraph =
          stronglyConnComp $
            [ (f,f,freeVarsRHS d) | d@(Decl _ f ps e) <- prog ]

      recursiveMap = concatMap f sccCallGraph 
              where
                f (AcyclicSCC g) = [(g,False)]
                f (CyclicSCC gs) = zip gs (cycle [True])

      isRecursive f = fromJust $ lookup f recursiveMap 

      takeDocuments f = 
          case lookup f tMap of 
            Just (ts,t) ->
                not $ null [ 1 | TyDocument <- ts ]
            Nothing -> 
                False 

      inlineD (Decl i f ps e) = Decl i f ps (inlineE (concatMap freeVarsP ps) [] e)

      inlineE bv env (EVar a f es) 
          | f `elem` (map fst env) = 
              fromJust $ lookup f env 
          | f `elem` bv = 
              EVar a f es 
          | not (isPpr f) && not (isRecursive f) && takeDocuments f = 
              case [ (ps',e') | Decl _ f' ps' e' <- prog, f' == f  ] of 
                [(ps',e')] -> -- ps' must be variables
                    inlineE [] (zip [ x | PVar i x <- ps' ] (map (inlineE bv env ) es)) e' 
                [] ->
                    error $ "No such layouting function: " ++ show f ++ ".\n"
                _ ->
                    error $ "The function " ++ show f ++ " has multiple definitions.\n" 
          | otherwise =
              EVar a f (map (inlineE bv env) es)
      inlineE bv env (ECon a c es) = ECon a c (map (inlineE bv env) es)
      inlineE bv env (EIf a e1 e2 e3) = 
          EIf a (inlineE bv env e1) (inlineE bv env e2) (inlineE bv env e3)
      inlineE bv env (EPrim a f es) =
          EPrim a f (map (inlineE bv env) es)
      inlineE bv env (ESeq a e1 e2) = ESeq a (inlineE bv env e1) (inlineE bv env e2)
      inlineE bv env (ELine a) = ELine a 
      inlineE bv env (EGroup a e) = EGroup a (inlineE bv env e)
      inlineE bv env (ENest a e1 e2) = ENest a (inlineE bv env e1) (inlineE bv env e2)
      inlineE bv env (EText a e) = EText a (inlineE bv env e) 
      inlineE bv env (EAltL a e1 e2) = EAltL a (inlineE bv env e1) (inlineE bv env e2)
      inlineE bv env (EReify a e1 e2) = EReify a (inlineE bv env e1) (inlineE bv env e2)
      inlineE bv env (EInt a i) = EInt a i 
      inlineE bv env (EString a s) = EString a s 

      tMap = [ (f,(ts,t)) | (f,ts,t) <- sign ]
      isPpr f = 
          case lookup f tMap of
            Just (ts,t) -> elem TyInput ts 
            _           -> False 
      

fusion :: (Prog a, [(Name,[Type],Type)]) -> (Prog (IDed a), [(Name,[Type],Type)])
fusion (prog_,sign) = undefined 
    where
      prog = assignUnique prog_ 
      tMap = [ (f,(ts,t)) | (f,ts,t) <- sign ]

      idOf e = let IDed i _ = info e in i 

      addRule r = do {(i,p,rs) <- get; put (i,p,r:rs) }
      newName (Name f) = do {(i,p,rs) <- get; put (i+1,p,rs); return (Name $ f ++ "'" ++ show i)}


      checkGenerated f es =
          do {(i,p,rs) <- get; return $ elem (f,map idOf es) p }

      registerGenerated f es =
          do {(i,p,rs) <- get; put (i, (f,map idOf es):p,rs) }



      prettyprintings = 
          filter (\(Decl _ f ps e) -> isPpr f) prog

      layoutings = 
          filter (\(Decl _ f ps e) -> not $ isPpr f) prog

                 
          
      isPpr f = 
          case lookup f tMap of
            Just (ts,t) -> elem TyInput ts 
            _           -> False 
            

partialEval = undefined 