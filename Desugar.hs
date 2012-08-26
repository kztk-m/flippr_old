{-# LANGUAGE NoMonomorphismRestriction #-}
module Desugar (desugar) where 

import Data.Graph 
import Data.Unique 

import Control.Monad.State 
import Data.Maybe (fromJust) 

import qualified Data.Traversable as T
import Prelude 

import qualified Data.Map as M 

import Debug.Trace 

import Data.List (nub, intersect, sortBy, (\\)) 
import Data.Function 

import WadlerPpr 

import Typing 
import Syntax 



desugar = inline . superCompile . first assignUnique  
    where
      first f (x,y) = (f x,y)

type IDed a = Maybe (Int,a)

type Env a   = [(Name, TV a)]
data TV a = Thunk (Exp a) [Name] (Env a)
          | Value (Exp a) 
            deriving (Eq,Ord) 

assignUnique :: Prog a -> Prog (IDed a) 
assignUnique prog = flip evalState 0 $ mapM goD prog 
    where
      newID = do { i <- get ; put (i+1) ; return i }
      goD = T.mapM (\a -> do { i <- newID; return $ Just (i,a) } )  
      

      
type EncodedEnv = [(Name, Enc)]
data Enc = EncThunk Int EncodedEnv 
         | EncValue (Exp ()) deriving (Eq,Ord)

{-|
   An implementation of supercompilation specialized to our program.
-}
superCompile :: (Prog (IDed a), [(Name,[Type],Type)]) -> (Prog (IDed a), [(Name,[Type],Type)])
superCompile (prog, sign) = 
    let (_,_,signProg) = 
            execState (mapM (driveD [] [] undefined) mainDecl) (0,M.empty,[])
    in unzip $ rearrange $ reverse $ signProg 
    where
      mainFunc = head [ f | Decl _ f _ _ <- prog ]
      mainDecl = [ d | d@(Decl _ f _ _) <- prog, f == mainFunc ]

      rearrange :: [(Decl a, (Name,[Type],Type))] -> [(Decl a, (Name,[Type],Type))]
      rearrange sprog =
          [ (d,s) | ( (d@(Decl _ f _ _)) ,s) <- sprog, f == mainFunc ]
          ++ sortBy (compare `on` h) [ (d,s) | ( (d@(Decl _ f _ _)) ,s) <- sprog, f /= mainFunc ]
             where h ((Decl _ f _ _),_) = f

      tMap = [ (f,(ts,t)) | (f,ts,t) <- sign ]
      signOf f = case lookup f tMap of 
                   Just t -> t 
                   Nothing -> error $ "The type of " ++ show f ++ " is unknown." 

      idOf e = idOfI (info e)
      idOfI (Just (i,_)) = i 

      encodeEnv :: Env (IDed a) -> EncodedEnv 
      encodeEnv env = [ (x,conv y) | (x,y) <- shallowSort env ] 
          where
            conv (Thunk ex bv env) = EncThunk (idOf ex) (encodeEnv env)
            conv (Value v)         = EncValue (fmap (\_ -> ()) v) 
            shallowSort xs = sortBy (compare `on` fst) xs 
      
      uniqueInt :: State (Int,a,b) Int 
      uniqueInt = do { (i,m,r) <- get; put (i+1,m,r); return i }

      -- encodeIDEnv id []  = (-1,encodeEnv []) 
      -- encodeIDEnv id env = (idOfI id, encodeEnv env) 

      encodeFSargs f sargs = 
          (f, encodeEnv $ zip [ Name $ "_" ++ show i | i <- [1..] ] sargs )

      registerFunc f sargs g = 
          do { (i,m,r) <- get; put (i,M.insert (encodeFSargs f sargs) g m,r) }

      checkRegistered f sargs =
          do { (i,m,r) <- get; return $ M.lookup (encodeFSargs f sargs) m }

      addRule :: c -> State (a,b,[c]) ()
      addRule r = do {(i,p,rs) <- get; put (i,p,r:rs) }


      num (EInt _ i) = i 
      num e          = error $ "Not an integer: " ++ showExp e 

      eraseID = fmap (\_ -> ()) 

      showSArgs sargs = pretty 80 $ brackets $ foldDoc (\x y -> x <> text "," <> y) $ map pprTV sargs

      showEnv env = pretty 80 $ pprEnv env 

      pprEnv env = 
                brackets $
                   foldDoc (\x y -> x <> text "," <> y)
                        $ map (\(x,y) -> text (show x) <> text ":" <> pprTV y ) env 

      pprTV (Thunk e bv env) =  text "<" <> pprExp 0 e <> text "," <+> text (show bv) <> text "," <+> pprEnv env <> text ">"
      pprTV (Value e)        = pprExp 0 e 
      showExp e   = pretty 80 $ pprExp 0 e 

      unName (Name n) = n 

      newName f id sargs =
          case signOf f of 
            (ts,t) | all (\x -> x == TyInput)   ts -> return f -- no room to specialize 
            (ts,t) | null [ 0 | Thunk _ _ _ <- sargs ] 
                 && and [ isSimple v | Value v <- sargs ]  -> 
                     do n <- mapM conv [ v | Value v <- sargs ]
                        return $ Name $ "_" ++ (unName f) ++ "_" ++ concat n
                         where isSimple (ECon _ _ []) = True 
                               isSimple (EInt _ _)    = True 
                               isSimple _             = False 
                               conv (ECon _ c []) = return $ "_C" ++ show c 
                               conv (EInt _ i)    = return $ "_C" ++ show i 
            (ts,t) -> do {i <- uniqueInt; return $ Name $ "_" ++ (unName f) ++ "__" ++ show i}

      newVarName = do { i <- uniqueInt; return $ Name ("_x" ++ show i) }

      alphaRenameI (Decl id f ps e) =
          do { let (ts,t) = signOf f 
             ; (ps',envs) <- fmap unzip $ mapM g $ zip ps ts 
             ; return $ Decl id f ps' (replaceE (concat envs) e) }
          where 
            g (p,TyInput) = alphaRenameIP p 
            g (p,_)       = return (p,[])
            alphaRenameIP (PVar a x) = 
                do { x' <- newVarName 
                   ; return $ (PVar a x', [(x,EVar Nothing x' [])]) }
            alphaRenameIP (PCon a c ps) =
                do { (ps',envs') <- fmap unzip $ mapM alphaRenameIP ps 
                   ; return $ (PCon a c ps', concat envs') }

--      driveD :: [TV (IDed a)] -> [Name] -> Name -> Decl (IDed a) 
--                -> State (Int, M.Map (Int,EncodedEnv (IDed a)) Name, [(Decl (IDed a), (Name,[Type],Type))]) ()

      driveD [] _ _ (Decl a f ps e) =
          do { let (ts,t) = signOf f 
             ; let bv     = nub $ concatMap freeVarsP ps
             ; e' <- driveE bv [] e 
             ; addRule ((Decl a f ps e'), (f,ts,t)) }
      driveD sargs fvs g (Decl a f ps e) =
          let (ts,t) = signOf f 
              sps    = [ p | (p,t) <- zip ps ts, t /= TyInput ]
              dps    = [ p | (p,t) <- zip ps ts, t == TyInput ]
              env = sortBy (compare `on` fst) $ zip [ x | PVar _ x <- sps ] sargs
              bv     = nub $ fvs ++ concatMap freeVarsP dps
          in do { e' <- driveE bv env e 
--                ; trace (">>>> "++ showEnv env ++ " " ++ (pretty 80 $ (foldDoc (<+>) (map pprPat dps))) ++ " " ++ show fvs ++ "\n>>>> " ++ showExp e ++ "\n>>>> -> " ++ showExp e' ++"\n\n") (return ())
                ; addRule ( Decl a g ([PVar Nothing n | n <- fvs]++dps) e'
                          , (g, [TyInput | _ <- fvs] ++ [t | t <- ts, t == TyInput ],t)) }


      restrictBv  e bv   = bv `intersect` freeVars e
      restrictEnv e env  = [ (x,v) | (x,v) <- env, x `elem` freeVars e ]

      deepFV e env = let v = freeVars e 
                     in v ++ concat [ freeVarsT e' | x <- v, Just e' <- [lookup x env] ]
          where freeVarsT (Thunk e bv env) = deepFV e env 
                freeVarsT (Value e)        = [] 

      driveE bv env (EVar id f es) 
          | Just v <- lookup f env -- f is a variable for document or context 
              = case v of 
                  Thunk e' bv' env' ->
                      driveE bv' env' e'
                  Value e' ->
                      return e' 
          | f `elem` bv -- f is an input variable (not reachable0
              = return $ EVar id f es -- leave it 
          | otherwise  -- f is a function call 
              = do { let (ts,t) = signOf f 
                   ; let resolveD (EVar _ y []) =
                             return $ fromJust $ lookup y env 
                         resolveD e =
                             return $ Thunk e (deepFV e env `intersect` bv) (restrictEnv e env)
                         resolveC e = 
                             do v <- driveE (restrictBv e bv) (restrictEnv e env) e
                                return $ Value v 
                         -- resolveC (EVar _ y []) =
                         --     fromJust $ lookup y env 
                         -- resolveC e = 
                         --     Value e                              
                         freeVarsT (Thunk e bv env) = deepFV e env 
                         freeVarsT (Value e)        = [] 
                   ; sargs <- sequence [ case t of { TyDocument -> resolveD e; TyContext -> resolveC e }
                                                      | (e,t) <- zip es ts, t /= TyInput ]
                   ; let dargs = [ e | (e,t) <- zip es ts, t == TyInput ]
                   ; let freeInputVars = bv `intersect` (nub $ concatMap freeVarsT sargs) -- nub is not necessary because of linearity 
                   ; y <- checkRegistered f sargs -- id envRestricted
                   ; let gcall g = EVar Nothing g ([EVar Nothing n [] | n <- freeInputVars ]++dargs)
--                   ; trace ("SArgs> " ++ showSArgs sargs) (return ())
--                   ; trace (showEnv env ++ "," ++ show bv ++ " :- " ++ showExp (EVar id f es) ++ "\n  ->" ++ showExp (gcall (Name "XXX"))) (return ()) 
                   ; case y of 
                       Just g -> return $ gcall g 
                       Nothing -> 
                           do { g <- newName f id sargs 
                              ; registerFunc f sargs g -- id envRestricted g 
                              ; mapM_ (driveD sargs freeInputVars g <=< alphaRenameI) [ d | d@(Decl _ f' _ _) <- prog, f'==f ] 
                              ; return $ gcall g 
                              } 
                   } 
              
      driveE bv env (ECon a c es) = liftM  (ECon a c) $ mapM (driveE bv env) es 
      driveE bv env (EPrim a s es) =
          case (unName s) of 
            "==" -> 
                do { [e1,e2] <- mapM (driveE bv env) es 
                   ; return $ conv (eraseID e1 == eraseID e2) }
            "/=" -> 
                do { [e1,e2] <- mapM (driveE bv env) es 
                   ; return $ conv (eraseID e1 /= eraseID e2) }
            "<" ->
                do { [e1,e2] <- mapM (driveE bv env) es
                   ; return $ conv (num e1 < num e2) }
            ">" ->
                do { [e1,e2] <- mapM (driveE bv env) es 
                   ; return $ conv (num e1 > num e2) }
            "<=" ->
                do { [e1,e2] <- mapM (driveE bv env) es
                   ; return $ conv (num e1 <= num e2) }
            ">=" -> 
                do { [e1,e2] <- mapM (driveE bv env) es 
                   ; return $ conv (num e1 >= num e2) }
            "not" ->
                do { [e] <- mapM (driveE bv env) es 
                   ; return $ conv (eraseID e == eraseID (conv False)) }
            _ ->  liftM  (EPrim a s) $ mapM (driveE bv env) es 
          where
            conv True  = ECon Nothing (Name "True") []
            conv False = ECon Nothing (Name "False") []

      driveE bv env (EIf a e1 e2 e3) = 
          do { e1' <- driveE bv env e1 
             ; case e1' of 
                 ECon _ (Name "True") [] -> 
                     driveE bv env e2 
                 ECon _ (Name "False") [] ->
                     driveE bv env e3 
                 _ ->
                     error $ "Not speified well " ++ showEnv env ++ "\n" ++ showExp e1 }
      driveE bv env (ESeq a e1 e2)   = liftM2 (ESeq a) (driveE bv env e1) (driveE bv env e2)
      driveE bv env (EText a e)      = liftM  (EText a) (driveE bv env e)
      driveE bv env (EReify a e1 e2) = liftM2 (EReify a) (driveE bv env e1) (driveE bv env e2)
      driveE bv env (EAltL a e1 e2)  = liftM2 (EAltL a)  (driveE bv env e1) (driveE bv env e2)
      driveE bv env (EInt a i)       = return $ EInt a i 
      driveE bv env (EString a i)    = return $ EString a i 


replaceE :: [(Name,Exp a)] -> Exp a -> Exp a 
replaceE env e = go e 
    where
      go (EVar a f []) = 
          case lookup f env of Just v  -> v 
                               Nothing -> EVar a f []
      go (EVar a f xs)    = EVar a f (map go xs)
      go (ECon a f xs)    = ECon a f (map go xs)
      go (EPrim a f xs)   = EPrim a f (map go xs) 
      go (EIf a e1 e2 e3) = EIf a (go e1) (go e2) (go e3)
      go (ESeq a e1 e2)   = ESeq a (go e1) (go e2) 
      go (EText a e)      = EText a (go e)
      go (EReify a e1 e2) = EReify a (go e1) (go e2)
      go (EAltL a e1 e2)  = EAltL  a (go e1) (go e2)
      go (EInt a i)       = EInt a i 
      go (EString a s)    = EString a s 

{-| 
  Inlining function 
-}
inline :: (Prog a, [(Name,[Type],Type)]) -> (Prog a, [(Name,[Type],Type)])
inline (prog, sign) = ( inlinedProg++unprocedProg, sign )
    where
      -- inlinedProg = [ inlineD d | 
      --                 d@(Decl _ f _ _) <- prog, 
      --                 isPpr f || isRecursive f || not (takeDocuments f) ]
      mainFunc = head [ f | Decl _ f _ _ <- prog ]

      inlinedProg = 
          [ inlineD d | d@(Decl _ f _ _) <- prog, not (inlinable f) ]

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

      -- Inlinable functions (1) do not have pattern matches in any arguments
      --                     (2) are not recursive 
      --                     (3) takes more than one argument 
      --                            
      inlinable :: Name -> Bool 
      inlinable f 
          | f == mainFunc 
              = False 
          | [ps] <- [ ps | Decl _ g ps _ <- prog, g == f ]
                 = null [ c | PCon _ c _ <- ps ]
                   &&  not (isRecursive f) &&  not (null ps)
          | otherwise = False 

      -- takeDocuments f = 
      --     case lookup f tMap of 
      --       Just (ts,t) ->
      --           not $ null [ 1 | TyDocument <- ts ]
      --       Nothing -> 
      --           False 

      inlineD (Decl i f ps e) = Decl i f ps (inlineE (concatMap freeVarsP ps) [] e)

      inlineE bv env (EVar a f es) 
          | f `elem` bv = 
              EVar a f es 
          | f `elem` (map fst env) = 
              fromJust $ lookup f env 
          | inlinable f = 
              case [ (ps',e') | Decl _ f' ps' e' <- prog, f' == f  ] of 
                [(ps',e')] -> -- ps' must be variables
                    let newEnv = zip [ x | PVar _ x <- ps' ] (map (inlineE bv env ) es) 
                    in inlineE [] newEnv e' 
                [] ->
                    error $ "No such function: " ++ show f ++ ".\n"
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
      -- inlineE bv env (ELine a) = ELine a 
      -- inlineE bv env (EGroup a e) = EGroup a (inlineE bv env e)
      -- inlineE bv env (ENest a e1 e2) = ENest a (inlineE bv env e1) (inlineE bv env e2)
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



      

-- -- deprecated 
-- fusion :: (Prog a, [(Name,[Type],Type)]) -> Prog (IDed a)
-- fusion (prog_,sign) = 
--     let (prog',(_,_,prog'')) = 
--             runState (mapM procD prettyprintings) (0,[],[]) 
--         fusedProg = prog' ++ prog'' 
--         unprocedProg =
--           [ d | d@(Decl _ f _ _) <- prog, not (elem f lhs), elem f rhs ]
--           where
--             lhs = [ f | Decl _ f _ _ <- fusedProg ]
--             rhs = concat [ freeVarsRHS d | d <- fusedProg ] 
--     in fusedProg ++ unprocedProg
--     where
--       prog = assignUnique prog_ 
--       tMap = [ (f,(ts,t)) | (f,ts,t) <- sign ]

--       idOf e = let Just (i,_) = info e in i 

--       addRule :: c -> State (a,b,[c]) ()
--       addRule r = do {(i,p,rs) <- get; put (i,p,r:rs) }
--       newName (Name f) = do {(i,p,rs) <- get; put (i+1,p,rs); return (Name $ f ++ "'" ++ show i)}


--       checkGenerated f es =
--           do {(i,p,rs) <- get; return $ lookup (f,map idOf es) p }

--       registerGenerated f es g =
--           do {(i,p,rs) <- get; put (i, ((f,map idOf es),g):p,rs) }

--       prettyprintings = 
--           filter (\(Decl _ f ps e) -> isPpr f) prog

--       layoutings = 
--           filter (\(Decl _ f ps e) -> not $ isPpr f) prog

--       procD (Decl a f ps e) = 
--           do { e' <- procE e 
--              ; return $ Decl a f ps e' }

--       procE (EVar a f es)
--           | not (isPpr f) && takeDocuments f =
--               do { let fvs = nub $ concatMap freeVars es -- nub is not necessary because of linearity 
--                  ; v <- checkGenerated f es 
--                  ; case v of 
--                      Just g ->
--                          return $ EVar Nothing g [EVar Nothing n [] | n <- fvs]
--                      Nothing -> -- FIXME: Consider contextual information
--                          do { g <- newName f
--                             ; registerGenerated f es g 
--                             ; let (body,ps) = head $ 
--                                                [ (e,ps) | Decl _ g ps e <- prog, g==f]
--                             ; let ys = [ n | PVar _ n <- ps ]
--                             ; e' <- genE (zip ys es) body 
--                             ; addRule (Decl Nothing g [PVar Nothing n | n <- fvs] e') 
--                             ; return $ EVar Nothing g [EVar Nothing n [] | n <- fvs ] }
--                  }
--           | isPpr f =
--               fmap (EVar a f) $ mapM procE es 
--       procE (ECon a f es)    = fmap (ECon a f) $ mapM procE es 
--       procE (EIf a e1 e2 e3) = liftM3 (EIf a) (procE e1) (procE e2) (procE e3)
--       procE (EPrim a f es)   = fmap (ECon a f) $ mapM procE es 
--       procE (ESeq a e1 e2)   = liftM2 (ESeq a) (procE e1) (procE e2)
--       procE (ELine a)        = return $ ELine a 
--       procE (EGroup a e)     = fmap (EGroup a) (procE e) 
--       procE (ENest a e1 e2)  = liftM2 (ENest a) (procE e1) (procE e2)
--       procE (EText a e)      = fmap (EText a) (procE e)
--       procE (EAltL a e1 e2)  = liftM2 (EAltL a) (procE e1) (procE e2)
--       procE (EReify a e1 e2) = liftM2 (EReify a) (procE e1) (procE e2)
--       procE (EInt a i)       = return $ EInt a i 
--       procE (EString a s)    = return $ EString a s 
          
--       genE env (EVar a f es) =
--           case lookup f env of 
--             Just e' -> procE e' 
--             Nothing -> -- FIXME: Consider contextual information
--                 if not (isPpr f) && takeDocuments f then 
--                     let es' = [ fromJust $ lookup y env | EVar _ y _ <- es ]
--                     in procE (EVar Nothing f es') 
--                 else -- is it really needed ?
--                     liftM (EVar a f) (mapM (genE env) es)
--       genE env (ECon a f es)    = liftM (ECon a f) $ mapM (genE env) es
--       genE env (EIf a e1 e2 e3) = liftM3 (EIf a) (genE env e1) (genE env e2) (genE env e3)
--       genE env (EPrim a f es)   = liftM (EPrim a f) $ mapM (genE env) es 
--       genE env (ESeq a e1 e2)   = liftM2 (ESeq a) (genE env e1) (genE env e2)
--       genE env (ELine a)        = return $ ELine a 
--       genE env (EGroup a e)     = liftM (EGroup a) (genE env e)
--       genE env (ENest a e1 e2)  = liftM2 (ENest a) (genE env e1) (genE env e2)
--       genE env (EText a e)      = liftM (EText a) (genE env e)
--       genE env (EAltL a e1 e2)  = liftM2 (EAltL a) (genE env e1) (genE env e2)
--       genE env (EReify a e1 e2) = liftM2 (EReify a) (genE env e1) (genE env e2)
--       genE env (EInt a i)       = return $ EInt a i 
--       genE env (EString a s)    = return $ EString a s
           

--       takeDocuments f = 
--           case lookup f tMap of 
--             Just (ts,t) ->
--                 not $ null [ 1 | TyDocument <- ts ]
--             Nothing -> 
--                 False                  
          
--       isPpr f = 
--           case lookup f tMap of
--             Just (ts,t) -> elem TyInput ts 
--             _           -> False 

-- partialEval :: Show a => (Prog a, [(Name,[Type],Type)]) -> (Prog (IDed a), [(Name,[Type],Type)])
-- partialEval (prog_, sign) =
--     let (_,_,progs') = execState (mapM (driveD [] [] []) mainDecl) (0,[],[])
--     in unzip $ rearrange $ reverse $ progs'
--     where
--       mainFunc = head [ f | Decl _ f _ _ <- prog ]
--       mainDecl = [ d | d@(Decl _ f _ _) <- prog, f == mainFunc ]


--       rearrange :: [(Decl a, (Name,[Type],Type))] -> [(Decl a, (Name,[Type],Type))]
--       rearrange sprog =
--           [ (d,s) | ( (d@(Decl _ f _ _)) ,s) <- sprog, f == mainFunc ]
--           ++ sortBy (compare `on` h) [ (d,s) | ( (d@(Decl _ f _ _)) ,s) <- sprog, f /= mainFunc ]
--              where h ((Decl _ f _ _),_) = f

--       prog = assignUnique prog_ 
--       tMap = [ (f,(ts,t)) | (f,ts,t) <- sign ]
--       signOf f = case lookup f tMap of 
--                    Just t -> t 
--                    Nothing -> error $ "The type of " ++ show f ++ " is unknown." 

--       idOf e = let Just (i,_) = info e in i 

--       addRule :: c -> State (a,b,[c]) ()
--       addRule r = do {(i,p,rs) <- get; put (i,p,r:rs) }
--       --      newName (Name f) = do {(i,p,rs) <- get; put (i+1,p,rs); return (Name $ f ++ "_" ++ show i)}
    
--       newName (Name f) sargs sargs_env  = do rs <- fmap concat $ mapM h sargs
--                                              es <- fmap concat $ mapM (h . snd) sargs_env
--                                              return $ Name $ f ++ rs ++ if null sargs_env then "" else  "__" ++ es
--           where
--             h (Left e)  = return $ "_D" ++ show (idOf e)
--             h (Right e) = fmap ("_C" ++) $ enc (eraseID e)

--             enc (ECon _ c []) = return $ show c 
--             enc (EInt _ i)    = return $ show i 
--             enc _             = do {(i,p,rs) <- get; put (i+1,p,rs); return ("x"++ show i)}


--       val (Left e)  = Left $ idOf e     -- Documents 
--       val (Right e) = Right $ eraseID e -- Contexts 

--       checkGenerated f env es =
--           do {(i,p,rs) <- get; return $ lookup (f,map val es,map (\(x,y) -> (x,val y)) env) p }

--       registerGenerated f env es g =
--           do {(i,p,rs) <- get; put (i, ((f,map val es,map (\(x,y) -> (x,val y)) env),g):p,rs) }
      
--       conv True  = ECon Nothing (Name "True") []
--       conv False = ECon Nothing (Name "False") []

--       num (EInt _ i) = i 
--       num e          = error $ "Not an integer: " ++ show e 

--       eraseID = fmap (\_ -> ()) 

--       showEnv env = pretty 80 $ brackets $
--                      foldDoc (\x y -> x <> text "," <> y)
--                                 $ map (\(x,y) -> text (show x) <> text "->" <> case y of { Left z -> text "Left" <+> pprExp 0 z; Right z -> text "Right" <+> pprExp 0 z}) env 
     
--       showSArgs sargs = pretty 80 $ brackets $ 
--                           foldDoc (\x y -> x <> text "," <> y)
--                                 $ map (\y -> case y of { Left z -> text "Left" <+> pprExp 0 z; Right z -> text "Right" <+> pprExp 0 z}) sargs 

--       showDArgs dargs = pretty 80 $ brackets $ 
--                           foldDoc (\x y -> x <> text "," <> y) 
--                                 $ map (pprExp 0) dargs 

--       -- fromJust' (Just x) = x 
--       -- fromJust' _ = error "Are you kidding me?" 

--       -- driveD :: [Either (Exp (IDed a)) (Exp (IDed a))]
--       --           -> Decl (IDed a)
--       --           -> State (Int, [((Name,[Either Int (Exp ())]),Name)], [(Decl (IDed a), (Name,[Type],Type))]) ()
--       driveD [] _ _ (Decl a f ps e) =
--           do { let (ts,t) = signOf f 
--              ; let bv = nub $ concatMap freeVarsP ps -- nub is not necessary 
--              ; e' <- driveE bv [] e
--              ; addRule ((Decl a f ps e'), (f,ts,t))}
--       driveD sargs fvs sargs_env (Decl a f ps e) = trace ("> " ++ showSArgs sargs ++ "\n" ++ show f) $ 
--           let (ts,t) = signOf f 
--               sps = [ p | (p,t) <- zip ps ts, t /= TyInput ]
--               dps = [ p | (p,t) <- zip ps ts, t == TyInput ]
--               env = sortBy (compare `on` fst) $ zip [ x | PVar _ x <- sps ] sargs
--               bv  = nub $ fvs ++ concatMap freeVarsP dps -- nub is not necessary 
-- --              fvs = nub $ concatMap freeVars [ e | Left e <- sargs ] -- nub is not necessary because of linearity 
--           in -- trace (showEnv env ++ "\n") $ 
--             do { g <- fmap fromJust $ checkGenerated f sargs_env sargs
--                -- ; registerGenerated f sargs g 
--                ; e' <- driveE bv env e
--                ; addRule ( Decl a g ([PVar Nothing n | n <- fvs]++dps) e', 
--                                     (g, [TyInput | _ <- fvs] ++ [t | t <- ts, t == TyInput ],t)) 
--                }

--       driveE bv env e = do { e' <- driveE' bv env e
--                            ; trace (">>" ++showEnv env ++ "\n>>" ++ (pretty 80 $ group $ 
--                                     pprExp 0 e </> text "-> " <> nest 4 (pprExp 0 e'))++ "\n") $ return ()
--                            ; return e' }


--       driveE' bv env (EVar a f es) = -- trace (">>" ++showEnv env ++ "\n" ++ show (pretty 80 $ pprExp 0  (EVar a f es)) ++ "\n\n") $ 
--           case lookup f env of 
--             Just (Left e) -> 
--                 return e -- really correct? 
--             Just (Right e) ->
--                 return e -- e is a tree or a integer or a string 
--             Nothing | elem f bv -> -- f is an input variable----es must be []
--                 return $ EVar a f es 
--             Nothing | not (elem f bv) -> -- f may be other function call
--                 do { es' <- mapM (driveE bv env) es
--                    ; let (ts,t) = signOf f 
--                    ; let sargs = [ case t of { TyDocument -> Left e; TyContext -> Right e }
--                                              | (e,t) <- zip es' ts, t /= TyInput ]
--                    ; let orig_sargs = [ case t of { TyDocument -> Left e; TyContext -> Right e }
--                                              | (e,t) <- zip es ts, t /= TyInput ]
--                    ; let dargs = [ e | (e,t) <- zip es' ts, t == TyInput]
--                    ; let freeContextDocVars = map fst env `intersect` (nub $ concatMap freeVars [ e | Left e <- orig_sargs ])
--                    ; let freeInputVars = bv `intersect` (nub $ concatMap freeVars [ e | Left e <- sargs ]) -- nub is not necessary because of linearity 
--                    ; let sargs_env = sortBy (compare `on` fst) $ [ (x, fromJust $ lookup x env) | x <- freeContextDocVars ]
--                    ; v <- checkGenerated f sargs_env sargs 
--                    ; let gcall g = EVar a g ([EVar Nothing n [] | n <- freeInputVars ]++dargs)
--                    --                   ; trace (">>>"++showDArgs dargs ++ " "++showSArgs sargs++ " " ++ " <<" ++  (pretty 80 $ pprExp 0 $ (EVar a f es')) ++ ">> "  ++(pretty 80 $ pprExp 0 $ gcall (Name "XXX"))) (return ()) 
--                    ; case v of 
--                        Just g -> return $ gcall g
--                        Nothing -> 
--                            do { g <- if null sargs then return f else newName f sargs sargs_env 
--                               ; registerGenerated f sargs_env sargs g 
--                               ; mapM_ (driveD sargs freeInputVars sargs_env) [ d | d@(Decl _ f' _ _) <- prog, f'==f ]                             
--                               ; return $ gcall g }
--                    }
            

--       driveE' bv env (ECon  a c es)   = liftM  (ECon a c) $ mapM (driveE bv env) es 
--       driveE' bv env (EPrim a (Name s) es) = 
--           case s of 
--             "==" -> 
--                 do { [e1,e2] <- mapM (driveE bv env) es 
--                    ; return $ conv (eraseID e1 == eraseID e2) }
--             "/=" -> 
--                 do { [e1,e2] <- mapM (driveE bv env) es 
--                    ; return $ conv (eraseID e1 /= eraseID e2) }
--             "<" ->
--                 do { [e1,e2] <- mapM (driveE bv env) es
--                    ; return $ conv (num e1 < num e2) }
--             ">" ->
--                 do { [e1,e2] <- mapM (driveE bv env) es 
--                    ; return $ conv (num e1 > num e2) }
--             "<=" ->
--                 do { [e1,e2] <- mapM (driveE bv env) es
--                    ; return $ conv (num e1 <= num e2) }
--             ">=" -> 
--                 do { [e1,e2] <- mapM (driveE bv env) es 
--                    ; return $ conv (num e1 >= num e2) }
--             "not" ->
--                 do { [e] <- mapM (driveE bv env) es 
--                    ; return $ conv (eraseID e == eraseID (conv False)) }
--             _ ->  liftM  (EPrim a $ Name s) $ mapM (driveE bv env) es 
--       driveE' bv env (EIf a e1 e2 e3) = 
--           do { e1' <- driveE bv env e1 
--              ; case e1' of 
--                  ECon _ (Name "True") [] -> 
--                      driveE bv env e2 
--                  ECon _ (Name "False") [] ->
--                      driveE bv env e3 
--                  _ ->
--                      error $ "Not speified " ++ show env ++ "\n" ++ show e1 }
--       driveE' bv env (ESeq a e1 e2)   = liftM2 (ESeq a) (driveE bv env e1) (driveE bv env e2)
--       driveE' bv env (EText a e)      = liftM  (EText a) (driveE bv env e)
--       driveE' bv env (EReify a e1 e2) = liftM2 (EReify a) (driveE bv env e1) (driveE bv env e2)
--       driveE' bv env (EAltL a e1 e2)  = liftM2 (EAltL a)  (driveE bv env e1) (driveE bv env e2)
--       driveE' bv env (EInt a i)       = return $ EInt a i 
--       driveE' bv env (EString a i)    = return $ EString a i 

                
            
                
             
          