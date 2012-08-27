{-|
A module for Compos by
B. Bringert and A. Ranta: A pattern for almost compositional functions

However, we do not use any forall type here because 
we do not want to use it for GADTs.
-}

module Composable where 

import Control.Monad
import Control.Monad.Identity 
import Control.Applicative
import Data.Monoid 

class Composable a where 
    compos :: Applicative f =>
              (a -> f a) -> a -> f a

composOp :: Composable a => (a -> a) -> a -> a
composOp f = runIdentity . compos (Identity . f) 

composFold :: (Composable a, Monoid o) => (a -> o) -> a -> o 
composFold f = getConst . compos (Const . f)

composM :: (Composable a, Monad m) => (a -> m a) -> a -> m a
composM f = unwrapMonad . compos (WrapMonad . f)
