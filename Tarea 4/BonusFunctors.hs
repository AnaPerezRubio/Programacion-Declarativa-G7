{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module BonusFunctors () where

import qualified Pila as P
import qualified Cola as C
import Clientes (vistaPila, vistaCola)

instance Functor P.Pila where
    fmap _ (vistaPila -> Nothing)      = P.vacia
    fmap f (vistaPila -> Just (x, xs)) = P.apila (f x) (fmap f xs)

instance Functor C.Cola where
    fmap _ (vistaCola -> Nothing)      = C.vacia
    fmap f (vistaCola -> Just (x, xs)) = C.inserta (f x) (fmap f xs)