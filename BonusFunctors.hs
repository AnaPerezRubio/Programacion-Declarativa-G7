{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module BonusFunctors where

import qualified Pila as P
import qualified Cola as C
import Clientes (vistaPila, vistaCola)

-- Aplica f a cada elemento de la pila
instance Functor P.Pila where
  fmap f (vistaPila -> Just (x, r)) = P.apila (f x) (fmap f r)
  fmap _ _                          = P.vacia
  
-- Aplica f a cada elemento de la cola
instance Functor C.Cola where
  fmap f cola = aux cola C.vacia
    where
      aux (vistaCola -> Just (p, r)) acum = aux r (C.inserta (f p) acum)
      aux _ acum                          = acum
