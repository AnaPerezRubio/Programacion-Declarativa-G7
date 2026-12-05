{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE ViewPatterns #-} 
-- ======================================================
-- MÓDULO FUNCTORES
--
-- Bonus: instancias de Functor para Pila y Cola.
-- ======================================================
module Functores where

import qualified Pila as P 
import qualified Cola as C
import qualified Dic as D
import Clientes( vistaPila, vistaCola )

instance Functor P.Pila where
  fmap f (vistaPila -> Just (x, r)) = P.apila (f x) (fmap f r)
  fmap _ _                          = P.vacia
  
instance Functor C.Cola where
  fmap f cola = aux cola C.vacia
    where
      aux (vistaCola -> Just(p, r)) acum = aux r (C.inserta (f p) acum)
      aux _ acum                         = acum
