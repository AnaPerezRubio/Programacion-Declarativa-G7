{-# LANGUAGE ViewPatterns #-}

-- ============================================================================
-- Módulo Clientes
--
-- Interfaz extendida de Pilas y Colas. 
-- ============================================================================

module Clientes (
    -- PILAS
    cimaSegura,
    elementos,
    vistaPila,
    invierte,
    evaluaRPN,
    -- COLAS
    vistaCola,
    longitud,
    concatena
  ) where

import qualified Pila as P
import qualified Cola as C
import Text.Read (readMaybe)

-- ============================================================================
-- PILAS
-- ============================================================================

-- Extrae la cima de una pila de forma segura
cimaSegura :: P.Pila a -> Maybe a
cimaSegura (P.esVacia -> True) = Nothing
cimaSegura p                   = Just (P.cima p)

-- Extrae los elementos de una pila a una lista
elementos :: P.Pila a -> [a]
elementos (P.esVacia -> True) = []
elementos p                   = P.cima p : elementos (P.desapila p)

-- Nothing, si la pila es vacía
-- Just (cima, resto) en caso contrario
vistaPila :: P.Pila a -> Maybe (a, P.Pila a)
vistaPila (P.esVacia -> True) = Nothing
vistaPila p                 = Just (P.cima p, P.desapila p)

-- Invierte los elementos de una pila
-- inspirado en el funcionamiento de 'reverse' para listas
invierte :: P.Pila a -> P.Pila a
invierte p = invierteAux p P.vacia
  where
    invierteAux :: P.Pila a -> P.Pila a -> P.Pila a
    invierteAux (vistaPila -> Just (c, r)) q = invierteAux r (P.apila c q)
    invierteAux _ q                          = q

-- Lee una cadena separada por espacios
-- y evalua la expresión en notacion polaca
evaluaRPN :: String -> Maybe Int
evaluaRPN s = evaluaAux (words s) P.vacia
  where
    evaluaAux :: [String] -> P.Pila Int -> Maybe Int
    evaluaAux [] (vistaPila -> Just (c, (P.esVacia -> True))) = Just c
    evaluaAux ("+":ws) (vistaPila -> Just (c1, (vistaPila -> Just (c2, r)))) 
        = evaluaAux ws (P.apila (c2+c1) r)
    evaluaAux ("-":ws) (vistaPila -> Just (c1, (vistaPila -> Just (c2, r)))) 
        = evaluaAux ws (P.apila (c2-c1) r)
    evaluaAux ("*":ws) (vistaPila -> Just (c1, (vistaPila -> Just (c2, r)))) 
        = evaluaAux ws (P.apila (c2*c1) r)
    evaluaAux (w:ws) p = readMaybe w >>= \n -> evaluaAux ws (P.apila n p)
    evaluaAux _ _      = Nothing

-- ============================================================================
-- COLAS
-- ============================================================================

-- Nothing si esta vacia, Just (primero, resto) en otro caso.
vistaCola :: C.Cola a -> Maybe (a, C.Cola a)
vistaCola (C.esVacia -> True) = Nothing
vistaCola c                   = Just (C.primero c, C.resto c)

-- Devuelve la logitud de una cola.
longitud :: C.Cola a -> Int
longitud (vistaCola -> Just (_, r)) = 1 + longitud r
longitud _                          = 0

-- Pone los elementos de la primera cola y añade los de la segunda.
concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c (vistaCola -> Just (p, r)) = concatena (C.inserta p c) r
concatena c _                          = c