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

-- Devuelve Just con la cima de la pila o Nothing si está vacía.
cimaSegura :: P.Pila a -> Maybe a
cimaSegura p
    | P.esVacia p = Nothing
    | otherwise   = Just (P.cima p)

-- Extrae todos los elementos de la pila desde la cima hasta el fondo.
elementos :: P.Pila a -> [a]
elementos p
    | P.esVacia p = []
    | otherwise   = P.cima p : elementos (P.desapila p)

-- Vista segura de la cima y el resto de una pila.
vistaPila :: P.Pila a -> Maybe (a, P.Pila a)
vistaPila p
    | P.esVacia p = Nothing
    | otherwise   = Just (P.cima p, P.desapila p)

-- Invierte los elementos de una pila
-- inspirado en el funcionamiento de 'reverse' para listas
invierte :: P.Pila a -> P.Pila a
invierte p = invierteAux p P.vacia
  where
    invierteAux :: P.Pila a -> P.Pila a -> P.Pila a
    invierteAux (vistaPila -> Just (c, r)) q = invierteAux r (P.apila c q)
    invierteAux _ q                          = q

-- Evalúa una expresión aritmética en notación polaca inversa.
evaluaRPN :: String -> Maybe Int
evaluaRPN expr = procesar (words expr) P.vacia
  where
    procesar [] p = case vistaPila p of
        Just (res, resto) | P.esVacia resto -> Just res
        _                                   -> Nothing
    procesar (tok:toks) p
        | tok == "+" = operar (+) toks p
        | tok == "-" = operar (-) toks p
        | tok == "*" = operar (*) toks p
        | otherwise  = case readMaybe tok of
            Just n  -> procesar toks (P.apila n p)
            Nothing -> Nothing

    operar op toks p = do
        (der, p1) <- vistaPila p
        (izq, p2) <- vistaPila p1
        procesar toks (P.apila (izq `op` der) p2)

-- ============================================================================
-- COLAS 
-- ============================================================================

-- Vista segura del primer elemento y el resto de una cola.
vistaCola :: C.Cola a -> Maybe (a, C.Cola a)
vistaCola c
    | C.esVacia c = Nothing
    | otherwise   = Just (C.primero c, C.resto c)

-- Calcula el número de elementos de una cola.
longitud :: C.Cola a -> Int
longitud c = case vistaCola c of
    Nothing      -> 0
    Just (_, cs) -> 1 + longitud cs

-- Pone los elementos de la primera cola y añade los de la segunda.
concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c (vistaCola -> Just (p, r)) = concatena (C.inserta p c) r
concatena c _                          = c
