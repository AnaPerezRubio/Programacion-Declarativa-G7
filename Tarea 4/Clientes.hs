{-# LANGUAGE ViewPatterns #-}

module Clientes
    ( cimaSegura
    , elementos
    , vistaPila
    , invierte
    , evaluaRPN
    , vistaCola
    , longitud
    , concatena
    ) where

import Text.Read 
import qualified Pila as P
import qualified Cola as C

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

-- Invierte el orden de los elementos de una pila usando patrones de vista.
invierte :: P.Pila a -> P.Pila a
invierte = aux P.vacia
  where
    aux acc (vistaPila -> Nothing)      = acc
    aux acc (vistaPila -> Just (x, xs)) = aux (P.apila x acc) xs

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

-- Concatena dos colas manteniendo el orden de sus elementos.
concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c1 c2 = case vistaCola c1 of
    Nothing      -> c2
    Just (x, xs) -> C.inserta x (concatena xs c2)