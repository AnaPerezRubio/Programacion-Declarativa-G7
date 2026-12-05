module Matriz
    ( Pos
    , Matriz
    , gridAMatriz
    , matrizAGrid
    , dimensiones
    , celdaEn
    , vecinos
    , posicionesDe
    , conteoPorFila
    , distancias
    , metaAlcanzable
    , posicionMundo
    ) where

import Data.Array
import qualified Data.Map as M
import qualified Cola as C
import Tipos

type Pos = (Int, Int)
type Matriz = Array Pos Celda

-- Convierte una Grid en una Matriz rellenando filas cortas con Vacio.
gridAMatriz :: Grid -> Matriz
gridAMatriz [] = listArray ((0, 0), (-1, -1)) []
gridAMatriz g  = listArray ((0, 0), (filas - 1, cols - 1)) elementosMat
  where
    filas = length g
    cols  = maximum (0 : map length g)
    elementosMat = [ celdaEnLista fila j | fila <- g, j <- [0 .. cols - 1] ]
    celdaEnLista xs j
        | j < length xs = xs !! j
        | otherwise     = Vacio

-- Convierte una Matriz de vuelta a una Grid.
matrizAGrid :: Matriz -> Grid
matrizAGrid m
    | filas <= 0 || cols <= 0 = []
    | otherwise = [ [ m ! (i, j) | j <- [0 .. cols - 1] ] | i <- [0 .. filas - 1] ]
  where
    (filas, cols) = dimensiones m

-- Devuelve las dimensiones (filas, columnas) de la matriz.
dimensiones :: Matriz -> (Int, Int)
dimensiones m =
    let ((r0, c0), (r1, c1)) = bounds m
    in if r1 < r0 || c1 < c0 then (0, 0) else (r1 - r0 + 1, c1 - c0 + 1)

-- Devuelve Just con la celda en una posición o Nothing si está fuera.
celdaEn :: Matriz -> Pos -> Maybe Celda
celdaEn m p
    | inRange (bounds m) p = Just (m ! p)
    | otherwise            = Nothing

-- Devuelve los vecinos ortogonales transitables dentro de la matriz.
vecinos :: Matriz -> Pos -> [Pos]
vecinos m (i, j) =
    [ p | p <- [(i - 1, j), (i + 1, j), (i, j - 1), (i, j + 1)]
        , Just c <- [celdaEn m p]
        , not (esSolido c) ]

-- Devuelve las posiciones que cumplen un predicado ordenadas por filas.
posicionesDe :: (Celda -> Bool) -> Matriz -> [Pos]
posicionesDe predCelda m = [ p | (p, c) <- assocs m, predCelda c ]

-- Cuenta las celdas sólidas de cada fila mediante accumArray.
conteoPorFila :: Matriz -> Array Int Int
conteoPorFila m =
    let (filas, _) = dimensiones m
        limites    = if filas <= 0 then (0, -1) else (0, filas - 1)
    in accumArray (+) 0 limites [ (i, 1) | ((i, _), c) <- assocs m, esSolido c ]

-- Calcula la distancia mínima en pasos desde un origen a todas las celdas alcanzables.
distancias :: Matriz -> Pos -> M.Map Pos Int
distancias m origen = case celdaEn m origen of
    Just c | not (esSolido c) -> bfs (C.inserta origen C.vacia) (M.singleton origen 0)
    _                         -> M.empty
  where
    bfs cola visitados
        | C.esVacia cola = visitados
        | otherwise =
            let actual = C.primero cola
                restoC = C.resto cola
                dist   = visitados M.! actual
                nuevos = [ v | v <- vecinos m actual, M.notMember v visitados ]
                vis'   = foldl (\acc v -> M.insert v (dist + 1) acc) visitados nuevos
                cola'  = foldl (flip C.inserta) restoC nuevos
            in bfs cola' vis'

-- Indica si alguna celda META es alcanzable desde el origen.
metaAlcanzable :: Matriz -> Pos -> Bool
metaAlcanzable m origen =
    let dists = distancias m origen
    in any (\p -> M.member p dists) (posicionesDe (== META) m)

-- Calcula la esquina inferior izquierda en el mundo de una celda de la matriz.
posicionMundo :: Matriz -> Pos -> Vector2
posicionMundo m (i, j) =
    let (filas, _) = dimensiones m
        x = fromIntegral j * anchoBaldosa
        y = fromIntegral (filas - 1 - i) * altoBaldosa + yBaseNivel
    in (x, y)