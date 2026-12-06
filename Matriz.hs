{-# LANGUAGE ViewPatterns #-}
-- ============================================================================
-- Módulo Matriz
--
-- Implementación de matriz de enteros con funciones de utilidad.
-- ============================================================================

module Matriz
    -- TIPOS
  ( Pos
  , Matriz
    -- GRID <-> MATRIZ
  , gridAMatriz
  , matrizAGrid
    -- CONSULTAS DE MATRICES
  , dimensiones
  , celdaEn
  , vecinos
  , posicionesDe
  , conteoPorFila
    -- RECORRIDO EN ANCHURA
  , distancias
  , metaAlcanzable
    -- COORDENADAS DEL MUNDO
  , posicionMundo )
 where

import Data.Array 
import qualified Data.Map as M
import qualified Cola as C
import Tipos (Vector2, esSolido, esMeta, Grid, Celda(..), anchoBaldosa, altoBaldosa, yBaseNivel)
import Clientes (vistaCola)


-- ============================================================================
-- TIPOS 
-- ============================================================================

-- Pos = (Fila, Columna)
type Pos = (Int, Int)
type Matriz = Array Pos Celda

-- ============================================================================
-- GRID <-> MATRIZ 
-- ============================================================================

-- Convierte un tipo Grid a una Matriz y las filas cortas se completan con Vacio.
gridAMatriz :: Grid -> Matriz
gridAMatriz [] = listArray ((0, 0), (-1, -1)) []
gridAMatriz g = listArray lims (concat gCompletado)
  where 
    n_filas     = length g
    m_columnas  = maximum (map length g)
    lims        = ((0,0), (n_filas - 1, m_columnas - 1))
    gCompletado = map (\f -> f ++ replicate (m_columnas - length f) Vacio) g

-- Convierte una Matriz de vuelta a una Grid.
matrizAGrid :: Matriz -> Grid
matrizAGrid m
    | filas <= 0 || cols <= 0 = []
    | otherwise = [ [ m ! (i, j) | j <- [0 .. cols - 1] ] | i <- [0 .. filas - 1] ]
  where
    (filas, cols) = dimensiones m

-- ============================================================================
-- CONSULTAS DE MATRICES 
-- ============================================================================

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

-- ============================================================================
-- RECORRIDO EN ANCHURA 
-- ============================================================================

-- Devuelve un diccionario en el que las claves son las posiciones accesibles
-- desde una inicial, y los valores son el número de pasos para alcanzarlas.
-- Recorrido en anchura con Cola
distancias :: Matriz -> Pos -> M.Map Pos Int
distancias m origen = 
  case celdaEn m origen of
    Just celda | (not . esSolido) celda -> recorridoAnchura dicInicial colaInicial
    _                                   -> M.empty
  where 
    dicInicial  = M.insert origen 0 M.empty
    colaInicial = C.inserta (origen, 0) C.vacia
    
    recorridoAnchura :: M.Map Pos Int -> C.Cola (Pos, Int) -> M.Map Pos Int
    recorridoAnchura dic (vistaCola -> Just ((p, d), r)) = recorridoAnchura nuevoDic nuevaCola
      where
        vecinosActuales = [v | v <- vecinos m p, M.notMember v dic]
        nuevoDic        = foldl (\dicAcum v -> M.insert v (d + 1) dicAcum) dic vecinosActuales
        nuevaCola       = foldl (\colaAcum v -> C.inserta (v, d + 1) colaAcum) r vecinosActuales
    recorridoAnchura dic _ = dic 

-- Decide si la meta es alcanzable desde una posicion origen
metaAlcanzable :: Matriz -> Pos -> Bool
metaAlcanzable m p = any (esMeta . (m !)) alcanzables
  where alcanzables = M.keys $ distancias m p

-- ============================================================================
-- COORDENADAS DEL MUNDO 
-- ============================================================================

-- Calcula la esquina inferior izquierda en el mundo de una celda de la matriz.
posicionMundo :: Matriz -> Pos -> Vector2
posicionMundo m (i, j) =
    let (filas, _) = dimensiones m
        x = fromIntegral j * anchoBaldosa
        y = fromIntegral (filas - 1 - i) * altoBaldosa + yBaseNivel
    in (x, y)
