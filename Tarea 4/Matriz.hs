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
-- GRID A MATRIZ Y VICEVERSA
-- ============================================================================

-- Convierte un tipo Grid a una Matriz y las filas cortas se completan con Vacio.
gridAMatriz :: Grid -> Matriz
gridAMatriz g = listArray lims (concat gCompletado)
  where 
    n_filas     = length g
    m_columnas  = maximum (map length g)
    lims        = ((0,0), (n_filas - 1, m_columnas - 1))
    gCompletado = map (\f -> f ++ replicate (m_columnas - length f) Vacio) g

-- Convierte una matriz a un Grid. Operación inversa de gridAMatriz.
-- No voy a eliminar lo completado con Vacio, pues no puedo saber ciertamente
-- cuales estaban originalmente y cuales han podido ser fruto de completar el grid.
matrizAGrid :: Matriz -> Grid
matrizAGrid m = [ [ m ! (i,j) | j <- [0 .. nCols - 1]]
                              | i <- [0 .. nFilas - 1]]
  where (nFilas, nCols) = dimensiones m

-- ============================================================================
-- CONSULTAS A MATRIZ
-- ============================================================================

-- Dimensión de la matriz: (n_filas, n_columnas)
dimensiones :: Matriz -> (Int,Int)
dimensiones m = (f + 1, c + 1)
  where (_, (f, c)) = bounds m

-- Devuelve la celda en la posición indicada de forma segura
celdaEn :: Matriz -> Pos -> Maybe Celda
celdaEn m p 
  | inRange (bounds m) p = Just (m ! p)
  | otherwise            = Nothing

-- Devuelve las posiciones vecinas ortogonalmente siempre que esten dentro
-- de la matriz y no sean Sólidos.
vecinos :: Matriz -> Pos -> [Pos]
vecinos m (i,j) = [ p |
                    p <- [(i-1,j),(i+1,j),(i,j-1),(i,j+1)]
                  , inRange (bounds m) p
                  , (not . esSolido) (m ! p)]

-- Devuelve la lista de posiciones cuyas celdas cumplen un predicado                   
posicionesDe :: (Celda -> Bool) -> Matriz -> [Pos]
posicionesDe q m = [ p | (p,c) <- assocs m, q c ]

-- Devuelve un vector con el numero de celdas sólidas en cada fila 
-- [(fila i, nº solidos en fila i)]  
conteoPorFila :: Matriz -> Array Int Int
conteoPorFila m = accumArray (+) 0 (0, nFila - 1) solidosPorFila
  where
    (nFila, _)     = dimensiones m
    solidosPorFila = [ (f, 1) |
                     ((f, _), celda) <- assocs m
                     , esSolido celda]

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

-- Esquina inferior izquierda de una Celda
posicionMundo :: Matriz  -> Pos -> Vector2
posicionMundo m (i, j) = 
  ( fromIntegral j * anchoBaldosa
  , fromIntegral (f - 1 - i) * altoBaldosa + yBaseNivel)
  where (f , _) = dimensiones m