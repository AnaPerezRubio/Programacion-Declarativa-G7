-- ============================================================================
-- Módulo Ranking
--
-- Lógica para la tabla de puntuaciones.
-- ============================================================================

module Ranking
    ( mejorPorJugador
    , ranking
    ) where

import Data.List 
import Data.Ord
import qualified Data.Map as M
import Partida

-- Obtiene la puntuación máxima registrada por cada jugador.
mejorPorJugador :: [Entrada] -> M.Map String Int
mejorPorJugador = foldl (\acc (Entrada nom pts) -> M.insertWith max nom pts acc) M.empty

-- Devuelve las N mejores entradas ordenadas por puntos descendentes y nombre ascendente.
ranking :: Int -> M.Map String Int -> [Entrada]
ranking n m =
    let entradas = [ Entrada nom pts | (nom, pts) <- M.toList m ]
        ordenadas = sortBy (comparing (\e -> (Down (puntos e), nombreJugador e))) entradas
    in take n ordenadas
