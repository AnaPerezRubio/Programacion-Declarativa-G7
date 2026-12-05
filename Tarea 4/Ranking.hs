-- ============================================================================
-- Módulo Ranking
--
-- Lógica para la tabla de puntuaciones.
-- ============================================================================

module Ranking
  ( mejorPorJugador
  , ranking
  ) where

import qualified Data.Map as M
import Partida (Entrada(..), mejoresPuntuaciones)

-- ============================================================================
-- CLASIFICACIÓN
-- ============================================================================

-- Crea un diccionario con la partida con mejor puntuacion de cada jugador
mejorPorJugador :: [Entrada] -> M.Map String Int
mejorPorJugador = foldr (\(Entrada n p) -> M.insertWith max n p) M.empty

-- Devuelve las n primeras entradas. En caso de igualdad de puntos,
-- se ordena por nombre (M.toList ya ordena por nombre)
ranking :: Int -> M.Map String Int -> [Entrada]
ranking n mejores = mejoresPuntuaciones n [ Entrada nombre p 
                                          | (nombre, p) <- M.toList mejores ]
