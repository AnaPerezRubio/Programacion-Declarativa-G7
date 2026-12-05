module Partida
    ( Partida(..)
    , Entrada(..)
    , serializarPartida
    , parsearPartida
    , serializarEntrada
    , parsearEntrada
    , parsearLeaderboard
    ) where

import Tipos
import Text.Read
import Data.List

data Partida = Partida
  { nivelGuardado      :: Int
  , vidasGuardadas     :: Int
  , puntuacionGuardada :: Int
  } deriving (Eq, Show)

data Entrada = Entrada { nombreJugador :: String, puntos :: Int }
  deriving (Eq, Show)

-- Busca el valor asociado a un prefijo en una lista de líneas.
buscarClave :: String -> [String] -> Maybe String
buscarClave _ [] = Nothing
buscarClave pref (x:xs) = case stripPrefix pref (trim x) of
    Just val -> Just (trim val)
    Nothing  -> buscarClave pref xs

-- Convierte una partida en una lista de líneas de texto.
serializarPartida :: Partida -> [String]
serializarPartida p =
    [ "NIVEL: " ++ show (nivelGuardado p),
    "VIDAS: " ++ show (vidasGuardadas p),
    "PUNTUACION: " ++ show (puntuacionGuardada p)]

-- Convierte una lista de líneas en una partida si todos los datos son válidos.
parsearPartida :: [String] -> Maybe Partida
parsearPartida xs = do
    nivel <- buscarClave "NIVEL: " xs
    vida <- buscarClave "VIDAS: " xs
    puntuacion <- buscarClave "PUNTUACION: " xs
    n <- readMaybe nivel
    v <- readMaybe vida
    p <- readMaybe puntuacion
    return (Partida n v p)

-- Convierte una entrada en una línea con formato nombre;puntos.
serializarEntrada :: Entrada -> String
serializarEntrada e = nombreJugador e ++ ";" ++ show (puntos e)

-- Convierte una línea en una entrada si tiene un nombre y una puntuación válidos.
parsearEntrada :: String -> Maybe Entrada
parsearEntrada linea = case splitOn ';' linea of
                        [nombre, valor] | not (null nombre) -> do
                            p <- readMaybe valor
                            return (Entrada nombre p)
                        _ -> Nothing

-- Convierte las líneas no vacías en entradas, fallando si alguna es inválida.
parsearLeaderboard :: [String] -> Maybe [Entrada]
parsearLeaderboard xs = mapM parsearEntrada (filter (not . null) xs)
