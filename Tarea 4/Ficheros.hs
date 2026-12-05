-- ============================================================================
-- Módulo Ficheros
--
-- Entrada y salida con ficheros: niveles, partida guardada y
-- tabla de puntuaciones.
-- ============================================================================

module Ficheros 
    -- RUTAS
  ( ficheroPartida
  , ficheroLeaderboard
  , rutaNivel
    -- LECTURA
  , leerLineas
    -- NIVELES 
  , cargarNivel
  , resumenNivel
    -- PARTIDA GUARDADA 
  , guardarPartida
  , cargarPartida
    -- PUNTUACIONES 
  , leerLeaderboard
  , registrarPuntuacion  
  ) where

import Control.Exception (IOException, catch)
import Data.Array (elems)
import Data.Maybe (fromMaybe)
import Matriz (conteoPorFila, dimensiones, metaAlcanzable, posicionesDe)
import Nivel (ErrorNivel(..), NivelData(..), parsearNivelCompleto)
import Partida (Entrada, Partida, parsearLeaderboard, parsearPartida, serializarEntrada, serializarPartida)
import Ranking (mejorPorJugador, ranking)
import Tipos (esEnemigo)

-- ============================================================================
-- RUTAS 
-- ============================================================================

-- Fichero de la partida guardada
ficheroPartida :: FilePath
ficheroPartida = "partida.txt"

-- Fichero con la tabla de puntuaciones
ficheroLeaderboard :: FilePath
ficheroLeaderboard = "leaderboard.txt"

-- Fichero del nivel n 
rutaNivel :: Int -> FilePath
rutaNivel n = "levels/" ++ show n ++ "/nivel.txt"

-- ============================================================================
-- LECTURA 
-- ============================================================================

-- Lee un fichero (elimina \r). Si falla devuelve Left show IOEXception
leerLineas :: FilePath -> IO (Either String [String])
leerLineas ruta = catch leer manejador
  where
    -- Forzar la lectura completa del fichero
    leer :: IO (Either String [String])
    leer = do
      contenido <- readFile ruta
      length contenido `seq` return (Right (lines (filter (/= '\r') contenido)))    
    
    -- Devolver Left con el mensaje de error 
    manejador :: IOException -> IO (Either String [String])
    manejador e = return (Left (show e))

-- ============================================================================
-- NIVELES 
-- ============================================================================

-- Lee el nivel y lo transforma en NivelData. 
-- En caso de error devuelve el mensaje dentro de ErrorFichero.
cargarNivel :: FilePath -> IO (Either ErrorNivel NivelData)
cargarNivel ruta = do
  leido <- leerLineas ruta
  case leido of
    Right lineas  -> return (parsearNivelCompleto lineas)
    Left msj      -> return (Left (ErrorFichero msj))

-- Carga el nivel e imprime 5 lineas de resumen.
-- En caso de error, imprime el mensaje.
resumenNivel :: FilePath -> IO ()
resumenNivel ruta = do
  nivel <- cargarNivel ruta
  mapM_ putStrLn (either (\err -> ["Error: " ++ show err])
                         lineasNivelData nivel)

-- Auxiliar de resumenNivel. Extrae del NivelData 5 lineas de resumen 
-- y las mete en una lista.
lineasNivelData :: NivelData -> [String]
lineasNivelData nd = 
  [ "Nivel: " ++ show nombre
  , "Tamaño: " ++ show n ++ " filas x " ++ show m ++ " columnas"
  , "Celdas sólidas: " ++ show nSolidas
  , "Enemigos: " ++ show nEnemigos ++ " (tipos: " ++ unwords tiposE ++ ")"
  , "Meta alcanzable desde (0,0): " ++ show metaAlc ]
  where
    nombre    = nombreNivel nd
    matriz    = matrizNivel nd
    (n, m)    = dimensiones matriz
    nSolidas  = (sum . elems . conteoPorFila) matriz
    nEnemigos = length $ posicionesDe esEnemigo matriz
    tiposE    = tiposEnemigo nd 
    metaAlc   = metaAlcanzable matriz (0,0)

-- ============================================================================
-- PARTIDA GUARDADA  
-- ============================================================================

-- Escribe en el fichero de guardado los datos de una partida
guardarPartida :: FilePath -> Partida -> IO ()
guardarPartida ruta p = writeFile ruta lineas
  where lineas = (unlines . serializarPartida) p

-- Lee el fichero de guardado y construye un objeto Partida.
-- En caso de error, devuelve Nothing
cargarPartida :: FilePath -> IO (Maybe Partida)
cargarPartida ruta = do
  leido <- leerLineas ruta
  case leido of
           Right lineas -> return (parsearPartida lineas)
           Left _       -> return Nothing

-- ============================================================================
-- TABLA DE PUNTUACIONES 
-- ============================================================================

-- Lee el fichero de puntutaciones, devuelve [] si hay algun error.
leerLeaderboard :: FilePath -> IO [Entrada]
leerLeaderboard ruta = do
  leido <- leerLineas ruta
  case leido of
           Right lineas -> return (fromMaybe [] (parsearLeaderboard lineas))
           Left _       -> return []          

-- Añade una entrada, deja la mejor de cada jugador y las 10 mejores, reescribe el fichero 
registrarPuntuacion :: FilePath -> Entrada -> IO [Entrada]
registrarPuntuacion ruta e = do
  entradas <- leerLeaderboard ruta
  let nuevoLeaderboard = ranking 10 (mejorPorJugador (e : entradas))
  writeFile ruta (unlines (map serializarEntrada nuevoLeaderboard))
  return nuevoLeaderboard

-- =============================================================================
-- BONUS
-- =============================================================================

cargarNiveles :: [FilePath] -> IO (Either ErrorNivel [NivelData])
cargarNiveles rs = sequence <$> (mapM cargarNivel rs)
  