module Ficheros
    ( ficheroPartida
    , ficheroLeaderboard
    , rutaNivel
    , leerLineas
    , cargarNivel
    , cargarNiveles
    , resumenNivel
    , guardarPartida
    , cargarPartida
    , leerLeaderboard
    , registrarPuntuacion
    ) where

import Control.Exception (IOException, catch)
import qualified Data.Map as M
import Tipos
import Matriz
import Nivel
import Partida
import Ranking

ficheroPartida :: FilePath
ficheroPartida = "partida.txt"

ficheroLeaderboard :: FilePath
ficheroLeaderboard = "leaderboard.txt"

rutaNivel :: Int -> FilePath
rutaNivel n = "levels/" ++ show n ++ "/nivel.txt"

-- Lee las líneas de un fichero eliminando '\r' y capturando excepciones de E/S.
leerLineas :: FilePath -> IO (Either String [String])
leerLineas ruta = catch leerSeguro manejarError
  where
    leerSeguro = do
        contenido <- readFile ruta
        let sinCR = filter (/= '\r') contenido
        length sinCR `seq` return (Right (lines sinCR))
    manejarError :: IOException -> IO (Either String [String])
    manejarError e = return (Left (show e))

-- Carga y valida un nivel desde un fichero.
cargarNivel :: FilePath -> IO (Either ErrorNivel NivelData)
cargarNivel ruta = do
    res <- leerLineas ruta
    return $ case res of
        Left err     -> Left (ErrorFichero err)
        Right lineas -> parsearNivelCompleto lineas

-- Carga una lista de niveles devolviendo el primer error si alguno falla.
cargarNiveles :: [FilePath] -> IO (Either ErrorNivel [NivelData])
cargarNiveles rutas = sequence <$> mapM cargarNivel rutas

-- Imprime por consola un resumen del nivel indicado.
resumenNivel :: FilePath -> IO ()
resumenNivel ruta = do
    res <- cargarNivel ruta
    case res of
        Left err -> putStrLn ("Error: " ++ show err)
        Right nd -> do
            let m = matrizNivel nd
                (filas, cols) = dimensiones m
                solidas = length (posicionesDe (== Solido) m)
                enemigos = enemigosDesdeMatriz (enemigosData nd) m
                alcanzable = metaAlcanzable m (0, 0)
            putStrLn ("Nivel: " ++ nombreNivel nd)
            putStrLn ("Tamaño: " ++ show filas ++ " filas x " ++ show cols ++ " columnas")
            putStrLn ("Celdas sólidas: " ++ show solidas)
            putStrLn ("Enemigos: " ++ show (M.size enemigos) ++ " (tipos: " ++ unwords (tiposEnemigo nd) ++ ")")
            putStrLn ("Meta alcanzable desde (0,0): " ++ show alcanzable)

-- Guarda la partida actual en disco.
guardarPartida :: FilePath -> Partida -> IO ()
guardarPartida ruta p = writeFile ruta (unlines (serializarPartida p))

-- Carga la partida guardada desde disco o devuelve Nothing si falla.
cargarPartida :: FilePath -> IO (Maybe Partida)
cargarPartida ruta = do
    res <- leerLineas ruta
    return $ case res of
        Left _       -> Nothing
        Right lineas -> parsearPartida lineas

-- Lee la lista de puntuaciones del fichero de ranking.
leerLeaderboard :: FilePath -> IO [Entrada]
leerLeaderboard ruta = do
    res <- leerLineas ruta
    return $ case res of
        Left _       -> []
        Right lineas -> case parsearLeaderboard lineas of
            Just entradas -> entradas
            Nothing       -> []

-- Registra una nueva puntuación, conserva las 10 mejores únicas y actualiza el fichero.
registrarPuntuacion :: FilePath -> Entrada -> IO [Entrada]
registrarPuntuacion ruta nueva = do
    actuales <- leerLeaderboard ruta
    let top10 = ranking 10 (mejorPorJugador (nueva : actuales))
    writeFile ruta (unlines (map serializarEntrada top10))
    return top10