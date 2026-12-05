module Main (main) where

import System.IO (BufferMode(NoBuffering), hSetBuffering, stdout)
import Graphics.Gloss (Display(..), white)
import Graphics.Gloss.Interface.IO.Game (playIO)
import Tipos (trim)
import Ficheros
import Partida
import Render
import Mundo
import Juego

-- Punto de entrada del programa con el menú principal.
main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    menuPrincipal

-- Muestra y gestiona las opciones del menú de consola.
menuPrincipal :: IO ()
menuPrincipal = do
    putStrLn "\n=== MENU PRINCIPAL ==="
    putStrLn "1. Nueva partida"
    putStrLn "2. Continuar partida guardada"
    putStrLn "3. Ver ranking"
    putStrLn "4. Resumen del nivel 1"
    putStrLn "5. Salir"
    putStr "Elige una opcion: "
    op <- getLine
    case trim op of
        "1" -> opcionNuevaPartida >> menuPrincipal
        "2" -> opcionContinuar >> menuPrincipal
        "3" -> opcionRanking >> menuPrincipal
        "4" -> resumenNivel (rutaNivel 1) >> menuPrincipal
        "5" -> putStrLn "¡Hasta pronto!"
        _   -> putStrLn "Opcion no valida." >> menuPrincipal

-- Pide un nombre válido e inicia una nueva partida desde el nivel 1.
opcionNuevaPartida :: IO ()
opcionNuevaPartida = do
    nombre <- pedirNombre
    res <- cargarFase 1 3 0
    case res of
        Left err -> putStrLn ("Error al iniciar el nivel 1: " ++ show err)
        Right m  -> lanzarJuego nombre m

-- Solicita un nombre no vacío y sin punto y coma.
pedirNombre :: IO String
pedirNombre = do
    putStr "Introduce tu nombre (sin ';'): "
    nom <- trim <$> getLine
    if null nom || ';' `elem` nom
        then putStrLn "Nombre no valido." >> pedirNombre
        else return nom

-- Carga la partida guardada si existe y la reanuda.
opcionContinuar :: IO ()
opcionContinuar = do
    mp <- cargarPartida ficheroPartida
    case mp of
        Nothing -> putStrLn "No hay ninguna partida guardada."
        Just (Partida n v p) -> do
            nombre <- pedirNombre
            res <- cargarFase n v p
            case res of
                Left err -> putStrLn ("Error al cargar la partida: " ++ show err)
                Right m  -> lanzarJuego nombre m

-- Muestra la tabla de mejores puntuaciones.
opcionRanking :: IO ()
opcionRanking = do
    entradas <- leerLeaderboard ficheroLeaderboard
    putStrLn "\n--- RANKING ---"
    if null entradas
        then putStrLn "Aun no hay puntuaciones registradas."
        else mapM_ (\(i, Entrada nom pts) ->
            putStrLn (show i ++ ". " ++ nom ++ " - " ++ show pts ++ " pts"))
            (zip ([1..] :: [Int]) entradas)

-- Abre la ventana gráfica y ejecuta el bucle principal con playIO.
lanzarJuego :: String -> Mundo -> IO ()
lanzarJuego nombre mundoInicial =
    playIO
        (InWindow "Plataformas PD" (1000, 600) (100, 100))
        white
        60
        mundoInicial
        (return . dibujarMundo)
        (\ev m -> return (manejarEvento ev m))
        (actualizarFrameIO nombre)