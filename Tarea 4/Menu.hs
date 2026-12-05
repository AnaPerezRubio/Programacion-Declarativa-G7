-- ============================================================================
-- Módulo Menu
--
-- Menú de consola: nueva partida, continuar la guardada, ranking, resumen
-- del nivel 1 y salir. Al jugar, abre la ventana con playIO (60 fps).
-- ============================================================================
module Menu
  ( menu
  ) where

import Graphics.Gloss (Display(..), white)
import Graphics.Gloss.Interface.IO.Game (Event(..), Key(..), KeyState(..), playIO)
import Ficheros (cargarPartida, ficheroLeaderboard, ficheroPartida, leerLeaderboard, resumenNivel, rutaNivel)
import Juego (actualizarFrameIO, cargarFase)
import Mundo (Mundo(..), manejarEvento)
import Partida (Entrada(..), Partida(..))
import Render (dibujarMundo)
import Tipos (EstadoJuego(..))


-- ============================================================================
-- MENÚ
-- ============================================================================

-- Muestra las opciones y ejecuta la elegida (vuelve al menú salvo al salir o al jugar)
menu :: IO ()
menu = do
  mapM_ putStrLn titulo

  putStrLn ""
  putStrLn "========== MENÚ =========="
  putStrLn "1. Nueva partida"
  putStrLn "2. Continuar partida guardada"
  putStrLn "3. Ver ranking"
  putStrLn "4. Resumen del nivel 1"
  putStrLn "5. Salir"
  opcion <- getLine
  case opcion of
    "1" -> do
      nombre <- pedirNombre
      empezar nombre 1 3 0
    "2" -> continuar
    "3" -> mostrarRanking >> menu
    "4" -> resumenNivel (rutaNivel 1) >> menu
    "5" -> putStrLn "¡Hasta pronto!"
    _   -> putStrLn "Opción no válida." >> menu


-- ============================================================================
-- OPCIONES
-- ============================================================================

-- Pide un nombre hasta que sea válido (no vacío y sin ';')
pedirNombre :: IO String
pedirNombre = do
  putStrLn "Nombre del jugador (no vacío y sin ';'):"
  nombre <- getLine
  if nombreValido nombre
    then return nombre
    else putStrLn "Nombre no válido." >> pedirNombre

-- Un nombre es válido si no es vacío y no contiene ';' (rompería el leaderboard)
nombreValido :: String -> Bool
nombreValido s = not (null s) && ';' `notElem` s

-- Continúa la partida guardada (pidiendo el nombre para el ranking)
continuar :: IO ()
continuar = do
  guardada <- cargarPartida ficheroPartida
  case guardada of
    Nothing -> putStrLn "No hay ninguna partida guardada." >> menu
    Just (Partida n v p) -> do
      nombre <- pedirNombre
      empezar nombre n v p

-- Carga el nivel n con v vidas y p puntos y abre el juego; si falla, vuelve al menú
empezar :: String -> Int -> Int -> Int -> IO ()
empezar nombre n v p = do
  r <- cargarFase n v p
  case r of
    Left e  -> putStrLn ("No se pudo cargar el nivel " ++ show n ++ ": " ++ show e) >> menu
    Right m -> jugar nombre m

-- Imprime la tabla de puntuaciones numerada
mostrarRanking :: IO ()
mostrarRanking = do
  tabla <- leerLeaderboard ficheroLeaderboard
  putStrLn "========= RANKING ========"
  if null tabla
    then putStrLn "(todavía no hay puntuaciones)"
    else mapM_ putStrLn (zipWith linea [1 ..] tabla)
  where
    -- Una línea del ranking: posición, nombre y puntos
    linea :: Int -> Entrada -> String
    linea i (Entrada nombre pts) = show i ++ ". " ++ nombre ++ " - " ++ show pts


-- ============================================================================
-- VENTANA DEL JUEGO
-- ============================================================================

-- Ventana del tamaño de los fondos
ventana :: Display
ventana = InWindow "Plataformas" (1000, 600) (100, 100)

-- Abre la ventana del juego a 60 fps con el mundo dado
jugar :: String -> Mundo -> IO ()
jugar nombre m = playIO ventana white 60 m
                   (return . dibujarMundo)
                   eventoIO
                   (actualizarFrameIO nombre)

-- Teclado: con la partida terminada, R vuelve a empezar desde el nivel 1; si no, manejarEvento
eventoIO :: Event -> Mundo -> IO Mundo
eventoIO (EventKey (Char c) Down _ _) m
  | c `elem` "rR" && partidaTerminada m = do
      r <- cargarFase 1 3 0
      return (either (const m) id r)
eventoIO ev m = return (manejarEvento ev m)

-- La partida ha terminado: GameOver, o completado el último nivel (ya registrado)
partidaTerminada :: Mundo -> Bool
partidaTerminada m = estadoM m == GameOver || (estadoM m == NivelCompletado && registradaM m)


                        
-- ============================================================================
-- TÍTULO
-- ============================================================================

-- Título del juego en letras grandes hechas con '#'
titulo :: [String]
titulo =
  [ ""
  , " ____   _           _    _____     _     _____   ___   ____   __  __     _     ____"
  , "|  _ \\ | |         / \\  |_   _|   / \\   |  ___| / _ \\ |  _ \\ |  \\/  |   / \\   / ___|"
  , "| |_) || |        / _ \\   | |    / _ \\  | |_   | | | || |_) || |\\/| |  / _ \\  \\___ \\"
  , "|  __/ | |___    / ___ \\  | |   / ___ \\ |  _|  | |_| ||  _ < | |  | | / ___ \\  ___) |"
  , "|_|    |_____|  /_/   \\_\\ |_|  /_/   \\_\\|_|     \\___/ |_| \\_\\|_|  |_|/_/   \\_\\|____/"
  , ""
  , "                        -*- Videojuego en Haskell -*-"
  ]