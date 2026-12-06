-- ============================================================================
-- Módulo Juego
--
-- Une la simulación del Mundo con los ficheros.
-- Carga cada nivel con sus sprites y contruye el mundo.
-- Al pasar de nivel, guarda la partida y anota la puntuación final (una sola vez).
-- ============================================================================

module Juego
  ( -- CARGA DE NIVELES
    cargarFase
    -- BUCLE DEL JUEGO
  , actualizarFrameIO
  ) where

import Ficheros (cargarNivel, ficheroLeaderboard, ficheroPartida, guardarPartida
                ,registrarPuntuacion, rutaNivel)
import Jugador (puntuacion, vidas)
import Mundo (Mundo(..), actualizarMundo, construirMundo)
import Nivel (ErrorNivel(..))
import Partida (Entrada(..), Partida(..))
import Sprites (cargarSprites)
import Tipos (EstadoJuego(..))


-- ============================================================================
-- CARGA DE NIVELES
-- ============================================================================

-- Carga el nivel n y crea un mundo con v vidas y p puntos.
cargarFase :: Int -> Int -> Int -> IO (Either ErrorNivel Mundo)
cargarFase n v p = do 
   eitherNivel <- cargarNivel (rutaNivel n)
   case eitherNivel of
     Right nd -> do
       ss <- cargarSprites n nd
       return (Right (construirMundo n nd v p ss))
     Left e -> return (Left e)

-- ============================================================================
-- BUCLE DEL JEUGO 
-- ============================================================================

-- Avanza un fotograma; al completar un nivel carga el siguiente y al terminar anota la puntuación (una vez)
actualizarFrameIO :: String -> Float -> Mundo -> IO Mundo
actualizarFrameIO nombre dt m0 = case estadoM m of
  NivelCompletado | not (registradaM m) -> pasarDeNivel      
  GameOver        | not (registradaM m) -> registrar nombre m
  _                                     -> return m
  
  where
    m        = actualizarMundo dt m0
    v        = vidas (jugadorM m)
    p        = puntuacion (jugadorM m)
    sigNivel = nivelNum m + 1
    
    -- Carga el nivel siguiente y guarda la partida; si no hay más niveles o falla, anota la puntuación
    pasarDeNivel :: IO Mundo
    pasarDeNivel = do
     res <- cargarFase sigNivel v p 
     case res of 
       Right m1 -> do
         guardarPartida ficheroPartida (Partida sigNivel v p)
         return m1
       Left (ErrorFichero _) -> do
         putStrLn "¡Has completado todos los niveles!"
         registrar nombre m
       Left e -> do
         putStrLn ("Error al cargar el nivel " ++ show sigNivel ++ ": " ++ show e)
         registrar nombre m
    
-- Anota la puntuación del jugador en la tabla y marca el mundo como registrado
registrar :: String -> Mundo -> IO Mundo
registrar nombre m = do
  let e = Entrada nombre (puntuacion (jugadorM m))
  _ <- registrarPuntuacion ficheroLeaderboard e
  return m { registradaM = True }