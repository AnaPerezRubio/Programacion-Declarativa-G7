module Juego
    ( cargarFase
    , actualizarFrameIO
    ) where

import Tipos
import Nivel
import Ficheros
import Sprites
import Jugador
import Mundo
import Partida


-- Carga el nivel n, sus sprites y construye el mundo inicial.
cargarFase :: Int -> Int -> Int -> IO (Either ErrorNivel Mundo)
cargarFase n v p = do
    resNivel <- cargarNivel (rutaNivel n)
    case resNivel of
        Left err -> return (Left err)
        Right nd -> do
            ss <- cargarSprites n nd
            return (Right (construirMundo n nd v p ss))

-- Actualiza el mundo en cada fotograma gestionando cambios de nivel y puntuaciones.
actualizarFrameIO :: String -> Float -> Mundo -> IO Mundo
actualizarFrameIO nombre dt m0 = do
    let m = actualizarMundo dt m0
    case estadoM m of
        NivelCompletado | not (registradaM m) -> do
            let sigNivel = nivelNum m + 1
                v = vidas (jugadorM m)
                p = puntuacion (jugadorM m)
            resSig <- cargarFase sigNivel v p
            case resSig of
                Right mNuevo -> do
                    guardarPartida ficheroPartida (Partida sigNivel v p)
                    return mNuevo
                Left (ErrorFichero _) -> do
                    putStrLn "¡Has completado todos los niveles!"
                    _ <- registrarPuntuacion ficheroLeaderboard (Entrada nombre p)
                    return (m { registradaM = True })
                Left err -> do
                    putStrLn ("Error al cargar el siguiente nivel: " ++ show err)
                    _ <- registrarPuntuacion ficheroLeaderboard (Entrada nombre p)
                    return (m { registradaM = True })

        GameOver | not (registradaM m) -> do
            let p = puntuacion (jugadorM m)
            _ <- registrarPuntuacion ficheroLeaderboard (Entrada nombre p)
            return (m { registradaM = True })

        _ -> return m