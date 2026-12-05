module Mundo
    ( Mundo(..)
    , posInicial
    , camaraX
    , construirMundo
    , actualizarMundo
    , guardarHistorial
    , deshacer
    , manejarEvento
    ) where

import qualified Data.Map as M
import Graphics.Gloss.Interface.IO.Game (Event(..), Key(..), KeyState(..), SpecialKey(..))
import qualified Pila as P
import Tipos
import Objeto
import Jugador
import Nivel
import Sprites

data Mundo = Mundo
    { jugadorM     :: Jugador
    , enemigosM    :: M.Map Int Enemigo
    , plataformasM :: [Plataforma]
    , metasM       :: [Meta]
    , tiempoM      :: Float
    , estadoM      :: EstadoJuego
    , esperaM      :: Maybe Float
    , nivelNum     :: Int
    , nivelM       :: NivelData
    , spritesM     :: Sprites
    , historialM   :: P.Pila Vector2
    , registradaM  :: Bool
    } deriving (Eq, Show)

posInicial :: Vector2
posInicial = (90, 200)

-- Devuelve la coordenada X de la cámara centrada en el jugador.
camaraX :: Mundo -> Float
camaraX = fst . posJugador . jugadorM

-- Construye el estado inicial del mundo para un nivel.
construirMundo :: Int -> NivelData -> Int -> Int -> Sprites -> Mundo
construirMundo n nd v p ss = Mundo
    { jugadorM     = crearJugador posInicial v p
    , enemigosM    = enemigosDesdeMatriz (enemigosData nd) (matrizNivel nd)
    , plataformasM = gridAPlataformas (matrizNivel nd)
    , metasM       = metasDesdeMatriz (metaOffset nd) (matrizNivel nd)
    , tiempoM      = 0
    , estadoM      = Jugando
    , esperaM      = Nothing
    , nivelNum     = n
    , nivelM       = nd
    , spritesM     = ss
    , historialM   = P.vacia
    , registradaM  = False
    }

-- Avanza la simulación del mundo un intervalo dt.
actualizarMundo :: Float -> Mundo -> Mundo
actualizarMundo dt m =
    let tAntes = tiempoM m
        tNuevo = tAntes + dt
    in case estadoM m of
        Jugando ->
            let j1 = aplicarGravedad dt (jugadorM m)
                j2 = moverYResolver dt j1 (plataformasM m)
                es1 = M.map (animar dt) (enemigosM m)
                (j3, es2, danoEnemigo) = resolverColisionEnemigos tAntes j2 es1
                (j4, danoCaida) = if danoEnemigo then (j3, False) else resolverCaida j3
                perdioVida = danoEnemigo || danoCaida
                estadoNuevo
                    | vidas j4 <= 0            = GameOver
                    | perdioVida               = PierdeVida
                    | tocaMeta j4 (metasM m)   = NivelCompletado
                    | otherwise                = Jugando
                esperaNueva = if estadoNuevo == PierdeVida then Just tAntes else esperaM m
            in m { jugadorM  = j4
                 , enemigosM = es2
                 , tiempoM   = tNuevo
                 , estadoM   = estadoNuevo
                 , esperaM   = esperaNueva
                 }

        PierdeVida -> case esperaM m of
            Just t0 | tAntes - t0 >= 3 ->
                m { jugadorM = reaparecer posInicial (jugadorM m)
                  , tiempoM  = tNuevo
                  , estadoM  = Jugando
                  , esperaM  = Nothing
                  }
            _ -> m { tiempoM = tNuevo }

        GameOver        -> m { tiempoM = tNuevo }
        NivelCompletado -> m { tiempoM = tNuevo }

-- Guarda la posición actual del jugador en la pila de historial.
guardarHistorial :: Mundo -> Mundo
guardarHistorial m =
    m { historialM = P.apila (posJugador (jugadorM m)) (historialM m) }

-- Restaura la última posición guardada del jugador si el historial no está vacío.
deshacer :: Mundo -> Mundo
deshacer m
    | P.esVacia (historialM m) = m
    | otherwise =
        let posAnt = P.cima (historialM m)
            resto  = P.desapila (historialM m)
        in m { jugadorM   = reaparecer posAnt (jugadorM m)
             , historialM = resto
             }

-- Procesa las pulsaciones de teclado cuando el juego está activo.
manejarEvento :: Event -> Mundo -> Mundo
manejarEvento ev m
    | estadoM m /= Jugando = m
    | otherwise = case ev of
        EventKey (SpecialKey KeyRight) Down _ _ ->
            let m' = guardarHistorial m
            in m' { jugadorM = correr 100 (jugadorM m') }
        EventKey (SpecialKey KeyLeft) Down _ _ ->
            let m' = guardarHistorial m
            in m' { jugadorM = correr (-100) (jugadorM m') }
        EventKey (SpecialKey KeyRight) Up _ _ ->
            m { jugadorM = pararX (jugadorM m) }
        EventKey (SpecialKey KeyLeft) Up _ _ ->
            m { jugadorM = pararX (jugadorM m) }
        EventKey (SpecialKey KeyUp) Down _ _ ->
            m { jugadorM = saltar (plataformasM m) (jugadorM m) }
        EventKey (SpecialKey KeyDown) Down _ _ ->
            m { jugadorM = agachar (plataformasM m) (jugadorM m) }
        EventKey (SpecialKey KeyDown) Up _ _ ->
            m { jugadorM = levantar (jugadorM m) }
        EventKey (Char 'u') Down _ _ ->
            deshacer m
        EventKey (Char 'U') Down _ _ ->
            deshacer m
        _ -> m