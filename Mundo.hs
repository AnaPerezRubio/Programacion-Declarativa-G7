-- ============================================================================
-- Módulo Mundo
--
-- Estado del mundo durante una partida del nivel y cómo evoluciona.
-- Incluye el avance de fotogramas, historial y movimientos de teclado.
-- ============================================================================

module Mundo
    -- TIPO
  ( Mundo(..)
    -- CONSTANTES
  , posInicial
    -- CREACION DEL MUNDO
  , construirMundo
    -- SIMULACIÓN
  , actualizarMundo
    -- HISTORIAL 
  , guardarHistorial
  , deshacer
    -- TECLADO
  , manejarEvento
    -- CÁMARA
  , camaraX
  ) where

import qualified Data.Map as Map
import Graphics.Gloss.Interface.IO.Game (Event(..), Key(..), KeyState(..), SpecialKey(..))
import qualified Pila as P
import Clientes (vistaPila)
import Jugador (Jugador, agachar, aplicarGravedad, correr, crearJugador, levantar, moverYResolver,
                pararX, posJugador, reaparecer, resolverCaida, resolverColisionEnemigos, saltar,
                tocaMeta, vidas)
import Nivel (NivelData(..), enemigosDesdeMatriz, gridAPlataformas, metasDesdeMatriz)
import Objeto (Objeto(animar), Enemigo, Meta, Plataforma)
import Sprites (Sprites)
import Tipos (EstadoJuego(..), Vector2)


-- ============================================================================
-- TIPO
-- ============================================================================

-- Todo lo que existe en el mundo durante una partida
data Mundo = Mundo
  { jugadorM     :: Jugador
  , enemigosM    :: Map.Map Int Enemigo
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
  }

-- ============================================================================
-- CONSTANTES
-- ============================================================================

-- Posicion incial donde reaparece el jugador.
posInicial :: Vector2
posInicial = (90, 200)

-- ============================================================================
-- CREACIÓN DEL MUNDO
-- ============================================================================

-- Mundo inicial del nivel n con v vidas y p puntos.
-- Objetos sacados de la matriz del nivel
construirMundo :: Int -> NivelData -> Int -> Int -> Sprites -> Mundo
construirMundo n nd v p ss = Mundo
  { jugadorM     = crearJugador posInicial v p
  , enemigosM    = enemigosDesdeMatriz (enemigosData nd) m
  , plataformasM = gridAPlataformas m
  , metasM       = metasDesdeMatriz (metaOffset nd) m
  , tiempoM      = 0
  , estadoM      = Jugando
  , esperaM      = Nothing
  , nivelNum     = n
  , nivelM       = nd
  , spritesM     = ss
  , historialM   = P.vacia
  , registradaM  = False
  }
  where m = matrizNivel nd

-- ============================================================================
-- SIMULACIÓN
-- ============================================================================

-- Suma dt a tiempoM. Según el estado se realizan diferentes actualizaciones.
actualizarMundo :: Float -> Mundo -> Mundo
actualizarMundo dt m = case estadoM m of
  Jugando           -> m { jugadorM  = j3
                         , enemigosM = es2
                         , estadoM   = nuevoEstado 
                         , esperaM   = nuevaEspera
                         , tiempoM   = nuevoTiempo }
  PierdeVida
    | hanPasado3Seg -> m { jugadorM = reaparecer posInicial j
                          , estadoM = Jugando
                          , esperaM = Nothing
                          , tiempoM = nuevoTiempo}
    | otherwise     -> m {tiempoM = nuevoTiempo}
  _                 -> m {tiempoM = nuevoTiempo}
  
  where 
    t = tiempoM m
    j = jugadorM m
    nuevoTiempo = t + dt
    
    j1 = moverYResolver dt (aplicarGravedad dt j) (plataformasM m)
    es1 = animar dt <$> enemigosM m

    (j2, es2, danyo) = resolverColisionEnemigos t j1 es1

    (j3, cae)
      | danyo     = (j2, False)
      | otherwise = resolverCaida j2

    nuevoEstado
      | vidas j3 == 0          = GameOver
      | danyo || cae           = PierdeVida
      | tocaMeta j3 (metasM m) = NivelCompletado
      | otherwise              = Jugando

    nuevaEspera
      | nuevoEstado == PierdeVida = Just t
      | otherwise                 = esperaM m
    
    -- Si la espera es Nothing en PierdeVida (no debe pasar), reseteamos para volver a un estado estable
    hanPasado3Seg = maybe True (\t0 -> t - t0 >= 3) (esperaM m)
        

-- ============================================================================
-- HISTORIAL 
-- ============================================================================

-- Apila la posicion actual del jugador en el historial.
guardarHistorial :: Mundo -> Mundo
guardarHistorial m = m { historialM = P.apila pos (historialM m) }
  where pos = posJugador $ jugadorM m
  
-- Desapila la ultima posicion y transporta al jugador allí.
deshacer :: Mundo -> Mundo 
deshacer m = case vistaPila (historialM m) of
  Nothing           -> m
  Just (pos, resto) -> m { jugadorM   = reaparecer pos (jugadorM m)
                         , historialM = resto }

-- ============================================================================
-- TECLADO
-- ============================================================================

-- Flechas para moverse, saltar y agacharse, U para deshacer; solo mientras se juega
manejarEvento :: Event -> Mundo -> Mundo
manejarEvento ev m
  | estadoM m /= Jugando = m
  | otherwise = case ev of
      EventKey (SpecialKey KeyRight) Down _ _ -> conJugador (correr 100) (guardarHistorial m)
      EventKey (SpecialKey KeyLeft)  Down _ _ -> conJugador (correr (-100)) (guardarHistorial m)
      EventKey (SpecialKey KeyRight) Up   _ _ -> conJugador pararX m
      EventKey (SpecialKey KeyLeft)  Up   _ _ -> conJugador pararX m
      EventKey (SpecialKey KeyUp)    Down _ _ -> conJugador (saltar ps) m
      EventKey (SpecialKey KeyDown)  Down _ _ -> conJugador (agachar ps) m
      EventKey (SpecialKey KeyDown)  Up   _ _ -> conJugador levantar m
      EventKey (Char 'u')            Down _ _ -> deshacer m
      EventKey (Char 'U')            Down _ _ -> deshacer m
      _                                       -> m
  where ps = plataformasM m

-- Auxiliar de manejarEvento: Aplica una función al jugador del mundo
conJugador :: (Jugador -> Jugador) -> Mundo -> Mundo
conJugador f m = m { jugadorM = f (jugadorM m) }

-- ============================================================================
-- CÁMARA
-- ============================================================================

-- Devuelve la coordenada x del jugador
camaraX :: Mundo -> Float
camaraX = fst . posJugador . jugadorM