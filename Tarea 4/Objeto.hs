-- ============================================================================
-- Módulo Objeto
--
-- Clase de los objetos con presencia en el mundo (posición y caja de
-- colisión), los objetos que no son el jugador (Plataforma, Meta y Enemigo)
-- y las funciones para detectar colisiones entre cajas.
-- ============================================================================
module Objeto
  ( -- CLASE
    Objeto(..)
    -- OBJETOS DEL MUNDO
  , Plataforma(..)
  , Meta(..)
  , Enemigo(..)
    -- ESTADO DE LOS ENEMIGOS
  , vivo
  , enemigosVivos
    -- COLISIONES
  , LadoColision(..)
  , solapan
  , colisionaCon
  , colisionaConAlguno
  , ladoColision
  ) where

import Data.List (minimumBy)
import qualified Data.Map as Map
import Data.Maybe (isNothing)
import Data.Ord (comparing)
import Tipos (BoundingBox, Vector2, anchoBaldosa, altoBaldosa, escalarVector, sumaVectores)

-- ============================================================================
-- CLASE
-- ============================================================================

-- Objetos con posición y caja de colisión; animar no hace nada por defecto
class Objeto a where
  posicion    :: a -> Vector2
  boundingBox :: a -> BoundingBox
  animar      :: Float -> a -> a
  animar _ = id

-- ============================================================================
-- OBJETOS DEL MUNDO Y MAS TIPOS
-- ============================================================================

-- Plataforma sólida definida por su caja
newtype Plataforma = Plataforma BoundingBox
  deriving (Eq, Show)

-- Meta del nivel, situada por su esquina inferior izquierda
newtype Meta = Meta { posMeta :: Vector2 }
  deriving (Eq, Show)

-- Enemigo con posición (centro), movimiento por patrón, caja de impacto y estado de vida
data Enemigo = Enemigo
  { idEnemigo    :: String
  , posEnemigo   :: Vector2
  , velEnemigo   :: Vector2
  , dimEnemigo   :: Vector2
  , hitOffset    :: BoundingBox
  , patronMov    :: [Vector2]
  , periodoMov   :: Int
  , contador     :: Int
  , indicePatron :: Int
  , tiempoMuerte :: Maybe Float
  , puedeMorir   :: Bool
  } deriving (Eq, Show)

-- Lado de la segunda caja por el que choca la primera
data LadoColision = Arriba | Abajo | Izquierda | Derecha
  deriving (Eq, Show)

-- ============================================================================
-- INSTANCIAS DE LA CLASE
-- ============================================================================

instance Objeto Plataforma where
  posicion (Plataforma (x, y, _, _)) = (x, y)
  boundingBox (Plataforma bb)        = bb

instance Objeto Meta where
  posicion                  = posMeta
  boundingBox (Meta (x, y)) = (x, y, anchoBaldosa / 2, 2 * altoBaldosa)

instance Objeto Enemigo where
  posicion = posEnemigo
  boundingBox e = (x - w / 2 + w * ox, y - h / 2 + h * oy, w * ow, h * oh)
    where (x, y)           = posEnemigo e
          (w, h)           = dimEnemigo e
          (ox, oy, ow, oh) = hitOffset e
  animar dt e = case patronMov e of
    [] -> e
    patron
      | contador e >= periodoMov e ->
          let i = (indicePatron e + 1) `mod` length patron
              v = patron !! i
          in e { indicePatron = i, velEnemigo = v, posEnemigo = avanza v, contador = 0 }
      | otherwise ->
          e { posEnemigo = avanza (velEnemigo e), contador = contador e + 1 }
    where avanza v = sumaVectores (posEnemigo e) (escalarVector dt v)

-- ============================================================================
-- ESTADO DE LOS ENEMIGOS
-- ============================================================================

-- Un enemigo está vivo si no puede morir o si todavía no tiene tiempo de muerte.
vivo :: Enemigo -> Bool
vivo e = not (puedeMorir e) || isNothing (tiempoMuerte e)

-- Filtrado de los enemigos vivos
enemigosVivos :: Map.Map Int Enemigo -> Map.Map Int Enemigo
enemigosVivos = Map.filter vivo

-- ============================================================================
-- COLISIONES
-- ============================================================================

-- Comprueba si dos cajas (x, y, ancho, alto) se solapan
solapan :: BoundingBox -> BoundingBox -> Bool
solapan (x1, y1, w1, h1) (x2, y2, w2, h2) =
  x1 < x2 + w2 && x1 + w1 > x2 && y1 < y2 + h2 && y1 + h1 > y2

-- Comprueba si las cajas de dos objetos cualesquiera se solapan
colisionaCon :: (Objeto a, Objeto b) => a -> b -> Bool
colisionaCon o1 o2 = solapan (boundingBox o1) (boundingBox o2)

-- Comprueba si un objeto colisiona con algún objeto de una lista
colisionaConAlguno :: (Objeto a, Objeto b) => a -> [b] -> Bool
colisionaConAlguno o = any (colisionaCon o)

-- Lado de B por el que choca A: el del menor solape (empates: Abajo, Arriba, Izquierda, Derecha)
ladoColision :: BoundingBox -> BoundingBox -> LadoColision
ladoColision (xA, yA, wA, hA) (xB, yB, wB, hB) =
  snd (minimumBy (comparing fst)
        [ ((yA + hA) - yB, Abajo)
        , ((yB + hB) - yA, Arriba)
        , ((xA + wA) - xB, Izquierda)
        , ((xB + wB) - xA, Derecha)
        ])