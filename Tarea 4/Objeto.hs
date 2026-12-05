module Objeto
    ( Objeto(..)
    , Plataforma(..)
    , Meta(..)
    , Enemigo(..)
    , LadoColision(..)
    , solapan
    , colisionaCon
    , colisionaConAlguno
    , ladoColision
    , vivo
    , enemigosVivos
    ) where

import Tipos
import qualified Data.Map as M

data LadoColision = Arriba | Abajo | Izquierda | Derecha
    deriving (Eq, Show)
  
class Objeto a where
  posicion    :: a -> Vector2
  boundingBox :: a -> BoundingBox
  animar      :: Float -> a -> a
  animar _ = id   

data Plataforma = Plataforma BoundingBox
  deriving (Eq, Show)

data Meta = Meta { posMeta :: Vector2 }
  deriving (Eq, Show)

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

instance Objeto Plataforma where
    posicion (Plataforma (x,y,_,_)) = (x,y)
    boundingBox (Plataforma caja) = caja

instance Objeto Meta where
    posicion = posMeta
    boundingBox (Meta (x,y)) = (x,y,70,80)

instance Objeto Enemigo where
    posicion = posEnemigo
    boundingBox e =
        let (x, y)           = posEnemigo e
            (w, h)           = dimEnemigo e
            (ox, oy, ow, oh) = hitOffset e
        in (x - w / 2 + w * ox, y - h / 2 + h * oy, w * ow, h * oh)
    animar dt e
        | null (patronMov e) = e
        | contador e >= periodoMov e =
            let idx' = (indicePatron e + 1) `mod` length (patronMov e)
                vel' = patronMov e !! idx'
                pos' = sumaVectores (posEnemigo e) (escalarVector dt vel')
            in e { posEnemigo = pos', velEnemigo = vel', indicePatron = idx', contador = 0 }
        | otherwise =
            let pos' = sumaVectores (posEnemigo e) (escalarVector dt (velEnemigo e))
            in e { posEnemigo = pos', contador = contador e + 1 }

-- Indica si dos cajas delimitadoras alineadas con los ejes se solapan.
solapan :: BoundingBox -> BoundingBox -> Bool
solapan (x1, y1, w1, h1) (x2, y2, w2, h2) =
  x1 < x2 + w2 && x2 < x1 + w1 &&
  y1 < y2 + h2 && y2 < y1 + h1

-- Comprueba si dos objetos tienen cajas de colisión solapadas.
colisionaCon :: (Objeto a, Objeto b) => a -> b -> Bool
colisionaCon a b = solapan (boundingBox a) (boundingBox b)

-- Comprueba si un objeto colisiona con alguno de una lista.
colisionaConAlguno :: (Objeto a, Objeto b) => a -> [b] -> Bool
colisionaConAlguno a = any (colisionaCon a)

-- Dadas dos cajas que colisionan, devuelve el lado por el que se produce el contacto.
ladoColision :: BoundingBox -> BoundingBox -> LadoColision
ladoColision (x1, y1, w1, h1) (x2, y2, w2, h2)
  | sAbajo <= sArriba && sAbajo <= sIzq && sAbajo <= sDer = Abajo
  | sArriba <= sIzq && sArriba <= sDer                    = Arriba
  | sIzq <= sDer                                          = Izquierda
  | otherwise                                             = Derecha
  where
    sAbajo  = (y1 + h1) - y2
    sArriba = (y2 + h2) - y1
    sIzq    = (x1 + w1) - x2
    sDer    = (x2 + w2) - x1
    
-- Indica si un enemigo sigue vivo.
vivo :: Enemigo -> Bool
vivo e = not (puedeMorir e) || tiempoMuerte e == Nothing

-- Filtra los enemigos vivos de un diccionario.
enemigosVivos :: M.Map Int Enemigo -> M.Map Int Enemigo
enemigosVivos = M.filter vivo