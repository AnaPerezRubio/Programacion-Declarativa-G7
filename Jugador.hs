-- ============================================================================
-- Módulo Jugador
--
-- El jugador como tipo abstracto, su física (gravedad, movimiento con colisiones, caída) 
-- y sus acciones (correr, saltar, agacharse). 
-- Incluye la elección de acción, las dimensiones de boundingbox y la instancia de Objeto para colisiones.
-- ============================================================================

module Jugador
    -- TIPO Y CAMPOS
  ( Jugador
  , posJugador
  , velJugador
  , vidas
  , puntuacion
  , faseAnim
  , mirandoDcha
  , agachado
    -- CONSTANTES
  , gravedad
    -- CREACION Y DESPLAZAMIENTO
  , crearJugador
  , reaparecer
  , mover
    -- ACCIÓN Y DIMENSIONES
  , elegirAccion
  , dimensionesJugador
    -- FÍSICAS
  , aplicarGravedad
  , estaEnSuelo
  , moverYResolver
  , resolverCaida
  , tocaMeta
    -- CONTROL DEL JUGADOR
  , correr
  , pararX
  , saltar
  , agachar
  , levantar
    -- ENEMIGOS
  , resolverColisionEnemigos
  ) where

import qualified Data.Map as Map
import Data.List (find)
import Objeto (Objeto(..), Plataforma, Meta, Enemigo(..), LadoColision(..), solapan, colisionaCon, colisionaConAlguno, ladoColision, enemigosVivos)
import Tipos (Accion(..), Vector2, sumaVectores)

-- ============================================================================
-- TIPO
-- ============================================================================

-- Jugador con posición, velocidad, vidas restantes y puntuación
data Jugador = Jugador
  { posJugador  :: Vector2
  , velJugador  :: Vector2
  , vidas       :: Int
  , puntuacion  :: Int
  , faseAnim    :: Float
  , mirandoDcha :: Bool
  , agachado    :: Bool
  } deriving (Eq, Show)

instance Objeto Jugador where
  posicion = posJugador
  boundingBox j = (x - w / 2, y - h / 2, w, h)
    where 
      (x, y) = posJugador j
      (w, h) = dimensionesJugador $ elegirAccion j

-- ============================================================================
-- CONSTANTES
-- ============================================================================

-- Constante gravedad = -400
gravedad :: Float
gravedad = -400.0

-- ============================================================================
-- CREACIÓN Y DESPLAZAMIENTO
-- ============================================================================

-- Crea un jugador en reposo, mirando a la derecha, faseAnim = 0, sin agachar
crearJugador :: Vector2 -> Int -> Int -> Jugador
crearJugador pos vs pts = Jugador
    { posJugador  = pos
    , velJugador  = (0, 0)
    , vidas       = vs
    , puntuacion  = pts
    , faseAnim    = 0
    , mirandoDcha = True
    , agachado    = False
    }

-- Cambia la posición y pone velocidad nula.
reaparecer :: Vector2 -> Jugador -> Jugador
reaparecer pos j = j { posJugador = pos , velJugador = (0, 0) }

-- Suma (dx, dy) a la posicion
mover :: Float -> Float -> Jugador -> Jugador
mover dx dy j = j { posJugador = sumaVectores (posJugador j) (dx, dy) }

-- ============================================================================
-- ACCIÓN Y DIMENSIONES
-- ============================================================================

-- Acción actual del jugador, orden: subiendo, cayendo, agachado, parado, caminando
elegirAccion :: Jugador -> Accion
elegirAccion j
  | vy > 1     = SaltarSubiendo
  | vy < 0     = SaltarCayendo
  | agachado j = Agachar
  | vx == 0    = Parado
  | otherwise  = Caminar
  where (vx, vy) = velJugador j

-- Dimensiones (ancho, alto) de la caja del jugador según su acción
dimensionesJugador :: Accion -> Vector2
dimensionesJugador Caminar        = (60, 90)
dimensionesJugador Parado         = (60, 90)
dimensionesJugador SaltarSubiendo = (40, 90)
dimensionesJugador SaltarCayendo  = (40, 90)
dimensionesJugador Agachar        = (40, 90)

-- ============================================================================
-- FÍSICAS
-- ============================================================================

-- Aplica la gravedad a la componente y de la velocidad del jugador.
aplicarGravedad :: Float -> Jugador -> Jugador
aplicarGravedad dt j = j {velJugador = (vx, vy + gravedad * dt)}
  where (vx, vy) = velJugador j

-- Decide si solapa alguna plataforma con una franja de 2 unidades por debajo de la caja del jugador.
estaEnSuelo :: [Plataforma] -> Jugador -> Bool
estaEnSuelo ps j = any (solapan franja . boundingBox) ps
  where 
    (x, y, w, _) = boundingBox j 
    franja       = (x, y - 2, w, 2)

-- Mueve al jugador y resuelve colisiones con plataformas en ejes separados.
moverYResolver :: Float -> Jugador -> [Plataforma] -> Jugador
moverYResolver dt j ps = ajustaAnimacion vx0 $ resolverEjeY dt ps $ resolverEjeX dt j ps
  where (vx0, _) = velJugador j

-- Si cae por debajo de y = -1000 pierde una vida y devuelve True
resolverCaida :: Jugador -> (Jugador, Bool)
resolverCaida j
  | y < -1000 = (perderVida j, True)
  | otherwise = (j, False)
  where (_, y) = posJugador j
  
-- Indica si el jugador colisiona con alguna meta.
tocaMeta :: Jugador -> [Meta] -> Bool
tocaMeta = colisionaConAlguno

-- ============================================================================
-- CONTROL DEL JUGADOR
-- ============================================================================

-- Correr en eje horizontal, no está agachado.
correr  :: Float -> Jugador -> Jugador
correr v j = j { velJugador = (v, vy), agachado = False}
  where (_, vy) = velJugador j 

-- Frenado en eje horizontal.
pararX :: Jugador -> Jugador
pararX j = j { velJugador = (0, vy) }
  where (_, vy) = velJugador j

-- Salto solo si está en el suelo.
saltar :: [Plataforma] -> Jugador -> Jugador
saltar ps j
  | estaEnSuelo ps j = j { velJugador = (vx, 300), faseAnim = 0, agachado = False }
  | otherwise        = j
  where (vx, _) = velJugador j

-- Agachado solo si está en el suelo.
agachar :: [Plataforma] -> Jugador -> Jugador
agachar ps j
  | estaEnSuelo ps j = j { velJugador = (0, 0), agachado = True }
  | otherwise        = j

-- Levanta a un jugador de estar agachado.
levantar :: Jugador -> Jugador
levantar j = j { agachado = False, faseAnim = 0 }

-- ============================================================================
-- ENEMIGOS
-- ============================================================================

-- Choque con el primer enemigo vivo que toca al jugador (el de menor clave).
-- Devuelve el jugador, los enemigos y si ha habido daño.
resolverColisionEnemigos :: Float -> Jugador -> Map.Map Int Enemigo -> (Jugador, Map.Map Int Enemigo, Bool)
resolverColisionEnemigos t j es = 
  case Map.lookupMin (Map.filter (colisionaCon j) (enemigosVivos es)) of
    Nothing -> (j, es, False)
    Just (k, e)
      | ladoColision (boundingBox j) (boundingBox e) == Arriba && puedeMorir e ->
          (rebotar (sumarPuntos 100 j), Map.adjust (\en -> en { tiempoMuerte = Just t }) k es, False)
      | otherwise -> (despedir e (perderVida j), es, True)

-- Rebote dañar a un enemigo:  vy = 200
rebotar :: Jugador -> Jugador
rebotar j = j { velJugador = (vx, 200) }
  where (vx, _) = velJugador j

-- Sale despedido en horizontal, en sentido contrario al enemigo, y hacia arriba
despedir :: Enemigo -> Jugador -> Jugador
despedir e j = j { velJugador = (signum dx * 150, 100) }
  where dx = fst (posJugador j) - fst (posEnemigo e)

-- ============================================================================
-- AUXILIARES
-- ============================================================================

-- Avanza vx = dt*vx, si choca contra una plataforma se pega al lateral y anula vx.
resolverEjeX :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeX dt j ps = maybe avanzado resuelveJugadorX (find (colisionaCon avanzado) ps)
  where
    (vx, vy)       = velJugador j 
    avanzado       = mover (vx * dt) 0 j
    (_, yA)       = posJugador avanzado
    (_, _, wA, _) = boundingBox avanzado
    
    resuelveJugadorX :: Plataforma -> Jugador
    resuelveJugadorX p 
      | vx > 0    = cambiaX (xP - wA / 2)
      | vx < 0    = cambiaX (xP + wP + wA / 2)
      | otherwise = avanzado
      where (xP, _, wP, _) = boundingBox p
    
    cambiaX :: Float -> Jugador
    cambiaX x = avanzado { posJugador = (x, yA), velJugador = (0, vy) }

-- Avanza vy = dt*vy, si choca contra una plataforma, aterriza o golpea el techo y anula vy.
resolverEjeY :: Float -> [Plataforma] -> Jugador -> Jugador
resolverEjeY dt ps j = maybe avanzado resuelveJugadorY (find (colisionaCon avanzado) ps)
  where
    (vx, vy)      = velJugador j 
    avanzado      = mover 0 (vy * dt) j
    (xA, _)       = posJugador avanzado
    (_, _, _, hA) = boundingBox avanzado
    
    resuelveJugadorY :: Plataforma -> Jugador
    resuelveJugadorY p 
      | vy <= 0   = cambiaY (yP + hP + hA / 2)
      | otherwise = cambiaY (yP - hA / 2)
      where (_, yP, _, hP) = boundingBox p
    
    cambiaY :: Float -> Jugador
    cambiaY y = avanzado { posJugador = (xA, y), velJugador = (vx, 0) }

-- Incrementa faseAnim si se cumplen las condiciones sobre las acciones y actualiza mirandoDcha
ajustaAnimacion :: Float -> Jugador -> Jugador
ajustaAnimacion vx0 j = j { faseAnim = fase, mirandoDcha = mirada }
  where
   fase0 = faseAnim j 
   fase = case elegirAccion j of
     SaltarSubiendo | fase0 < 2 -> fase0 + 0.1
     SaltarCayendo  | fase0 < 5 -> fase0 + 0.1
     Caminar                    -> fase0 + 0.2
     _                          -> fase0
   
   mirada
     | vx0 > 0 = True
     | vx0 < 0 = False
     | otherwise = mirandoDcha j

-- Quita una vida al jugador sin bajar nunca de 0
perderVida :: Jugador -> Jugador
perderVida j = j { vidas = max 0 (vidas j - 1) }

-- Suma puntos a la puntuación
sumarPuntos :: Int -> Jugador -> Jugador
sumarPuntos n j = j { puntuacion = puntuacion j + n }