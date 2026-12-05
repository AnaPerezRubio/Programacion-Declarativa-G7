module Jugador
    ( Jugador
    , posJugador
    , velJugador
    , vidas
    , puntuacion
    , faseAnim
    , mirandoDcha
    , agachado
    , dimensionesJugador
    , elegirAccion
    , crearJugador
    , reaparecer
    , mover
    , aplicarGravedad
    , estaEnSuelo
    , moverYResolver
    , resolverCaida
    , tocaMeta
    , correr
    , pararX
    , saltar
    , agachar
    , levantar
    , resolverColisionEnemigos
    ) where

import Tipos
import Objeto
import Data.List
import qualified Data.Map as M

data Jugador = Jugador
    { posJugador  :: Vector2
    , velJugador  :: Vector2
    , vidas       :: Int
    , puntuacion  :: Int
    , faseAnim    :: Float
    , mirandoDcha :: Bool
    , agachado    :: Bool
    } deriving (Eq, Show)


-- Devuelve las dimensiones de la caja según la acción del jugador
dimensionesJugador :: Accion -> Vector2
dimensionesJugador Caminar        = (60, 90)
dimensionesJugador Parado         = (60, 90)
dimensionesJugador SaltarSubiendo = (40, 90)
dimensionesJugador SaltarCayendo  = (40, 90)
dimensionesJugador Agachar        = (40, 90)


-- Determina la acción actual del jugador según su estado y velocidad
elegirAccion :: Jugador -> Accion
elegirAccion j
    | vy > 1     = SaltarSubiendo
    | vy < 0     = SaltarCayendo
    | agachado j = Agachar
    | vx == 0    = Parado
    | otherwise  = Caminar
  where
    (vx, vy) = velJugador j

instance Objeto Jugador where
    posicion = posJugador
    boundingBox j =
        let (x, y) = posJugador j
            (w, h) = case elegirAccion j of
                       Caminar -> (60, 90)
                       Parado  -> (60, 90)
                       _       -> (40, 90)
        in (x - w / 2, y - h / 2, w, h)
    animar dt j = mover dt 0 j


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

-- Reaparece al jugador en una nueva posición con velocidad (0, 0)
reaparecer :: Vector2 -> Jugador -> Jugador
reaparecer pos j = j { posJugador = pos, velJugador = (0, 0) }

-- Desplaza la posición del jugador (dx, dy) o según tiempo/velocidad
mover :: Float -> Float -> Jugador -> Jugador
mover dx dy j =
    let (x, y) = posJugador j
    in j { posJugador = (x + dx, y + dy) }

-- Aplica la aceleración de la gravedad a la velocidad vertical del jugador.
aplicarGravedad :: Float -> Jugador -> Jugador
aplicarGravedad dt j =
    let (vx, vy) = velJugador j
    in j { velJugador = (vx, vy + gravedad * dt) }

-- Comprueba si hay alguna plataforma justo debajo de los pies del jugador.
estaEnSuelo :: [Plataforma] -> Jugador -> Bool
estaEnSuelo ps j =
    let (bx, by, bw, _) = boundingBox j
        franja = (bx, by - 2, bw, 2)
    in any (\(Plataforma pBox) -> solapan franja pBox) ps

-- Mueve al jugador y resuelve colisiones con plataformas en ejes separados.
moverYResolver :: Float -> Jugador -> [Plataforma] -> Jugador
moverYResolver dt j ps =
    let (vxAntes, _) = velJugador j
        jX = resolverEjeX dt j ps
        jY = resolverEjeY dt jX ps
        accionRes = elegirAccion jY
        fase' = case accionRes of
            SaltarSubiendo -> if faseAnim jY < 2 then faseAnim jY + 0.1 else faseAnim jY
            SaltarCayendo  -> if faseAnim jY < 5 then faseAnim jY + 0.1 else faseAnim jY
            Caminar        -> faseAnim jY + 0.2
            _              -> faseAnim jY
        mira'
            | vxAntes > 0 = True
            | vxAntes < 0 = False
            | otherwise   = mirandoDcha jY
    in jY { faseAnim = fase', mirandoDcha = mira' }

-- Resuelve el desplazamiento y colisión horizontal.
resolverEjeX :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeX dt j ps =
    let (vx, vy) = velJugador j
        jMov = mover (vx * dt) 0 j
        (_, _, ancho, _) = boundingBox jMov
    in case find (colisionaCon jMov) ps of
        Nothing -> jMov
        Just (Plataforma (xPlat, _, anchoPlat, _)) ->
            let (_, yAct) = posJugador jMov
                xNueva = if vx > 0
                         then xPlat - ancho / 2
                         else xPlat + anchoPlat + ancho / 2
            in jMov { posJugador = (xNueva, yAct), velJugador = (0, vy) }

-- Resuelve el desplazamiento y colisión vertical.
resolverEjeY :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeY dt j ps =
    let (vx, vy) = velJugador j
        jMov = mover 0 (vy * dt) j
        (_, _, _, alto) = boundingBox jMov
    in case find (colisionaCon jMov) ps of
        Nothing -> jMov
        Just (Plataforma (_, yPlat, _, altoPlat)) ->
            let (xAct, _) = posJugador jMov
                yNueva = if vy <= 0
                         then yPlat + altoPlat + alto / 2
                         else yPlat - alto / 2
            in jMov { posJugador = (xAct, yNueva), velJugador = (vx, 0) }

-- Comprueba si el jugador ha caído al vacío y le resta una vida.
resolverCaida :: Jugador -> (Jugador, Bool)
resolverCaida j
    | snd (posJugador j) < -1000 =
        (j { vidas = max 0 (vidas j - 1) }, True)
    | otherwise = (j, False)

-- Indica si el jugador colisiona con alguna meta.
tocaMeta :: Jugador -> [Meta] -> Bool
tocaMeta = colisionaConAlguno

-- Fija la velocidad horizontal del jugador y lo levanta si estaba agachado.
correr :: Float -> Jugador -> Jugador
correr vx j =
    let (_, vy) = velJugador j
    in j { velJugador = (vx, vy), agachado = False }

-- Detiene el movimiento horizontal del jugador.
pararX :: Jugador -> Jugador
pararX j =
    let (_, vy) = velJugador j
    in j { velJugador = (0, vy) }

-- Hace saltar al jugador si está apoyado en el suelo.
saltar :: [Plataforma] -> Jugador -> Jugador
saltar ps j
    | estaEnSuelo ps j =
        let (vx, _) = velJugador j
        in j { velJugador = (vx, 300), faseAnim = 0, agachado = False }
    | otherwise = j

-- Agacha al jugador si está en el suelo.
agachar :: [Plataforma] -> Jugador -> Jugador
agachar ps j
    | estaEnSuelo ps j = j { velJugador = (0, 0), agachado = True }
    | otherwise        = j

-- Levanta al jugador dejándolo de pie.
levantar :: Jugador -> Jugador
levantar j = j { agachado = False, faseAnim = 0 }

-- Resuelve las colisiones del jugador con los enemigos vivos.
resolverColisionEnemigos :: Float -> Jugador -> M.Map Int Enemigo -> (Jugador, M.Map Int Enemigo, Bool)
resolverColisionEnemigos t j es =
    let colisionados = M.toAscList $ M.filter (\e -> vivo e && colisionaCon j e) es
    in case colisionados of
        [] -> (j, es, False)
        ((k, e):_) ->
            case ladoColision (boundingBox j) (boundingBox e) of
                Arriba | puedeMorir e ->
                    let (vx, _) = velJugador j
                        j'  = j { velJugador = (vx, 200), puntuacion = puntuacion j + 100 }
                        es' = M.adjust (\en -> en { tiempoMuerte = Just t }) k es
                    in (j', es', False)
                _ ->
                    let dx  = fst (posJugador j) - fst (posEnemigo e)
                        imp = if dx == 0 then 150 else signum dx * 150
                        j'  = j { vidas = max 0 (vidas j - 1), velJugador = (imp, 100) }
                    in (j', es, True)

