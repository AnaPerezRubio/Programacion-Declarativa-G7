-- ============================================================================
-- Módulo Render
--
-- Dibujo del mundo con Gloss (devuelve Picture): fondos que se
-- repiten, plataformas, meta, enemigos vivos y jugador con sus sprites,
-- con la cámara siguiendo al jugador, más el HUD y los mensajes de estado.
-- ============================================================================

module Render
  ( dibujarMundo
  ) where

import qualified Data.Map as Map
import Graphics.Gloss (Color, Picture, black, blue, yellow, blank, color, green, pictures,
                       rectangleSolid, red, scale, text, translate, makeColorI)
import Jugador (Jugador, dimensionesJugador, elegirAccion, faseAnim, mirandoDcha, posJugador,
                puntuacion, vidas)
import Mundo (Mundo(..), camaraX)
import Nivel (DatosEnemigo(..), NivelData(..))
import Objeto (Enemigo(..), Meta, Objeto(..), Plataforma, enemigosVivos)
import Sprites (Sprites(..), buscarFrames, elegirFrame)
import Tipos (Accion(..), EstadoJuego(..))

-- ============================================================================
-- DIBUJAR EL MUNDO
-- ============================================================================

-- Escena (desplazada según la cámara), HUD fijo y mensaje de estado
dibujarMundo :: Mundo -> Picture
dibujarMundo m = pictures [escena, dibujarHUD m, dibujarMensaje m]
  where
    escena = translate (negate (camaraX m)) 0 (pictures (concat
      [ [dibujarFondos m]
      , map (dibujarPlataforma (spritesM m)) (plataformasM m)
      , map (dibujarMeta m) (metasM m)
      , map (dibujarEnemigo m) (Map.elems (enemigosVivos (enemigosM m)))
      , [dibujarJugador (spritesM m) (jugadorM m)]
      ]))
      
-- ============================================================================
-- HUD Y MENSAJES
-- ============================================================================

-- Nivel, vidas y puntos en la esquina superior izquierda (no se mueve con la cámara)
dibujarHUD :: Mundo -> Picture
dibujarHUD m = translate (-480) 265 (scale 0.15 0.15 (color black (text txt)))
  where
    j   = jugadorM m
    txt = "Nivel " ++ show (nivelNum m) ++ "   Vidas: " ++ show (vidas j) ++ "   Puntos: " ++ show (puntuacion j)

-- Texto centrado según el estado (nada mientras se juega)
dibujarMensaje :: Mundo -> Picture
dibujarMensaje m = case estadoM m of
  Jugando                          -> blank
  PierdeVida                       -> mensaje yellow "has perdido una vida"
  GameOver                         -> conInstruccion (mensaje red "GAME OVER")
  NivelCompletado | registradaM m  -> conInstruccion (mensaje green "FIN DEL JUEGO")
                  | otherwise      -> mensaje green "¡nivel completado!"
  where
    -- Texto grande del color de cada estado, grueso y con sombra negra, centrado en la pantalla
    mensaje :: Color -> String -> Picture
    mensaje col = textoConSombra col 0.35
    
    -- Añade debajo, en pequeño, cómo volver a empezar
    conInstruccion :: Picture -> Picture
    conInstruccion p = pictures [p, translate 0 (-70) (textoConSombra red 0.15 "Pulsa R para volver a empezar")]

-- ============================================================================
-- TEXTO
-- ============================================================================

-- Texto centrado en (0,0), engrosado y con una sombra negra desplazada abajo a la derecha
textoConSombra :: Color -> Float -> String -> Picture
textoConSombra col esc s = translate (-ancho / 2) (-alto / 2) (pictures [sombra, relleno])
  where
    ancho   = fromIntegral (length s) * anchoLetra * esc
    alto    = altoLetra * esc
    sombra  = translate 2 (-2) (grueso black)
    relleno = grueso col

    -- Dibuja el texto varias veces ligeramente desplazado para que las líneas sean más gruesas
    grueso :: Color -> Picture
    grueso c = pictures [ translate dx dy (scale esc esc (color c (text s)))
                        | dx <- [0, 1, 2], dy <- [0, 1, 2] ]

-- Ancho aproximado de una letra de la fuente de Gloss a escala 1 (para centrar)
anchoLetra :: Float
anchoLetra = 80

-- Alto aproximado de una mayúscula de la fuente de Gloss a escala 1
altoLetra :: Float
altoLetra = 100

-- ============================================================================
-- AUXILIARES DEL MUNDO
-- ============================================================================

-- Fondos: uno cada 1000 unidades, elegidos de fondos nd (cíclicamente) y módulo las imágenes cargadas
dibujarFondos :: Mundo -> Picture
dibujarFondos m
  | null imgs || null indices = pictures [ translate (fromIntegral k * 1000) 0 cielo | k <- [kIni, kIni + 1] ]
  | otherwise = pictures [ translate (fromIntegral k * 1000) 0 (fondoN k) | k <- [kIni, kIni + 1] ]
  where
    imgs    = fondo (spritesM m)
    indices = fondos (nivelM m)
    kIni    = floor (camaraX m / 1000) :: Int
    cielo   = color (makeColorI 135 206 235 255) (rectangleSolid 1000 600)

    -- Imagen del tramo k de fondo
    fondoN :: Int -> Picture
    fondoN k = imgs !! ((indices !! (k `mod` length indices)) `mod` length imgs)

-- Plataforma centrada en su caja
dibujarPlataforma :: Sprites -> Plataforma -> Picture
dibujarPlataforma ss p = translate (x + w / 2) (y + h / 2) (sprite (makeColorI 139 69 19 255) w h 0 (plataforma ss))
  where (x, y, w, h) = boundingBox p

-- Meta centrada en su caja (animada con el tiempo)
dibujarMeta :: Mundo -> Meta -> Picture
dibujarMeta m mt = translate (x + w / 2) (y + h / 2) (sprite yellow w h (tiempoM m * 5) (meta (spritesM m)))
  where (x, y, w, h) = boundingBox mt

-- Enemigo en su centro, escalado por su tamaño y reflejado según su velocidad horizontal
dibujarEnemigo :: Mundo -> Enemigo -> Picture
dibujarEnemigo m e = translate x y (reflejo (scale (w / 100) (h / 100) img))
  where
    (x, y)  = posEnemigo e
    (w, h)  = dimEnemigo e
    tipo    = maybe "" tipoSprite (Map.lookup (idEnemigo e) (enemigosData (nivelM m)))
    img     = sprite red 100 100 (tiempoM m * 8) (buscarFrames tipo Caminar (spritesM m))
    reflejo = if fst (velEnemigo e) < 0 then scale (-1) 1 else id

-- Jugador en su centro, con el fotograma de su acción y reflejado si mira a la izquierda
dibujarJugador :: Sprites -> Jugador -> Picture
dibujarJugador ss j = translate x y (reflejo img)
  where
    (x, y)  = posJugador j
    accion  = elegirAccion j
    (w, h)  = dimensionesJugador accion
    img     = sprite blue w h (faseAnim j) (buscarFrames "jugador" accion ss)
    reflejo = if mirandoDcha j then id else scale (-1) 1

-- Fotograma de una secuencia o, si no hay imágenes, un rectángulo de color de w x h
sprite :: Color -> Float -> Float -> Float -> [Picture] -> Picture
sprite col w h _ []    = color col (rectangleSolid w h)
sprite _ _ _ fase fs   = elegirFrame fase fs