module Render
    ( dibujarMundo
    ) where

import qualified Data.Map as M
import Graphics.Gloss
import Tipos
import Objeto
import Jugador
import Nivel
import Sprites
import Mundo

-- Dibuja el estado completo del mundo en una Picture de Gloss.
dibujarMundo :: Mundo -> Picture
dibujarMundo m = pictures [capaEscena, capaHUD, capaEstado]
  where
    cx = camaraX m
    sp = spritesM m
    nd = nivelM m

    capaEscena = translate (-cx) 0 $ pictures
        [ dibujarFondos cx nd sp
        , pictures (map (dibujarPlataforma sp) (plataformasM m))
        , pictures (map (dibujarMeta sp (tiempoM m)) (metasM m))
        , pictures (map (dibujarEnemigo (tiempoM m) nd sp) (M.elems (enemigosVivos (enemigosM m))))
        , dibujarJugador sp (jugadorM m)
        ]

    capaHUD =
        let j = jugadorM m
            textoHUD = "Nivel: " ++ nombreNivel nd
                    ++ "   Vidas: " ++ show (vidas j)
                    ++ "   Puntos: " ++ show (puntuacion j)
        in translate (-480) 265 $ scale 0.16 0.16 $ color white (text textoHUD)

    capaEstado = case estadoM m of
        PierdeVida      -> mensajeCentro yellow "¡Has perdido una vida!"
        GameOver        -> mensajeCentro red "GAME OVER"
        NivelCompletado -> mensajeCentro green "¡NIVEL COMPLETADO!"
        Jugando         -> blank

    mensajeCentro col txt =
        translate (-220) 0 $ scale 0.35 0.35 $ color col (text txt)

-- Dibuja los fondos repetidos horizontalmente cada 1000 unidades.
dibujarFondos :: Float -> NivelData -> Sprites -> Picture
dibujarFondos cx nd sp =
    let indices = fondos nd
        imgs = fondo sp
        kCentro = floor (cx / 1000) :: Int
        secciones = [kCentro - 1, kCentro, kCentro + 1]
    in pictures [ dibujarSeccion k indices imgs | k <- secciones ]
  where
    dibujarSeccion k indices imgs =
        let x = fromIntegral k * 1000
            pic = case (indices, imgs) of
                ([], _) -> color (makeColorI 135 206 235 255) (rectangleSolid 1000 600)
                (_, []) -> color (makeColorI 135 206 235 255) (rectangleSolid 1000 600)
                _       ->
                    let idxFondo = indices !! (k `mod` length indices)
                    in imgs !! (idxFondo `mod` length imgs)
        in translate x 0 pic

-- Dibuja una plataforma usando su sprite o un rectángulo marrón si falta.
dibujarPlataforma :: Sprites -> Plataforma -> Picture
dibujarPlataforma sp (Plataforma (x, y, w, h)) =
    let pic = case plataforma sp of
            (p:_) -> p
            []    -> color (makeColorI 139 69 19 255) (rectangleSolid w h)
    in translate (x + w / 2) (y + h / 2) pic

-- Dibuja la meta animada o un rectángulo dorado.
dibujarMeta :: Sprites -> Float -> Meta -> Picture
dibujarMeta sp t m@(Meta (x, y)) =
    let (_, _, w, h) = boundingBox m
        pic = case meta sp of
            [] -> color yellow (rectangleSolid w h)
            fs -> elegirFrame (t * 4) fs
    in translate (x + w / 2) (y + h / 2) pic

-- Dibuja un enemigo escalado y reflejado según su velocidad horizontal.
dibujarEnemigo :: Float -> NivelData -> Sprites -> Enemigo -> Picture
dibujarEnemigo t nd sp e =
    let (x, y) = posEnemigo e
        (w, h) = dimEnemigo e
        (vx, _) = velEnemigo e
        dir = if vx < 0 then -1 else 1
        tipo = maybe (idEnemigo e) tipoSprite (M.lookup (idEnemigo e) (enemigosData nd))
        fs = buscarFrames tipo Caminar sp
        pic = case fs of
            [] -> color red (rectangleSolid w h)
            _  -> scale (dir * w / 100) (h / 100) (elegirFrame (t * 6) fs)
    in translate x y pic

-- Dibuja al jugador reflejado según hacia dónde mire.
dibujarJugador :: Sprites -> Jugador -> Picture
dibujarJugador sp j =
    let (x, y) = posJugador j
        acc = elegirAccion j
        (w, h) = dimensionesJugador acc
        dir = if mirandoDcha j then 1 else -1
        fs = buscarFrames "jugador" acc sp
        pic = case fs of
            [] -> color blue (rectangleSolid w h)
            _  -> scale dir 1 (elegirFrame (faseAnim j) fs)
    in translate x y pic