-- ============================================================================
-- Módulo Sprites
--
-- Carga y almacenamiento de imágenes de animacion para todos los elementos del juego.
-- ============================================================================

module Sprites
    -- TIPOS
  ( Sprites(..)
    -- CARGA DE SPRITES
  , nombreFrame
  , cargarImagen
  , cargarSecuencia
  , cargarSprites
    -- ELEGIR FOTOGRAMAS
  , buscarFrames
  , elegirFrame
  ) where

import qualified Data.Map as Map
import Codec.Picture (DynamicImage, Image(..), convertRGBA8, readImage)
import qualified Data.Vector.Storable as V
import Graphics.Gloss (BitmapFormat(..), PixelFormat(..), Picture, RowOrder(..), bitmapOfForeignPtr, blank, scale)
import Jugador (dimensionesJugador)
import Nivel (NivelData(..))
import Tipos (Accion(..))


-- ============================================================================
--  TIPOS
-- ============================================================================

data Sprites = Sprites
  { acciones :: Map.Map String (Map.Map Accion [Picture])   -- entidad -> acción -> fotogramas
  , plataforma, fondo, meta :: [Picture] }

-- ============================================================================
--  CARGA DE IMÁGENES
-- ============================================================================

-- Ruta del fotograma n rellenando el numero hasta las 3 cifras
nombreFrame :: FilePath -> Int -> FilePath
nombreFrame prefijo n = prefijo ++ tresCifras ++ ".png"
  where 
    tresCifras
      | n < 10    = "00" ++ show n
      | n < 100   = "0" ++ show n 
      | otherwise = show n
   
-- Lee una imagen y la escala a ancho x alto.
cargarImagen :: FilePath -> Float -> Float -> IO (Maybe Picture)
cargarImagen ruta ancho alto = do
  res <- readImage ruta
  case res of
    Left _    -> return Nothing
    Right img -> return (Just (conviertePicture img))
  
  where
    conviertePicture :: DynamicImage -> Picture
    conviertePicture din = scale (ancho / fromIntegral w) (alto / fromIntegral h) mapaBits
      where
        img = convertRGBA8 din  -- [R,G,B,A, ...]
        w   = imageWidth img 
        h   = imageHeight img
        -- Puntero con el vector img
        (ptr, _) = V.unsafeToForeignPtr0 (imageData img)
        -- Picture
        mapaBits = bitmapOfForeignPtr w h (BitmapFormat TopToBottom PxRGBA) ptr True

-- Carga los sprites de una carpeta (img001.png...) hasta el primero que falte
cargarSecuencia :: FilePath -> Float -> Float -> IO [Picture]
cargarSecuencia prefijo ancho alto = cargaSec 1
  where
    cargaSec :: Int -> IO [Picture]
    cargaSec n = do
      img <- cargarImagen (nombreFrame prefijo n) ancho alto
      case img of
        Nothing  -> return []
        Just pic -> do 
          ret <- cargaSec (n+1)
          return (pic:ret)

-- Carga todos los sprites del nivel: jugador, plataforma, fondos, meta y enemigos
cargarSprites :: Int -> NivelData -> IO Sprites 
cargarSprites n nd = do
  jugador  <- mapM cargarAccionJugador accionesJugador
  enemigos <- mapM cargarEnemigo (tiposEnemigo nd)
  plat     <- cargarSecuencia (dirNivel ++ "platform/platform") 160 60
  fondos'  <- cargarSecuencia (dirNivel ++ "background/back") 1000 600
  met      <- cargarSecuencia (dirNivel ++ "meta/meta") 100 60
  return Sprites
    { acciones   = Map.fromList (("jugador", Map.fromList jugador) : enemigos)
    , plataforma = plat
    , fondo      = fondos'
    , meta       = met
    }
  where
    -- Carpeta de sprites del nivel
    dirNivel :: FilePath
    dirNivel = "levels/" ++ show n ++ "/sprites/"

    -- Acciones del jugador y su carpeta/prefijo (jump_up y jump_down usan el prefijo jump)
    accionesJugador :: [(Accion, FilePath)]
    accionesJugador =
      [ (Caminar,        "walk/walk")
      , (Parado,         "stop/stop")
      , (SaltarSubiendo, "jump_up/jump")
      , (SaltarCayendo,  "jump_down/jump")
      , (Agachar,        "crouch/crouch")
      ]

    -- Fotogramas de una acción del jugador, al tamaño de su caja en esa acción
    cargarAccionJugador :: (Accion, FilePath) -> IO (Accion, [Picture])
    cargarAccionJugador (a, ruta) = do
      fs <- cargarSecuencia ("sprites/player/" ++ ruta) w h
      return (a, fs)
      where (w, h) = dimensionesJugador a

    -- Fotogramas de un tipo de enemigo (solo tiene la acción Caminar)
    cargarEnemigo :: String -> IO (String, Map.Map Accion [Picture])
    cargarEnemigo tipo = do
      fs <- cargarSecuencia (dirNivel ++ "enemies/" ++ tipo ++ "/caminar/" ++ tipo) 100 100
      return (tipo, Map.fromList [(Caminar, fs)])

-- ============================================================================
--  ELEGIR FOTOGRAMAS
-- ============================================================================

-- Fotogramas de una acción dada, [] si falta la entidad o la acción.
buscarFrames :: String -> Accion -> Sprites -> [Picture]
buscarFrames clave accion sprites = Map.findWithDefault [] accion accionesEntidad
  where accionesEntidad = Map.findWithDefault Map.empty clave (acciones sprites)

-- El fotograma floor fase de la lista (cíclicamente), blank si la lista es vacía.
elegirFrame :: Float -> [Picture] -> Picture
elegirFrame _ []    = blank
elegirFrame fase fs = fs !! (floor fase `mod` length fs)