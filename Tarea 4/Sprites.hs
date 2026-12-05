module Sprites
    ( Sprites(..)
    , nombreFrame
    , cargarImagen
    , cargarSecuencia
    , cargarSprites
    , buscarFrames
    , elegirFrame
    ) where

import Codec.Picture (DynamicImage, Image(..), convertRGBA8, readImage)
import qualified Data.Map as M
import Data.Vector.Storable (unsafeToForeignPtr0)
import Graphics.Gloss (BitmapFormat(..), Picture(..), PixelFormat(..), RowOrder(..), bitmapOfForeignPtr, blank, scale)
import Tipos
import Jugador (dimensionesJugador)
import Nivel (NivelData(..))

data Sprites = Sprites
    { acciones   :: M.Map String (M.Map Accion [Picture])
    , plataforma :: [Picture]
    , fondo      :: [Picture]
    , meta       :: [Picture]
    } deriving (Eq, Show)

-- Construye la ruta de un fotograma numerado con tres cifras.
nombreFrame :: FilePath -> Int -> FilePath
nombreFrame prefijo n = prefijo ++ rellenar3 n ++ ".png"
  where
    rellenar3 k
        | k < 10    = "00" ++ show k
        | k < 100   = "0" ++ show k
        | otherwise = show k

-- Carga una imagen PNG y la escala al tamaño deseado.
cargarImagen :: FilePath -> Float -> Float -> IO (Maybe Picture)
cargarImagen ruta anchoObj altoObj = do
    res <- readImage ruta
    return $ case res of
        Left _     -> Nothing
        Right dyn  -> Just (dynamicImageAPicture dyn anchoObj altoObj)

-- Convierte una DynamicImage en un Picture de Gloss escalado.
dynamicImageAPicture :: DynamicImage -> Float -> Float -> Picture
dynamicImageAPicture dyn anchoObj altoObj =
    let img@(Image w h dat) = convertRGBA8 dyn
        (fptr, _) = unsafeToForeignPtr0 dat
        fmt = BitmapFormat TopToBottom PxRGBA
        pic = bitmapOfForeignPtr w h fmt fptr True
        sx = anchoObj / fromIntegral (max 1 (imageWidth img))
        sy = altoObj / fromIntegral (max 1 (imageHeight img))
    in scale sx sy pic

-- Carga una secuencia numerada de imágenes hasta encontrar el primer hueco.
cargarSecuencia :: FilePath -> Float -> Float -> IO [Picture]
cargarSecuencia prefijo ancho alto = bucle 1
  where
    bucle n = do
        mPic <- cargarImagen (nombreFrame prefijo n) ancho alto
        case mPic of
            Nothing  -> return []
            Just pic -> (pic :) <$> bucle (n + 1)

-- Carga todos los sprites necesarios para un nivel.
cargarSprites :: Int -> NivelData -> IO Sprites
cargarSprites n nd = do
    let accsJugador = [Caminar, SaltarSubiendo, SaltarCayendo, Agachar, Parado]
    paresJugador <- mapM (\acc -> do
        let (w, h) = dimensionesJugador acc
        fs <- cargarSecuencia (rutaAccionJugador acc) w h
        return (acc, fs)) accsJugador

    paresEnemigos <- mapM (\tipo -> do
        let pref = "levels/" ++ show n ++ "/sprites/enemies/" ++ tipo ++ "/caminar/" ++ tipo
        fs <- cargarSecuencia pref 100 100
        return (tipo, M.singleton Caminar fs)) (tiposEnemigo nd)

    let mapaAccs = M.fromList (("jugador", M.fromList paresJugador) : paresEnemigos)
        baseNivel = "levels/" ++ show n ++ "/sprites/"

    plats <- cargarSecuencia (baseNivel ++ "platform/platform") 160 60
    fonds <- cargarSecuencia (baseNivel ++ "background/back") 1000 600
    metas <- cargarSecuencia (baseNivel ++ "meta/meta") 100 60

    return Sprites
        { acciones   = mapaAccs
        , plataforma = plats
        , fondo      = fonds
        , meta       = metas
        }
  where
    rutaAccionJugador Caminar        = "sprites/player/walk/walk"
    rutaAccionJugador Parado         = "sprites/player/stop/stop"
    rutaAccionJugador SaltarSubiendo = "sprites/player/jump_up/jump"
    rutaAccionJugador SaltarCayendo  = "sprites/player/jump_down/jump"
    rutaAccionJugador Agachar        = "sprites/player/crouch/crouch"

-- Busca los fotogramas de una entidad y acción en el diccionario de sprites.
buscarFrames :: String -> Accion -> Sprites -> [Picture]
buscarFrames clave acc sp =
    let mapaEntidad = M.findWithDefault M.empty clave (acciones sp)
    in M.findWithDefault [] acc mapaEntidad

-- Selecciona cíclicamente el fotograma correspondiente a una fase.
elegirFrame :: Float -> [Picture] -> Picture
elegirFrame _ []    = blank
elegirFrame fase fs = fs !! (floor fase `mod` length fs)