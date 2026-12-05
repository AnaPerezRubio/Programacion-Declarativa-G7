-- ============================================================================
-- Módulo Nivel
--
-- Lectura y validación de niveles (con Either) y paso del mapa a los
-- objetos del mundo.
--
-- Un fichero de nivel tiene una cabecera (NOMBRE, FONDOS, META OFFSET,
-- TIPOS DE ENEMIGO y líneas ENEMIGO n:), una línea '---' y el mapa.
--
--        líneas del fichero --> parsearNivelCompleto --> NivelData
--        NivelData --> gridAPlataformas / 
--                      metasDesdeMatriz /
--                      enemigosDesdeMatriz --> objetos del mundo
-- ============================================================================

module Nivel
  ( -- TIPOS
    ErrorNivel(..)
  , DatosEnemigo(..)
  , NivelData(..)
    -- UTILIDADES DE TEXTO
  , splitOn
  , buscarClave
    -- ANÁLISIS DE FICHERO DE NIVEL 
  , parsearEnemigo
  , parsearFichero
  , validarNivel
  , parsearNivelCompleto
    -- MAPA A OBJETO 
  , gridAPlataformas
  , metasDesdeMatriz
  , enemigosDesdeMatriz
  ) where

import Control.Monad (guard)
import Data.Array (assocs, elems)
import qualified Data.List as L
import qualified Data.Map as Map
import Matriz (Matriz, gridAMatriz, posicionMundo, posicionesDe)
import Objeto (Enemigo(..), Meta(..), Plataforma(..))
import Text.Read (readMaybe)
import Tipos (BoundingBox, Celda(..), Vector2, altoBaldosa, anchoBaldosa, esMeta, esSolido, parsearGrid)

-- ============================================================================
-- TIPOS
-- ============================================================================

-- Motivos por los que un nivel puede ser inválido.
data ErrorNivel
  = FormatoInvalido String
  | NivelSinMeta
  | NivelConVariasMetas Int
  | EnemigoDesconocido String
  | ErrorFichero String
  deriving (Eq, Show)

-- Datos de un tipo de enemigo, según la cabecera del nivel.
data DatosEnemigo = DatosEnemigo
  { idDatos      :: String
  , tipoSprite   :: String
  , periodoDatos :: Int
  , mortal       :: Bool
  , tamEnemigo   :: Vector2
  , offsetCaja   :: BoundingBox
  , patronDatos  :: [Vector2]
  } deriving (Eq, Show)

-- Nivel ya interpretado: nombre, fondos, mapa, desplazamiento de la meta y enemigos
data NivelData = NivelData
  { nombreNivel  :: String
  , fondos       :: [Int]
  , matrizNivel  :: Matriz
  , metaOffset   :: Vector2
  , enemigosData :: Map.Map String DatosEnemigo
  , tiposEnemigo :: [String]
  } deriving (Eq, Show)

-- ============================================================================
-- UTILIDADES DE TEXTO 
-- ============================================================================

-- Divide una cadena por un carácter separador
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])  -> [a]
  (a, _:b) -> a : splitOn c b

-- Devuelve lo que sigue a la clave en la primera línea que empiece por ella
buscarClave :: String -> [String] -> Maybe String
buscarClave _ [] = Nothing
buscarClave clave (l:ls) = case L.stripPrefix clave l of
  Just resto -> Just resto
  Nothing    -> buscarClave clave ls

-- Convierte un Maybe en Either con un FormatoInvalido que lleva el mensaje dado
aEither :: String -> Maybe a -> Either ErrorNivel a
aEither msg = maybe (Left (FormatoInvalido msg)) Right

-- Auxiliar para parsearEnemigo. Toma la primera palabra de una cadena y el resto, Nothing si no hay ninguna.
primeraPalabra :: String -> Maybe (String, String)
primeraPalabra s = case break (== ' ') (dropWhile (== ' ') s) of
  ("", _)    -> Nothing
  (x, resto) -> Just (x, resto)

-- Auxiliar para parsearEnemigo. Lee un valor al comienzo admitiendo paréntesis y devuelve el resto.
leePrefijo :: Read a => String -> Maybe (a, String)
leePrefijo s = case reads s of
  [(x, resto)] -> Just (x, resto)
  _            -> Nothing

-- Elimina los espacios en blanco del principio y final.
trim :: String -> String
trim = L.dropWhileEnd (== ' ') . dropWhile (== ' ')

-- ============================================================================
-- ANÁLISIS FICHERO DE NIVEL
-- ============================================================================

-- Interpreta el texto de cabecera de ENEMIGO n: ...
parsearEnemigo :: String -> Maybe DatosEnemigo
parsearEnemigo linea = do
  (ident, r1)        <- primeraPalabra linea
  (tipo, r2)         <- primeraPalabra r1
  
  (periodoTexto, r3) <- primeraPalabra r2
  periodo            <- readMaybe periodoTexto
  
  (mortalTexto, r4)  <- primeraPalabra r3
  esMortal           <- readMaybe mortalTexto
  
  (tam, r5)          <- leePrefijo r4
  (offset, r6)       <- leePrefijo r5
  (patron, r7)       <- leePrefijo r6
  
  guard (all (== ' ') r7)
  
  return (DatosEnemigo ident tipo periodo esMortal tam offset patron)

-- Separa cabecera y mapa por la línea '---' (ignorando líneas en blanco del mapa)
separarMapa :: [String] -> Either ErrorNivel ([String], [String])
separarMapa lineas = case break (== "---") lineas of
  (_, [])            -> Left (FormatoInvalido "falta el separador '---'")
  (cabecera, _:resto) ->
    let mapa = filter (not . null) resto
    in if null mapa
         then Left (FormatoInvalido "no hay mapa tras el separador '---'")
         else Right (cabecera, mapa)

-- Auxiliar para parsearFichero. Lee las líneas ENEMIGO 1:, ENEMIGO 2:,... hasta que falte alguna.
parsearEnemigos :: [String] -> Either ErrorNivel [DatosEnemigo]
parsearEnemigos lineas = leeEnemigo 1
  where
    leeEnemigo :: Int -> Either ErrorNivel [DatosEnemigo]
    leeEnemigo k = case buscarClave ("ENEMIGO " ++ show k ++ ":") lineas of
      Nothing  -> Right []
      Just txt -> do
        datos <- aEither ("ENEMIGO " ++ show k ++ " mal formado") (parsearEnemigo txt)
        resto <- leeEnemigo (k + 1)
        return (datos : resto)

-- Auxiliar para parsearFichero. Interpreta un desplazamiento "x,y" (con o sin espacios tras la coma).
parsearOffset :: String -> Maybe Vector2
parsearOffset txt = case mapM readMaybe (splitOn ',' txt) of
  Just [x, y] -> Just (x, y)
  _           -> Nothing

-- Interpreta las líneas de un fichero de nivel (cabecera, '---' y mapa)
parsearFichero :: [String] -> Either ErrorNivel NivelData
parsearFichero lineas = do
  (cabecera, mapa) <- separarMapa lineas
  nombre    <- aEither "falta la clave 'NOMBRE: '" (buscarClave "NOMBRE: " cabecera)
  
  fondosTxt <- aEither "falta la clave 'FONDOS: '" (buscarClave "FONDOS: " cabecera)
  fondosNum <- aEither "FONDOS no válido" (mapM readMaybe (splitOn ',' fondosTxt))
  
  offSetTxt <- aEither "falta la clave 'META OFFSET:'" (buscarClave "META OFFSET:" cabecera)
  offSet    <- aEither "META OFFSET no valido" (parsearOffset offSetTxt)
  
  tiposTxt  <- aEither "falta la clave 'TIPOS DE ENEMIGO:'" (buscarClave "TIPOS DE ENEMIGO:" cabecera)
  let tipos = (filter (not . null) . map trim . splitOn ',') tiposTxt
  
  datosEnemigos <- parsearEnemigos cabecera
  
  return NivelData 
         { nombreNivel = nombre
         , fondos      = fondosNum
         , matrizNivel = gridAMatriz (parsearGrid mapa)
         , metaOffset  = offSet
         , enemigosData = Map.fromList [(idDatos d , d) | d <- datosEnemigos]
         , tiposEnemigo = tipos }

-- Valida que el nivel tenga exactamente una meta y que todos los enemigos estén declarados.
validarNivel :: NivelData -> Either ErrorNivel NivelData
validarNivel nd 
  | nMetas == 0 = Left NivelSinMeta
  | nMetas > 1  = Left (NivelConVariasMetas nMetas)
  | otherwise   = case desconocidos of
      []    -> Right nd
      (i:_) -> Left (EnemigoDesconocido i)
  where 
    m      = matrizNivel nd
    nMetas = length (posicionesDe esMeta m)
    desconocidos = [ i | InicioEnemigo i <- elems m, Map.notMember i (enemigosData nd)]

-- Interpreta y después valida un nivel
parsearNivelCompleto :: [String] -> Either ErrorNivel NivelData
parsearNivelCompleto lineas = parsearFichero lineas >>= validarNivel

-- ============================================================================
-- MAPA A OBJETOS
-- ============================================================================

-- Una plataforma por cada celda sólida
gridAPlataformas :: Matriz -> [Plataforma]
gridAPlataformas m =
  [ Plataforma (x, y, anchoBaldosa, altoBaldosa)
  | p <- posicionesDe esSolido m
  , let (x, y) = posicionMundo m p
  ]

-- Una meta por cada celda META
metasDesdeMatriz :: Vector2 -> Matriz -> [Meta]
metasDesdeMatriz (xo, yo) m =
  [ Meta (x + anchoBaldosa / 2 + xo, y + yo)
  | p <- posicionesDe esMeta m
  , let (x, y) = posicionMundo m p
  ]

-- Un enemigo centrado en cada celda de InicioEnemigo, numerados a partir del 0.
enemigosDesdeMatriz :: Map.Map String DatosEnemigo -> Matriz -> Map.Map Int Enemigo
enemigosDesdeMatriz datos m = Map.fromList (zip [0..] enemigos)
  where enemigos = [ creaEnemigo d (posicionMundo m p)
                   | (p, InicioEnemigo i) <- assocs m
                   , Just d <- [Map.lookup i datos] ]
                   
-- Crea un enemigo centrado en la celda cuya esquina inferior izquierda es (x, y)
creaEnemigo :: DatosEnemigo -> Vector2 -> Enemigo
creaEnemigo d (x, y) = Enemigo
  { idEnemigo    = idDatos d
  , posEnemigo   = (x + anchoBaldosa / 2, y + snd (tamEnemigo d) / 2)
  , velEnemigo   = case patronDatos d of
                     []     -> (0, 0)
                     (v: _) -> v
  , dimEnemigo   = tamEnemigo d
  , hitOffset    = offsetCaja d
  , patronMov    = patronDatos d
  , periodoMov   = periodoDatos d
  , contador     = 0
  , indicePatron = 0
  , tiempoMuerte = Nothing
  , puedeMorir   = mortal d
  }
  