module Nivel
    ( DatosEnemigo(..)
    , NivelData(..)
    , ErrorNivel(..)
    , parsearEnemigo
    , parsearFichero
    , validarNivel
    , parsearNivelCompleto
    , gridAPlataformas
    , metasDesdeMatriz
    , enemigosDesdeMatriz
    ) where

import Data.Char 
import Data.List 
import qualified Data.Map as M
import Text.Read 
import Tipos
import Matriz
import Objeto

data DatosEnemigo = DatosEnemigo
    { idDatos      :: String
    , tipoSprite   :: String
    , periodoDatos :: Int
    , mortal       :: Bool
    , tamEnemigo   :: Vector2
    , offsetCaja   :: BoundingBox
    , patronDatos  :: [Vector2]
    } deriving (Eq, Show)

data NivelData = NivelData
    { nombreNivel  :: String
    , fondos       :: [Int]
    , matrizNivel  :: Matriz
    , metaOffset   :: Vector2
    , enemigosData :: M.Map String DatosEnemigo
    , tiposEnemigo :: [String]
    } deriving (Eq, Show)

data ErrorNivel
    = FormatoInvalido String
    | NivelSinMeta
    | NivelConVariasMetas Int
    | EnemigoDesconocido String
    | ErrorFichero String
    deriving (Eq, Show)

-- Parsea la definición de un enemigo de la cabecera.
parsearEnemigo :: String -> Maybe DatosEnemigo
parsearEnemigo linea = do
    let s0 = trim linea
    (idStr, r1)  <- siguienteToken s0
    (tipoStr, r2) <- siguienteToken (trim r1)
    (perStr, r3)  <- siguienteToken (trim r2)
    (morStr, r4)  <- siguienteToken (trim r3)
    per <- readMaybe perStr
    mor <- readMaybe morStr
    (tamStr, r5)  <- extraerParentesis (trim r4)
    (offStr, r6)  <- extraerParentesis (trim r5)
    tam <- parsearParFloat tamStr
    off <- parsearCuartetoFloat offStr
    pat <- parsearListaVectores (trim r6)
    return DatosEnemigo
        { idDatos      = idStr
        , tipoSprite   = tipoStr
        , periodoDatos = per
        , mortal       = mor
        , tamEnemigo   = tam
        , offsetCaja   = off
        , patronDatos  = pat
        }

-- Extrae una palabra separada por espacios.
siguienteToken :: String -> Maybe (String, String)
siguienteToken s = case break isSpace (trim s) of
    ("", _) -> Nothing
    par     -> Just par

-- Extrae el contenido de un bloque entre paréntesis equilibrados.
extraerParentesis :: String -> Maybe (String, String)
extraerParentesis ('(':xs) = buscarCierre 1 "" xs
  where
    buscarCierre :: Int -> String -> String -> Maybe (String, String)
    buscarCierre _ _ [] = Nothing
    buscarCierre 1 acc (')':resto) = Just (reverse acc, resto)
    buscarCierre n acc ('(':resto) = buscarCierre (n + 1) ('(':acc) resto
    buscarCierre n acc (')':resto) = buscarCierre (n - 1) (')':acc) resto
    buscarCierre n acc (c:resto)   = buscarCierre n (c:acc) resto
extraerParentesis _ = Nothing

-- Parsea una tupla de dos números reales.
parsearParFloat :: String -> Maybe Vector2
parsearParFloat s = case map trim (splitOn ',' s) of
    [a, b] -> (,) <$> readMaybe a <*> readMaybe b
    _      -> Nothing

-- Parsea una tupla de cuatro números reales.
parsearCuartetoFloat :: String -> Maybe BoundingBox
parsearCuartetoFloat s = case map trim (splitOn ',' s) of
    [a, b, c, d] -> (,,,) <$> readMaybe a <*> readMaybe b <*> readMaybe c <*> readMaybe d
    _            -> Nothing

-- Parsea una lista de vectores [(vx, vy), ...].
parsearListaVectores :: String -> Maybe [Vector2]
parsearListaVectores s = case trim s of
    ('[':resto) | not (null resto) && last resto == ']' ->
        let interior = trim (init resto)
        in if null interior
           then Just []
           else parsearElementos interior
    _ -> Nothing
  where
    parsearElementos str = do
        (tuplaStr, rem1) <- extraerParentesis (trim str)
        vec <- parsearParFloat tuplaStr
        case trim rem1 of
            ""        -> return [vec]
            (',':rem2) -> (vec :) <$> parsearElementos rem2
            _         -> Nothing

-- Parsea las líneas completas de un fichero de nivel.
parsearFichero :: [String] -> Either ErrorNivel NivelData
parsearFichero lineas = do
    let (cabecera, resto) = break (\l -> trim l == "---") lineas
    whenNull resto (FormatoInvalido "Falta separador ---")
    let lineasMapa = dropWhileEnd (all isSpace) (tail resto)
    whenNull lineasMapa (FormatoInvalido "Mapa vacio")
    let pares = map separarClaveValor (filter (not . all isSpace) cabecera)
    nombre <- buscarClave "NOMBRE" pares
    fondosStr <- buscarClave "FONDOS" pares
    offsetStr <- buscarClave "META OFFSET" pares
    tiposStr  <- buscarClave "TIPOS DE ENEMIGO" pares
    fs <- parsearFondos fondosStr
    off <- maybe (Left (FormatoInvalido "META OFFSET no valido")) Right (parsearParFloat offsetStr)
    let tipos = filter (not . null) (map trim (splitOn ',' tiposStr))
    enemigos <- parsearEnemigosCabecera 1 pares M.empty
    let grid = map parsearFilaMapa lineasMapa
    return NivelData
        { nombreNivel  = nombre
        , fondos       = fs
        , matrizNivel  = gridAMatriz grid
        , metaOffset   = off
        , enemigosData = enemigos
        , tiposEnemigo = tipos
        }
  where
    whenNull xs err = if null xs then Left err else Right ()

-- Separa una línea de cabecera en clave y valor.
separarClaveValor :: String -> (String, String)
separarClaveValor l = case break (== ':') l of
    (k, ':':v) -> (trim k, trim v)
    (k, _)     -> (trim k, "")

-- Busca una clave obligatoria en la cabecera.
buscarClave :: String -> [(String, String)] -> Either ErrorNivel String
buscarClave k ps = case lookup k ps of
    Just v | not (null v) || k == "TIPOS DE ENEMIGO" -> Right v
    _ -> Left (FormatoInvalido ("Falta clave " ++ k))


-- Parsea la lista de índices de fondo.
parsearFondos :: String -> Either ErrorNivel [Int]
parsearFondos s =
    let partes = map trim (splitOn ',' s)
    in case mapM readMaybe partes of
        Just xs | not (null xs) -> Right xs
        _ -> Left (FormatoInvalido "FONDOS no validos")

-- Parsea las líneas consecutivas ENEMIGO 1:, ENEMIGO 2:...
parsearEnemigosCabecera :: Int -> [(String, String)] -> M.Map String DatosEnemigo -> Either ErrorNivel (M.Map String DatosEnemigo)
parsearEnemigosCabecera k ps acc =
    let clave = "ENEMIGO " ++ show k
    in case lookup clave ps of
        Nothing  -> Right acc
        Just def -> case parsearEnemigo def of
            Nothing -> Left (FormatoInvalido ("ENEMIGO " ++ show k ++ " mal formado"))
            Just de -> parsearEnemigosCabecera (k + 1) ps (M.insert (idDatos de) de acc)

-- Convierte una línea de texto del mapa en una fila de celdas.
parsearFilaMapa :: String -> [Celda]
parsearFilaMapa = map charACelda
  where
    charACelda '#' = Solido
    charACelda '.' = Vacio
    charACelda 'M' = META
    charACelda c   = InicioEnemigo [c]

-- Valida que exista exactamente una meta y que los enemigos estén declarados.
validarNivel :: NivelData -> Either ErrorNivel NivelData
validarNivel nd = do
    let m = matrizNivel nd
        metas = posicionesDe (== META) m
    case length metas of
        0 -> Left NivelSinMeta
        1 -> Right ()
        n -> Left (NivelConVariasMetas n)
    let idsMapa = [ eid | p <- posicionesDe esInicioEnemigo m
                        , let Just (InicioEnemigo eid) = celdaEn m p ]
    case filter (`M.notMember` enemigosData nd) idsMapa of
        (desconocido:_) -> Left (EnemigoDesconocido desconocido)
        []              -> Right nd
  where
    esInicioEnemigo (InicioEnemigo _) = True
    esInicioEnemigo _                 = False

-- Parsea y valida un nivel completo a partir de sus líneas.
parsearNivelCompleto :: [String] -> Either ErrorNivel NivelData
parsearNivelCompleto lineas = parsearFichero lineas >>= validarNivel

-- Genera las plataformas sólidas a partir de la matriz del nivel.
gridAPlataformas :: Matriz -> [Plataforma]
gridAPlataformas m =
    [ Plataforma (x, y, anchoBaldosa, altoBaldosa)
    | p <- posicionesDe esSolido m
    , let (x, y) = posicionMundo m p ]

-- Genera las metas desplazadas a partir de la matriz del nivel.
metasDesdeMatriz :: Vector2 -> Matriz -> [Meta]
metasDesdeMatriz (xo, yo) m =
    [ Meta (x + anchoBaldosa / 2 + xo, y + yo)
    | p <- posicionesDe (== META) m
    , let (x, y) = posicionMundo m p ]

-- Genera el diccionario de enemigos inicializados desde la matriz del nivel.
enemigosDesdeMatriz :: M.Map String DatosEnemigo -> Matriz -> M.Map Int Enemigo
enemigosDesdeMatriz datos m = M.fromList (zip [0..] listaEnemigos)
  where
    listaEnemigos =
        [ crearEnemigo de (posicionMundo m p)
        | p <- posicionesDe esInicio m
        , Just (InicioEnemigo eid) <- [celdaEn m p]
        , Just de <- [M.lookup eid datos]
        ]
    esInicio (InicioEnemigo _) = True
    esInicio _                 = False
    crearEnemigo de (x, y) =
        let (w, h) = tamEnemigo de
            vel0   = case patronDatos de of
                       (v:_) -> v
                       []    -> (0, 0)
        in Enemigo
            { idEnemigo    = idDatos de
            , posEnemigo   = (x + anchoBaldosa / 2, y + h / 2)
            , velEnemigo   = vel0
            , dimEnemigo   = (w, h)
            , hitOffset    = offsetCaja de
            , patronMov    = patronDatos de
            , periodoMov   = periodoDatos de
            , contador     = 0
            , indicePatron = 0
            , tiempoMuerte = Nothing
            , puedeMorir   = mortal de
            }