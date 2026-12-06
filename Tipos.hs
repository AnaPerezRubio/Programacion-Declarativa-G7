-- ============================================================================
-- Módulo Tipos
--
-- Tipos básicos y constantes compartidos por todo el proyecto.
-- No depende de ningún otro módulo propio.
-- ============================================================================

module Tipos
      -- TIPOS SINÓNIMOS
    ( Vector2
    , BoundingBox
    , Grid
      -- TIPOS DE DATOS
    , EstadoJuego(..)
    , Accion(..)
    , Celda(..)
      -- CONSTANTES
    , anchoBaldosa
    , altoBaldosa
    , yBaseNivel
      -- OPERACIONES CON VECTORES 
    , sumaVectores
    , escalarVector
      -- OPERACIONES CON CELDAS Y GRIDS 
    , parsearCelda
    , parsearGrid
    , celdaAChar
    , esSolido
    , esMeta
    , esEnemigo
      -- UTILIDADES DE STRINGS 
    , splitOn
    , trim
    ) where
    
-- ============================================================================
-- TIPOS SINÓNIMOS
-- ============================================================================

-- Mapa de un nivel: lista de filas de celdas (la primera fila es la más alta)
type Grid = [[Celda]]
-- Vector o punto del plano (x, y)
type Vector2 = (Float, Float)
-- Caja delimitadora (x, y, ancho, alto), con (x, y) en la esquina inferior izquierda
type BoundingBox = (Float, Float, Float, Float)

-- ============================================================================
-- TIPOS DE DATOS
-- ============================================================================

-- Definición del tipo Celda con data.
data Celda = Solido | Vacio | META | InicioEnemigo String
    deriving (Eq, Show)

-- Estado en el que se encuentra la partida
data EstadoJuego = Jugando | PierdeVida | GameOver | NivelCompletado
    deriving (Eq, Show)

-- Accion que se está realizando
data Accion = Caminar | SaltarSubiendo | SaltarCayendo | Agachar | Parado
    deriving (Eq, Ord, Show)

-- ============================================================================
-- CONSTANTES
-- ============================================================================

-- Ancho de una celda del mapa.
anchoBaldosa :: Float
anchoBaldosa = 140.0

-- Alto de una celda del mapa.
altoBaldosa :: Float
altoBaldosa = 40.0

-- Coordenada y del borde inferior de la fila inferior del mapa.
yBaseNivel :: Float
yBaseNivel = -225.0

-- ============================================================================
-- OPERACIONES CON VECTORES
-- ============================================================================

-- Suma componente a componente dos vectores/puntos 2D.
sumaVectores :: Vector2 -> Vector2 -> Vector2
sumaVectores (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

-- Multiplica un vector/punto 2D por un factor escalar.
escalarVector :: Float -> Vector2 -> Vector2
escalarVector k (x, y) = (k * x, k * y)

-- ============================================================================
-- OPERACIONES CON CELDAS Y GRIDS
-- ============================================================================

-- Convierte un caracter en su correspondiente tipo Celda.
parsearCelda :: Char -> Celda
parsearCelda '#' = Solido
parsearCelda '.' = Vacio
parsearCelda 'M' = META
parsearCelda c   = InicioEnemigo [c]

-- Convierte una lista de cadenas en una cuadrícula de celdas.
parsearGrid :: [String] -> Grid
parsearGrid = map (map parsearCelda)

-- Operación inversa de parsearCelda (un enemigo sin identificador se escribe como vacío)
celdaAChar :: Celda -> Char
celdaAChar Vacio                 = '.'
celdaAChar Solido                = '#'
celdaAChar META                  = 'M'
celdaAChar (InicioEnemigo (c:_)) = c
celdaAChar (InicioEnemigo [])    = '.'

-- Comprueba si una celda es sólida.
esSolido :: Celda -> Bool
esSolido Solido = True
esSolido _      = False

-- Indica si la celda es la meta
esMeta :: Celda -> Bool
esMeta META = True
esMeta _    = False

-- Indica si la celda es el punto de aparición de un enemigo
esEnemigo :: Celda -> Bool
esEnemigo (InicioEnemigo _) = True
esEnemigo _                 = False

-- ============================================================================
-- UTILIDADES DE STRINGS
-- ============================================================================

-- Divide una cadena por un carácter separador
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])  -> [a]
  (a, _:b) -> a : splitOn c b

-- Elimina los espacios en blanco al principio y al final de una cadena.
trim :: String -> String
trim = dropWhile esEspacio . reverse . dropWhile esEspacio . reverse
  where
    esEspacio c = c == ' ' || c == '\t' || c == '\n' || c == '\r'